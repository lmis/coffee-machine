package board

import (
	"unsafe"

	"github.com/lmis/coffee-machine/controller"
)

// EEPROM is non-volatile byte storage (1 KB on the ATmega328P). Writes
// wear it out (~100k cycles per byte), so everything here writes only
// bytes that actually change.
type EEPROM interface {
	Load(addr uint16) byte
	Store(addr uint16, b byte)
}

// EEPROM layout.
const (
	addrPrefs   = 0   // one prefs record
	addrStatsA  = 64  // stats records alternate between two slots
	addrStatsB  = 192 //
	addrFaults  = 320 // ring of fault/boot entries
	faultSlots  = 16
	faultSize   = 8
	addrRecipes = 448 // the six recipe slots, names included
	recipeSize  = controller.MaxNameLen + uint16(unsafe.Sizeof(controller.RecipeDef{}))
	recipesLen  = uint16(controller.NumRecipes) * recipeSize
	EEPROMSize  = addrRecipes + headerSize + recipesLen + 1
)

// Record header: magic, kind, sequence (2 bytes), payload length; then the
// payload and a CRC-8 over everything after the magic byte.
const (
	recMagic   = 0xC0
	kindPrefs  = 0x12 // high nibble kind, low nibble format version
	kindStats  = 0x21
	kindRecipe = 0x31
	headerSize = 5
)

//go:noinline
func crc8(crc, b byte) byte {
	crc ^= b
	for i := 0; i < 8; i++ {
		if crc&0x80 != 0 {
			crc = crc<<1 ^ 0x07
		} else {
			crc <<= 1
		}
	}
	return crc
}

// recWriter streams a record into EEPROM, computing the CRC as it goes.
type recWriter struct {
	e    EEPROM
	addr uint16
	crc  byte
}

//go:noinline
func (w *recWriter) raw(b byte) {
	if w.e.Load(w.addr) != b {
		w.e.Store(w.addr, b)
	}
	w.addr++
}

//go:noinline
func (w *recWriter) u8(b byte) { w.crc = crc8(w.crc, b); w.raw(b) }

//go:noinline
func (w *recWriter) u16(v uint16) { w.u8(byte(v)); w.u8(byte(v >> 8)) }

//go:noinline
func (w *recWriter) u32(v uint32) { w.u16(uint16(v)); w.u16(uint16(v >> 16)) }

// recReader is the matching reader.
type recReader struct {
	e    EEPROM
	addr uint16
	crc  byte
}

//go:noinline
func (r *recReader) u8() byte {
	b := r.e.Load(r.addr)
	r.addr++
	r.crc = crc8(r.crc, b)
	return b
}

//go:noinline
func (r *recReader) u16() uint16 { return uint16(r.u8()) | uint16(r.u8())<<8 }

//go:noinline
func (r *recReader) u32() uint32 { return uint32(r.u16()) | uint32(r.u16())<<16 }

// bytes writes a value's memory as-is. Each board only ever reads back its
// own EEPROM, so the struct layout of its own architecture is fine, and it
// is far smaller code on AVR than writing field by field.
//
//go:noinline
func (w *recWriter) bytes(p unsafe.Pointer, n uintptr) {
	for i := uintptr(0); i < n; i++ {
		w.u8(*(*byte)(unsafe.Add(p, i)))
	}
}

//go:noinline
func (r *recReader) bytes(p unsafe.Pointer, n uintptr) {
	for i := uintptr(0); i < n; i++ {
		*(*byte)(unsafe.Add(p, i)) = r.u8()
	}
}

// header writes or checks a record header; it returns the sequence number.
func (w *recWriter) header(kind byte, seq uint16, n byte) {
	w.raw(recMagic)
	w.u8(kind)
	w.u16(seq)
	w.u8(n)
}

func (r *recReader) header(kind byte, n byte) (seq uint16, ok bool) {
	if r.e.Load(r.addr) != recMagic {
		return 0, false
	}
	r.addr++
	k := r.u8()
	seq = r.u16()
	l := r.u8()
	return seq, k == kind && l == n
}

func (r *recReader) crcOK() bool {
	want := r.crc
	return r.e.Load(r.addr) == want
}

// ---- Prefs ----

var prefsLen = byte(unsafe.Sizeof(controller.Prefs{}))

// SavePrefs stores the preferences.
func SavePrefs(e EEPROM, p *controller.Prefs) {
	w := recWriter{e: e, addr: addrPrefs}
	w.header(kindPrefs, 0, prefsLen)
	w.bytes(unsafe.Pointer(p), uintptr(prefsLen))
	w.raw(w.crc)
}

// LoadPrefs reads the preferences into p; ok is false if none are stored
// or they are corrupt, in which case p holds the defaults.
func LoadPrefs(e EEPROM, p *controller.Prefs) (ok bool) {
	r := recReader{e: e, addr: addrPrefs}
	if _, ok := r.header(kindPrefs, prefsLen); ok {
		r.bytes(unsafe.Pointer(p), uintptr(prefsLen))
		if r.crcOK() {
			p.Validate()
			return true
		}
	}
	*p = controller.DefaultPrefs
	return false
}

// ---- Stats ----

var statsLen = byte(unsafe.Sizeof(controller.Stats{}))

func loadStatsAt(e EEPROM, addr uint16, s *controller.Stats) (uint16, bool) {
	r := recReader{e: e, addr: addr}
	seq, ok := r.header(kindStats, statsLen)
	if !ok {
		return 0, false
	}
	r.bytes(unsafe.Pointer(s), uintptr(statsLen))
	return seq, r.crcOK()
}

// StatsStore keeps the lifetime counters in two alternating EEPROM slots,
// so a power cut during a save never loses more than the latest update and
// each slot wears half as fast.
type StatsStore struct {
	e   EEPROM
	seq uint16
}

// Load reads the newest valid copy of the counters into s (zero if none).
// It reads each slot twice rather than holding two copies in RAM.
func (st *StatsStore) Load(s *controller.Stats) {
	sa, okA := loadStatsAt(st.e, addrStatsA, s)
	sb, okB := loadStatsAt(st.e, addrStatsB, s)
	switch {
	case okA && (!okB || int16(sa-sb) > 0):
		st.seq = sa
		loadStatsAt(st.e, addrStatsA, s)
	case okB:
		st.seq = sb // already in s
	default:
		*s = controller.Stats{}
	}
}

// LoadStats is a convenience for tests and tools.
func LoadStats(e EEPROM) (*StatsStore, controller.Stats) {
	st := &StatsStore{e: e}
	var s controller.Stats
	st.Load(&s)
	return st, s
}

// Save writes the counters to the older slot.
func (st *StatsStore) Save(s *controller.Stats) {
	st.seq++
	addr := uint16(addrStatsA)
	if st.seq%2 == 1 {
		addr = addrStatsB
	}
	w := recWriter{e: st.e, addr: addr}
	w.header(kindStats, st.seq, statsLen)
	w.bytes(unsafe.Pointer(s), uintptr(statsLen))
	w.raw(w.crc)
}

// ---- Fault log ----

// FaultEntry is a persisted record of a boot, abort or halt.
type FaultEntry struct {
	Seq   uint16
	Boot  uint16 // boot count when it happened
	Clock uint16 // minute of week, 0xffff if unknown
	Code  controller.EventCode
	A     uint8
}

// FaultLog is a ring of FaultEntry in EEPROM. Empty slots read 0xffff.
type FaultLog struct {
	e    EEPROM
	next uint16 // sequence number for the next entry
}

// OpenFaultLog finds where the ring left off.
func OpenFaultLog(e EEPROM) *FaultLog {
	l := &FaultLog{}
	l.Open(e)
	return l
}

// Open finds where the ring left off, in place.
func (l *FaultLog) Open(e EEPROM) {
	*l = FaultLog{e: e}
	for i := uint16(0); i < faultSlots; i++ {
		r := recReader{e: e, addr: addrFaults + i*faultSize}
		if seq := r.u16(); seq != 0xffff && seq >= l.next {
			l.next = seq + 1
		}
	}
}

func (l *FaultLog) slot(i uint16) FaultEntry {
	r := recReader{e: l.e, addr: addrFaults + i*faultSize}
	return FaultEntry{Seq: r.u16(), Boot: r.u16(), Clock: r.u16(), Code: controller.EventCode(r.u8()), A: r.u8()}
}

// Append adds an entry, overwriting the oldest.
func (l *FaultLog) Append(boot, clock uint16, code controller.EventCode, a uint8) {
	if l.next == 0xffff {
		l.next = 0
	}
	w := recWriter{e: l.e, addr: addrFaults + (l.next%faultSlots)*faultSize}
	w.u16(l.next)
	w.u16(boot)
	w.u16(clock)
	w.u8(byte(code))
	w.u8(a)
	l.next++
}

// First and End bound the sequence numbers that may still be stored;
// read them with Get.
func (l *FaultLog) First() uint16 {
	if l.next > faultSlots {
		return l.next - faultSlots
	}
	return 0
}

// End is one past the newest entry.
func (l *FaultLog) End() uint16 { return l.next }

// Get returns entry seq if it is still stored.
func (l *FaultLog) Get(seq uint16) (FaultEntry, bool) {
	e := l.slot(seq % faultSlots)
	return e, e.Seq == seq
}

// Each calls f for every stored entry, oldest first (desktop convenience).
func (l *FaultLog) Each(f func(FaultEntry)) {
	for s := l.First(); s < l.End(); s++ {
		if e, ok := l.Get(s); ok {
			f(e)
		}
	}
}

// Clear erases the fault log.
func (l *FaultLog) Clear() {
	for a := uint16(addrFaults); a < addrFaults+faultSlots*faultSize; a++ {
		if l.e.Load(a) != 0xff {
			l.e.Store(a, 0xff)
		}
	}
	l.next = 0
}

// ---- Recipes ----

// Factory restores in SaveRecipes.
const (
	keepNames    = -1 // keep the names already stored
	factoryNames = -2 // write the factory names
)

func nameAddr(id int) uint16 {
	return addrRecipes + headerSize + uint16(id)*recipeSize
}

// RecipeNameByte returns byte i of slot id's stored name (0 past its end).
func RecipeNameByte(e EEPROM, id, i int) byte {
	return e.Load(nameAddr(id) + uint16(i))
}

// RecipeName reads a slot's name (for the desktop and simulator).
func RecipeName(e EEPROM, id int) string {
	var b []byte
	for i := 0; i < controller.MaxNameLen; i++ {
		c := RecipeNameByte(e, id, i)
		if c == 0 {
			break
		}
		b = append(b, c)
	}
	return string(b)
}

// SaveRecipes writes the recipe slots. Names are copied from what is
// already stored, except slot nameID which gets name, or all slots when
// nameID is factoryNames.
//
//go:noinline
func SaveRecipes(e EEPROM, defs *[controller.NumRecipes]controller.RecipeDef, nameID int, name []byte) {
	w := recWriter{e: e, addr: addrRecipes}
	w.header(kindRecipe, 0, byte(recipesLen))
	for id := range defs {
		for i := 0; i < controller.MaxNameLen; i++ {
			var c byte
			switch {
			case nameID == factoryNames:
				if n := controller.DefaultNames[id]; i < len(n) {
					c = n[i]
				}
			case id == nameID:
				if i < len(name) {
					c = name[i]
				}
			default:
				c = e.Load(w.addr)
			}
			w.u8(c)
		}
		w.bytes(unsafe.Pointer(&defs[id]), unsafe.Sizeof(defs[id]))
	}
	w.raw(w.crc)
}

// LoadRecipes reads the recipe slots into defs. If none are stored or they
// are corrupt, it stores and returns the factory recipes.
func LoadRecipes(e EEPROM, defs *[controller.NumRecipes]controller.RecipeDef) bool {
	r := recReader{e: e, addr: addrRecipes}
	if _, ok := r.header(kindRecipe, byte(recipesLen)); ok {
		for id := range defs {
			for i := 0; i < controller.MaxNameLen; i++ {
				r.u8()
			}
			r.bytes(unsafe.Pointer(&defs[id]), unsafe.Sizeof(defs[id]))
			defs[id].Validate()
		}
		if r.crcOK() {
			return true
		}
	}
	*defs = controller.DefaultRecipes
	SaveRecipes(e, defs, factoryNames, nil)
	return false
}
