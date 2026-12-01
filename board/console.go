package board

import "github.com/lmis/coffee-machine/controller"

// Console is the machine's serial protocol. On AVR every string literal
// costs RAM, and the Uno has 2 KB, so the machine speaks a compact,
// line-based protocol of single letters and decimal numbers. Package
// board/human translates it to and from readable text on the desktop, in
// the simulator and on the touchscreen.
//
// Commands (one per line):
//
//	s                  status
//	t                  stats
//	l                  fault log
//	p                  preferences
//	P field value      set preference: 0 temp (deci-°C), 1 dose (deci-g), 2 shot %, 3 idle min,
//	                   4 zone offset (minutes east of UTC, may be negative), 5 DST rule (0 none, 1 EU, 2 US)
//	S n days from to   schedule slot n (1-4), days bitmask (0 = off), minutes since midnight
//	c [minutes [1]]    read or set the clock: UTC minutes since 2000-01-01, or local if followed by 1
//	b id               brew recipe id
//	x                  cancel the drink being made
//	o 0|1              power: 0 standby, 1 on
//	r                  list recipes
//	W id field value   edit recipe: 0 pucks, 1 shot (deci-ml), 2 water (deci-ml), 3 dose (deci-g, 0 = default), 4 temp (deci-°C, 0 = default)
//	N id name          rename recipe (1-12 printable characters)
//	F id               restore one recipe to its factory settings and name
//	D                  restore default preferences
//	Z 0|1              clear stats (0) or fault log (1)
//	v 0|1              stream events off/on
//
// Replies end with "K" (ok), "K 1" (ok, values clamped) or "X code".
// Data lines:
//
//	E t code a b                       event (streamed)
//	S mode standby fault recipe op temp setpoint pos cup water beans bin clock uptime
//	T boots wd shots pucks water ground heater pump min max sum tempsum
//	TD d0 … d5                         drinks per recipe
//	TF f1 … f10                        fault counts
//	L seq boot clock code a            fault log entry
//	P temp dose shot idle zone dst     preferences
//	PS n days from to                  schedule slot
//	R id pucks shot water dose temp name   recipe slot
//	C week utc zone rule dst           clock: local minute of week (65535 = none), UTC minutes
//	                                   since 2000, zone offset, DST rule, 1 if summer time now
type Console struct {
	fw     *Firmware
	out    Writer
	Stream bool

	line [40]byte
	n    int
}

// Error codes for "X" replies.
const (
	ErrUnknown = 1 // unknown command
	ErrArgs    = 2 // bad or missing arguments
	ErrNoClock = 3 // no real-time clock fitted
)

// NoClock is how an unknown clock is sent.
const NoClock = 0xffff

// Input handles one received byte.
func (c *Console) Input(b byte) {
	switch b {
	case '\r', '\n':
		if c.n > 0 {
			c.exec(c.line[:c.n])
		}
		c.n = 0
	default:
		if c.n < len(c.line) {
			c.line[c.n] = b
			c.n++
		}
	}
}

// ---- output ----

//go:noinline
func (c *Console) b(x byte) {
	if c.out != nil {
		c.out.WriteByte(x)
	}
}

// tag starts a line with one or two letters.
//
//go:noinline
func (c *Console) tag(a, b byte) {
	c.b(a)
	if b != 0 {
		c.b(b)
	}
}

// u writes " <v>".
//
//go:noinline
func (c *Console) u(v uint32) {
	c.b(' ')
	c.digits(v)
}

//go:noinline
func (c *Console) digits(v uint32) {
	var buf [10]byte
	i := len(buf)
	for {
		i--
		buf[i] = byte('0' + v%10)
		v /= 10
		if v == 0 {
			break
		}
	}
	for ; i < len(buf); i++ {
		c.b(buf[i])
	}
}

// i writes " <v>" for signed values.
//
//go:noinline
func (c *Console) i(v int32) {
	c.b(' ')
	if v < 0 {
		c.b('-')
		v = -v
	}
	c.digits(uint32(v))
}

func flag(b bool) uint32 {
	if b {
		return 1
	}
	return 0
}

//go:noinline
func (c *Console) nl() { c.b('\n') }

//go:noinline
func (c *Console) ok(clamped bool) {
	c.b('K')
	if clamped {
		c.u(1)
	}
	c.nl()
}

//go:noinline
func (c *Console) fail(code uint32) {
	c.b('X')
	c.u(code)
	c.nl()
}

// ---- parsing ----

// args parses up to 4 decimal arguments (optionally negative) after the
// command letter.
func args(b []byte, out *[4]int32) (n int, ok bool) {
	i := 1
	for {
		for i < len(b) && b[i] == ' ' {
			i++
		}
		if i == len(b) {
			return n, true
		}
		if n == len(out) {
			return n, false
		}
		neg := b[i] == '-'
		if neg {
			i++
		}
		var v int32
		start := i
		for i < len(b) && b[i] >= '0' && b[i] <= '9' {
			v = v*10 + int32(b[i]-'0')
			i++
		}
		if i == start || i-start > 9 || i < len(b) && b[i] != ' ' {
			return n, false
		}
		if neg {
			v = -v
		}
		out[n] = v
		n++
	}
}

// ---- commands ----

func (c *Console) exec(line []byte) {
	if line[0] == 'N' {
		c.rename(line)
		return
	}
	var a [4]int32
	n, ok := args(line, &a)
	if !ok {
		c.fail(ErrArgs)
		return
	}
	fw, ctrl := c.fw, c.fw.Ctrl
	now := fw.last
	switch line[0] {
	case 's':
		c.status()
	case 't':
		c.stats()
	case 'l':
		c.faultLog()
	case 'p':
		c.prefs()
	case 'P':
		if n != 2 || a[0] < 0 || a[0] > 5 || a[1] < -10000 || a[1] > 10000 {
			c.fail(ErrArgs)
			return
		}
		p := ctrl.Prefs()
		v := a[1]
		switch a[0] {
		case 0:
			p.BrewTemp = v
		case 1:
			p.Dose = v
		case 2:
			p.ShotScale = v
		case 3:
			p.IdleOffMin = v
		case 4:
			p.ZoneOffset = int16(v)
		case 5:
			if v < 0 || v > controller.MaxDSTRule {
				c.fail(ErrArgs)
				return
			}
			p.DST = uint8(v)
		}
		c.prefsChanged()
		fw.readClock() // the zone changes local time
	case 'S':
		if n != 4 || a[0] < 1 || a[0] > controller.NumSlots || a[1] < 0 || a[1] > 0x7f || a[2] < 0 ||
			a[1] != 0 && (a[2] >= a[3] || a[3] > controller.MinutesPerDay) {
			c.fail(ErrArgs)
			return
		}
		ctrl.Prefs().Slots[a[0]-1] = controller.Slot{Days: uint8(a[1]), From: uint16(a[2]), To: uint16(a[3])}
		c.prefsChanged()
	case 'c':
		if n >= 1 {
			if a[0] < 0 || n == 2 && a[1] != 1 {
				c.fail(ErrArgs)
				return
			}
			utc := uint32(a[0])
			if n == 2 {
				utc = UTCFromLocal(utc, ctrl.Prefs())
			}
			if !fw.Pins.SetClock(utc) {
				c.fail(ErrNoClock)
				return
			}
			fw.readClock()
		}
		p := ctrl.Prefs()
		c.tag('C', 0)
		c.u(uint32(c.clock()))
		c.u(fw.utc)
		c.i(int32(p.ZoneOffset))
		c.u(uint32(p.DST))
		c.u(flag(fw.In.ClockOK && InDST(fw.utc, int32(p.ZoneOffset), p.DST)))
		c.nl()
		c.ok(false)
	case 'b':
		if n != 1 || a[0] < 0 || a[0] >= int32(controller.NumRecipes) {
			c.fail(ErrArgs)
			return
		}
		ctrl.Press(controller.RecipeButton(controller.RecipeID(a[0])))
		c.ok(false)
	case 'x':
		if ctrl.Mode() == controller.ModeBrewing {
			ctrl.Press(controller.BtnCancel)
		}
		c.ok(false)
	case 'o':
		if n != 1 {
			c.fail(ErrArgs)
			return
		}
		ctrl.SetStandby(now, a[0] == 0)
		c.ok(false)
	case 'r':
		c.recipes()
	case 'W':
		if n != 3 || a[0] < 0 || a[0] >= int32(controller.NumRecipes) || a[1] < 0 || a[1] > 4 || a[2] < 0 || a[2] > 10000 {
			c.fail(ErrArgs)
			return
		}
		d := &ctrl.Recipes()[a[0]]
		v := int16(a[2])
		switch a[1] {
		case 0:
			d.Pucks = uint8(min(a[2], 9))
		case 1:
			d.Shot = v
		case 2:
			d.Water = v
		case 3:
			d.Dose = v
		case 4:
			d.Temp = v
		}
		c.recipeChanged(int(a[0]), keepNames, nil)
	case 'F':
		if n != 1 || a[0] < 0 || a[0] >= int32(controller.NumRecipes) {
			c.fail(ErrArgs)
			return
		}
		id := a[0]
		ctrl.Recipes()[id] = controller.DefaultRecipes[id]
		c.recipeChanged(int(id), int(id), []byte(controller.DefaultNames[id]))
	case 'D':
		p := ctrl.Prefs()
		zone, dst := p.ZoneOffset, p.DST // defaults keep the time zone
		*p = controller.DefaultPrefs
		p.ZoneOffset, p.DST = zone, dst
		c.prefsChanged()
	case 'Z':
		if n != 1 {
			c.fail(ErrArgs)
			return
		}
		if a[0] == 0 {
			*ctrl.Stats() = controller.Stats{}
			fw.stats.Save(ctrl.Stats())
		} else {
			fw.faults.Clear()
		}
		c.ok(false)
	case 'v':
		c.Stream = n == 1 && a[0] == 1
		c.ok(false)
	default:
		c.fail(ErrUnknown)
	}
}

func (c *Console) prefsChanged() {
	clamped := c.fw.Ctrl.PrefsChanged(c.fw.last)
	SavePrefs(c.fw.store, c.fw.Ctrl.Prefs())
	c.ok(clamped)
}

func (c *Console) recipeChanged(id, nameID int, name []byte) {
	clamped := c.fw.Ctrl.RecipeChanged(c.fw.last, controller.RecipeID(id))
	SaveRecipes(c.fw.store, c.fw.Ctrl.Recipes(), nameID, name)
	c.ok(clamped)
}

// rename handles "N id name": the name is the rest of the line.
func (c *Console) rename(line []byte) {
	if len(line) < 4 || line[1] != ' ' || line[2] < '0' || line[2] >= '0'+byte(controller.NumRecipes) || line[3] != ' ' {
		c.fail(ErrArgs)
		return
	}
	id := int(line[2] - '0')
	name := line[4:]
	for len(name) > 0 && name[0] == ' ' {
		name = name[1:]
	}
	for len(name) > 0 && name[len(name)-1] == ' ' {
		name = name[:len(name)-1]
	}
	if len(name) > controller.MaxNameLen {
		name = name[:controller.MaxNameLen]
	}
	if len(name) == 0 {
		c.fail(ErrArgs)
		return
	}
	for _, b := range name {
		if b < ' ' || b > '~' {
			c.fail(ErrArgs)
			return
		}
	}
	c.recipeChanged(id, id, name)
}

func (c *Console) recipes() {
	defs := c.fw.Ctrl.Recipes()
	for id := range defs {
		d := &defs[id]
		c.tag('R', 0)
		c.u(uint32(id))
		c.u(uint32(d.Pucks))
		c.i(int32(d.Shot))
		c.i(int32(d.Water))
		c.i(int32(d.Dose))
		c.i(int32(d.Temp))
		c.b(' ')
		for i := 0; i < controller.MaxNameLen; i++ {
			b := RecipeNameByte(c.fw.store, id, i)
			if b == 0 {
				break
			}
			c.b(b)
		}
		c.nl()
	}
	c.ok(false)
}

func (c *Console) clock() uint16 {
	if !c.fw.In.ClockOK {
		return NoClock
	}
	return c.fw.In.Clock
}

func (c *Console) status() {
	fw, ctrl := c.fw, c.fw.Ctrl
	in := &fw.In
	recipe := uint32(255)
	if r := ctrl.Recipe(); r != nil {
		recipe = uint32(r.ID)
	}
	c.tag('S', 0)
	c.u(uint32(ctrl.Mode()))
	c.u(flag(ctrl.Standby()))
	c.u(uint32(ctrl.Fault()))
	c.u(recipe)
	c.u(uint32(ctrl.CurrentStep().Op))
	c.i(in.BoilerTemp)
	c.i(ctrl.Setpoint())
	c.i(in.BrewerPos)
	c.u(flag(in.CupPresent))
	c.u(flag(in.WaterLow))
	c.u(flag(in.BeansLow))
	c.u(flag(in.GroundsBinFull))
	c.u(uint32(c.clock()))
	c.u(fw.last / 1000)
	c.nl()
	c.ok(false)
}

func (c *Console) stats() {
	s := c.fw.Ctrl.Stats()
	c.tag('T', 0)
	c.u(uint32(s.Boots))
	c.u(uint32(s.WatchdogResets))
	c.u(s.Shots)
	c.u(s.Pucks)
	c.u(s.WaterDeciMl)
	c.u(s.GroundDeciG)
	c.u(s.HeaterSec)
	c.u(s.PumpSec)
	c.u(uint32(s.ShotTimeMin))
	c.u(uint32(s.ShotTimeMax))
	c.u(s.ShotTimeSum)
	c.u(s.ShotTempSum)
	c.nl()
	c.tag('T', 'D')
	for _, d := range s.Drinks {
		c.u(uint32(d))
	}
	c.nl()
	c.tag('T', 'F')
	for _, f := range s.Faults[1:] {
		c.u(uint32(f))
	}
	c.nl()
	c.ok(false)
}

func (c *Console) prefs() {
	p := c.fw.Ctrl.Prefs()
	c.tag('P', 0)
	c.i(p.BrewTemp)
	c.i(p.Dose)
	c.i(p.ShotScale)
	c.i(p.IdleOffMin)
	c.i(int32(p.ZoneOffset))
	c.u(uint32(p.DST))
	c.nl()
	for i := range p.Slots {
		s := &p.Slots[i]
		c.tag('P', 'S')
		c.u(uint32(i + 1))
		c.u(uint32(s.Days))
		c.u(uint32(s.From))
		c.u(uint32(s.To))
		c.nl()
	}
	c.ok(false)
}

func (c *Console) faultLog() {
	l := &c.fw.faults
	for seq := l.First(); seq < l.End(); seq++ {
		e, ok := l.Get(seq)
		if !ok {
			continue
		}
		c.tag('L', 0)
		c.u(uint32(e.Seq))
		c.u(uint32(e.Boot))
		c.u(uint32(e.Clock))
		c.u(uint32(e.Code))
		c.u(uint32(e.A))
		c.nl()
	}
	c.ok(false)
}

// event streams one log event.
func (c *Console) event(e *controller.Event) {
	c.tag('E', 0)
	c.u(e.T)
	c.u(uint32(e.Code))
	c.u(uint32(e.A))
	c.i(int32(e.B))
	c.nl()
}
