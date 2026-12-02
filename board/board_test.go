package board

import (
	"math"
	"testing"

	"github.com/lmis/coffee-machine/controller"
)

// adcFor is the ideal reading for a temperature in °C (beta model).
func adcFor(c float64) uint16 {
	r := 100000 * math.Exp(3950*(1/(c+273.15)-1/298.15))
	return uint16(math.Round(r / (r + 4700) * 65535))
}

func TestThermistorAccuracy(t *testing.T) {
	for c := -15.0; c <= 155; c += 0.5 {
		got := float64(ThermistorDeciC(adcFor(c))) / 10
		tol := 0.6
		if c < 10 {
			tol = 1.0 // a coffee machine never cares about freezing temperatures
		}
		if c >= 80 && c <= 100 {
			tol = 0.3 // the brewing range must be tight
		}
		if math.Abs(got-c) > tol {
			t.Errorf("%.1f °C read as %.1f °C", c, got)
		}
	}
}

func TestThermistorFailsSafe(t *testing.T) {
	if got := ThermistorDeciC(65535); got != SensorOpen {
		t.Errorf("open circuit read as %d", got)
	}
	if got := ThermistorDeciC(0); got != SensorShort {
		t.Errorf("short circuit read as %d", got)
	}
}

func TestPot(t *testing.T) {
	for _, c := range []struct {
		adc  uint16
		want int32
	}{{0, 0}, {65535, 100}, {52428, 80}, {58982, 90}, {62258, 95}} {
		if got := PotPercent(c.adc); got != c.want {
			t.Errorf("PotPercent(%d) = %d, want %d", c.adc, got, c.want)
		}
	}
}

func divider(r float64) uint16 {
	if r < 0 {
		return 65535
	}
	return uint16(math.Min(65535, r/(r+10000)*65535))
}

func TestButtonLadder(t *testing.T) {
	all := []controller.Button{controller.BtnNone, controller.BtnCancel}
	for id := controller.RecipeID(0); id < controller.NumRecipes; id++ {
		all = append(all, controller.RecipeButton(id))
	}
	for _, want := range all {
		r := ButtonResistor(want)
		// ±5 % on the button resistor and ±5 % on the pull-up.
		for _, kr := range []float64{0.95, 1, 1.05} {
			for _, kp := range []float64{0.95, 1, 1.05} {
				adc := uint16(65535)
				if r >= 0 {
					adc = uint16(math.Min(65535, r*kr/(r*kr+10000*kp)*65535))
				}
				if got := DecodeButtons(adc); got != want {
					t.Errorf("button %d (%.0f Ω, ×%.2f, pull-up ×%.2f) decoded as %d", want, r, kr, kp, got)
				}
			}
		}
	}
}

func TestSupplyLadder(t *testing.T) {
	par := func(a, b float64) float64 { return a * b / (a + b) }
	cases := []struct {
		r           float64
		beans, full bool
	}{
		{-1, false, false},
		{SupplyBeansOhms, true, false},
		{SupplyBinOhms, false, true},
		{par(SupplyBeansOhms, SupplyBinOhms), true, true},
	}
	for _, c := range cases {
		for _, k := range []float64{0.95, 1, 1.05} {
			adc := uint16(65535)
			if c.r >= 0 {
				adc = divider(c.r * k)
			}
			b, f := DecodeSupplies(adc)
			if b != c.beans || f != c.full {
				t.Errorf("%.0f Ω ×%.2f: beans %v bin %v", c.r, k, b, f)
			}
		}
	}
}

func TestFlowMeter(t *testing.T) {
	f := FlowMeter{PulsesPerLitre: 5880}
	for i := 0; i < 5880*3; i++ {
		f.Sample(true)
		f.Sample(true) // held high: no double count
		f.Sample(false)
	}
	if f.Total() != 30000 {
		t.Errorf("3 litres measured as %d deci-ml", f.Total())
	}
}

func TestShiftLEDs(t *testing.T) {
	c := controller.Commands{LedReady: true, LedError: true, LedNeedCup: true, LedStandby: true}
	if got := ShiftLEDs(&c); got != LedReady|LedError|LedNeedCup|LedStandby {
		t.Errorf("got %08b", got)
	}
}

// ---- storage ----

type mem struct {
	b      [1024]byte
	writes int
}

func newMem() *mem {
	m := &mem{}
	for i := range m.b {
		m.b[i] = 0xff // erased EEPROM
	}
	return m
}
func (m *mem) Load(a uint16) byte     { return m.b[a] }
func (m *mem) Store(a uint16, v byte) { m.b[a] = v; m.writes++ }

func TestLayoutFits(t *testing.T) {
	if EEPROMSize > 1024 {
		t.Fatalf("layout needs %d bytes", EEPROMSize)
	}
	end := func(start int, n byte) int { return start + headerSize + int(n) + 1 }
	if end(addrStatsA, statsLen) > addrStatsB || end(addrStatsB, statsLen) > addrFaults {
		t.Fatalf("stats record (%d bytes) overlaps", statsLen)
	}
	if end(addrPrefs, prefsLen) > addrStatsA {
		t.Fatalf("prefs record (%d bytes) overlaps", prefsLen)
	}
	if addrFaults+faultSlots*faultSize > addrRecipes {
		t.Fatal("fault log overlaps recipes")
	}
	t.Logf("EEPROM: prefs %d, stats %d, recipes %d bytes; %d of 1024 used", prefsLen, statsLen, recipesLen, EEPROMSize)
}

func TestPrefsRoundTrip(t *testing.T) {
	m := newMem()
	var p controller.Prefs
	if ok := LoadPrefs(m, &p); ok || p != controller.DefaultPrefs {
		t.Fatal("blank EEPROM should give defaults")
	}
	p = controller.DefaultPrefs
	p.BrewTemp, p.Dose, p.ShotScale, p.IdleOffMin = 935, 95, 120, 45
	p.Slots[0] = controller.Slot{Days: 0x1f, From: 405, To: 540}
	SavePrefs(m, &p)
	var got controller.Prefs
	ok := LoadPrefs(m, &got)
	if !ok || got != p {
		t.Fatalf("got %+v ok=%v", got, ok)
	}
	// Saving the same thing again writes nothing.
	w := m.writes
	SavePrefs(m, &p)
	if m.writes != w {
		t.Errorf("unchanged save wrote %d bytes", m.writes-w)
	}
	// Flip a bit: the CRC catches it and we get defaults.
	m.b[addrPrefs+headerSize+2] ^= 0x04
	if ok := LoadPrefs(m, &got); ok || got != controller.DefaultPrefs {
		t.Errorf("corrupt prefs accepted: %+v", got)
	}
}

func TestPrefsOutOfRangeAreClamped(t *testing.T) {
	m := newMem()
	p := controller.DefaultPrefs
	p.BrewTemp = 1500 // a validly-checksummed but dangerous value
	SavePrefs(m, &p)
	var got controller.Prefs
	LoadPrefs(m, &got)
	if got.BrewTemp != controller.MaxBrewTemp {
		t.Errorf("brew temp %d", got.BrewTemp)
	}
}

func TestStatsAlternateSlotsAndSurviveTornWrite(t *testing.T) {
	m := newMem()
	st := &StatsStore{e: m}
	var s controller.Stats
	st.Load(&s)
	if s != (controller.Stats{}) {
		t.Fatal("blank EEPROM should give zero stats")
	}
	for i := 1; i <= 5; i++ {
		s.Shots = uint32(i)
		st.Save(&s)
	}
	var got controller.Stats
	(&StatsStore{e: m}).Load(&got)
	if got.Shots != 5 {
		t.Fatalf("loaded shots %d, want 5", got.Shots)
	}
	// Power cut halfway through the next save: corrupt the slot being written.
	s.Shots = 6
	st.Save(&s)
	newest := uint16(addrStatsA)
	if st.seq%2 == 1 {
		newest = addrStatsB
	}
	m.b[newest+headerSize+10] ^= 0xff
	(&StatsStore{e: m}).Load(&got)
	if got.Shots != 5 {
		t.Errorf("after torn write got shots %d, want the previous 5", got.Shots)
	}
}

func TestFaultLogRing(t *testing.T) {
	m := newMem()
	var l FaultLog
	l.Open(m)
	for i := 0; i < 20; i++ {
		l.Append(uint16(i), 100, controller.EvAbort, uint8(i))
	}
	l.Open(m) // as after a reboot
	var got []uint8
	for seq := l.First(); seq < l.End(); seq++ {
		if e, ok := l.Get(seq); ok {
			got = append(got, e.A)
		}
	}
	if len(got) != faultSlots || got[0] != 4 || got[len(got)-1] != 19 {
		t.Fatalf("got %v", got)
	}
	l.Clear()
	l.Open(m)
	if n := int(l.End() - l.First()); n != 0 {
		t.Errorf("%d entries after clear", n)
	}
}
