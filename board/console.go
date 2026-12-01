package board

import "github.com/lmis/coffee-machine/controller"

// Console is a line-based command interface on the serial port. It also
// streams the event log as it happens. It is written without fmt or
// allocation so it fits on the Uno.
//
//	status | stats | log | prefs
//	set temp 93.5 | set dose 9.5 | set shot 110 | set idle 30
//	sched | sched 1 weekdays 06:45 09:00 | sched 1 off
//	time | time mon 07:30
//	brew doppio | cancel | on | off
//	defaults | clear stats | clear log | stream on|off
type Console struct {
	fw     *Firmware
	out    Writer
	Stream bool

	line [48]byte
	n    int
}

// Input handles one received byte.
func (c *Console) Input(b byte) {
	switch b {
	case '\r', '\n':
		if c.n > 0 {
			c.exec(c.line[:c.n])
		}
		c.n = 0
	case 8, 127: // backspace
		if c.n > 0 {
			c.n--
		}
	default:
		if c.n < len(c.line) {
			c.line[c.n] = b
			c.n++
		}
	}
}

// ---- output ----

func (c *Console) s(str string) {
	if c.out == nil {
		return
	}
	for i := 0; i < len(str); i++ {
		c.out.WriteByte(str[i])
	}
}

func (c *Console) nl() { c.s("\n") }

func (c *Console) u(v uint32) {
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
		c.out.WriteByte(buf[i])
	}
}

func (c *Console) i(v int32) {
	if v < 0 {
		c.s("-")
		v = -v
	}
	c.u(uint32(v))
}

// deci prints a deci-unit value with one decimal: 925 -> "92.5".
func (c *Console) deci(v int32) {
	if v < 0 {
		c.s("-")
		v = -v
	}
	c.u(uint32(v / 10))
	c.s(".")
	c.u(uint32(v % 10))
}

func (c *Console) two(v uint16) {
	c.out.WriteByte(byte('0' + v/10%10))
	c.out.WriteByte(byte('0' + v%10))
}

const dayNames = "MonTueWedThuFriSatSun"

func (c *Console) clock(m uint16, ok bool) {
	if !ok || m >= controller.MinutesPerWeek {
		c.s("--- --:--")
		return
	}
	d := m / controller.MinutesPerDay
	c.s(dayNames[d*3 : d*3+3])
	c.s(" ")
	c.hhmm(m % controller.MinutesPerDay)
}

func (c *Console) hhmm(t uint16) {
	c.two(t / 60)
	c.s(":")
	c.two(t % 60)
}

func (c *Console) days(mask uint8) {
	const letters = "MTWTFSS"
	for i := 0; i < 7; i++ {
		if mask&(1<<i) != 0 {
			c.out.WriteByte(letters[i])
		} else {
			c.s("-")
		}
	}
}

func (c *Console) ok()             { c.s("ok\n") }
func (c *Console) fail(why string) { c.s("error: "); c.s(why); c.nl() }

// ---- parsing ----

func eq(b []byte, s string) bool {
	if len(b) != len(s) {
		return false
	}
	for i := range b {
		x := b[i]
		if x >= 'A' && x <= 'Z' {
			x += 'a' - 'A'
		}
		if x != s[i] {
			return false
		}
	}
	return true
}

func fields(b []byte, out *[6][]byte) int {
	n := 0
	for i := 0; i < len(b) && n < len(out); {
		for i < len(b) && b[i] == ' ' {
			i++
		}
		j := i
		for j < len(b) && b[j] != ' ' {
			j++
		}
		if j > i {
			out[n] = b[i:j]
			n++
		}
		i = j
	}
	return n
}

func parseUint(b []byte) (uint32, bool) {
	if len(b) == 0 || len(b) > 9 {
		return 0, false
	}
	var v uint32
	for _, x := range b {
		if x < '0' || x > '9' {
			return 0, false
		}
		v = v*10 + uint32(x-'0')
	}
	return v, true
}

// parseDeci parses "93.5" or "93" into deci-units.
func parseDeci(b []byte) (int32, bool) {
	whole, frac := b, []byte(nil)
	for i, x := range b {
		if x == '.' {
			whole, frac = b[:i], b[i+1:]
			break
		}
	}
	w, ok := parseUint(whole)
	if !ok || len(frac) > 1 {
		return 0, false
	}
	v := int32(w) * 10
	if len(frac) == 1 {
		if frac[0] < '0' || frac[0] > '9' {
			return 0, false
		}
		v += int32(frac[0] - '0')
	}
	return v, true
}

func parseHHMM(b []byte) (uint16, bool) {
	if len(b) != 5 || b[2] != ':' {
		return 0, false
	}
	h, ok1 := parseUint(b[:2])
	m, ok2 := parseUint(b[3:])
	if !ok1 || !ok2 || h > 24 || m > 59 || h == 24 && m != 0 {
		return 0, false
	}
	return uint16(h*60 + m), true
}

func parseDay(b []byte) (uint16, bool) {
	if len(b) < 3 {
		return 0, false
	}
	for d := uint16(0); d < 7; d++ {
		if eq(b[:3], lower3(dayNames[d*3:d*3+3])) {
			return d, true
		}
	}
	return 0, false
}

func lower3(s string) string {
	switch s {
	case "Mon":
		return "mon"
	case "Tue":
		return "tue"
	case "Wed":
		return "wed"
	case "Thu":
		return "thu"
	case "Fri":
		return "fri"
	case "Sat":
		return "sat"
	}
	return "sun"
}

func parseDays(b []byte) (uint8, bool) {
	switch {
	case eq(b, "weekdays"):
		return 0x1f, true
	case eq(b, "weekend"):
		return 0x60, true
	case eq(b, "daily"):
		return 0x7f, true
	case len(b) == 7:
		var m uint8
		for i, x := range b {
			if x != '-' && x != '.' {
				m |= 1 << i
			}
		}
		return m, true
	}
	return 0, false
}

func recipeByName(b []byte) (controller.RecipeID, bool) {
	if eq(b, "water") || eq(b, "hotwater") {
		return controller.HotWater, true
	}
	for id := controller.RecipeID(0); id < controller.NumRecipes; id++ {
		if eq(b, controller.Recipes[id].Name) {
			return id, true
		}
	}
	return 0, false
}

// ---- commands ----

func (c *Console) exec(line []byte) {
	var a [6][]byte
	n := fields(line, &a)
	if n == 0 {
		return
	}
	fw, ctrl := c.fw, c.fw.Ctrl
	cmd := a[0]
	switch {
	case eq(cmd, "help"):
		c.s("status stats log prefs | set temp|dose|shot|idle N | sched [N days HH:MM HH:MM|off] | time [day HH:MM] | brew NAME | cancel | on | off | defaults | clear stats|log | stream on|off\n")
	case eq(cmd, "status"):
		c.status()
	case eq(cmd, "stats"):
		c.stats()
	case eq(cmd, "log"):
		c.faultLog()
	case eq(cmd, "prefs"):
		c.prefs()
	case eq(cmd, "sched") && n == 1:
		c.sched()
	case eq(cmd, "set") && n == 3:
		c.set(a[1], a[2])
	case eq(cmd, "sched"):
		c.setSched(a[:n])
	case eq(cmd, "time") && n == 1:
		c.clock(fw.In.Clock, fw.In.ClockOK)
		c.nl()
	case eq(cmd, "time") && n == 3:
		d, ok1 := parseDay(a[1])
		t, ok2 := parseHHMM(a[2])
		if !ok1 || !ok2 || t >= controller.MinutesPerDay {
			c.fail("usage: time mon 07:30")
			return
		}
		m := d*controller.MinutesPerDay + t
		if !fw.Pins.SetClock(m) {
			c.fail("no clock")
			return
		}
		fw.In.Clock, fw.In.ClockOK = m, true
		c.ok()
	case eq(cmd, "brew") && n >= 2:
		id, ok := recipeByName(a[1])
		if n == 3 && eq(a[1], "hot") && eq(a[2], "water") {
			id, ok = controller.HotWater, true
		}
		if !ok {
			c.fail("unknown drink")
			return
		}
		ctrl.Press(controller.RecipeButton(id))
		c.ok()
	case eq(cmd, "cancel"):
		if ctrl.Mode() == controller.ModeBrewing {
			ctrl.Press(controller.BtnCancel)
		}
		c.ok()
	case eq(cmd, "on"):
		ctrl.SetStandby(fw.last, false)
		c.ok()
	case eq(cmd, "off"):
		ctrl.SetStandby(fw.last, true)
		c.ok()
	case eq(cmd, "defaults"):
		ctrl.SetPrefs(fw.last, controller.DefaultPrefs)
		c.savePrefs()
		c.ok()
	case eq(cmd, "clear") && n == 2 && eq(a[1], "stats"):
		ctrl.SetStats(controller.Stats{})
		fw.stats.Save(ctrl.Stats())
		c.ok()
	case eq(cmd, "clear") && n == 2 && eq(a[1], "log"):
		fw.faults.Clear()
		c.ok()
	case eq(cmd, "stream") && n == 2:
		c.Stream = eq(a[1], "on")
		c.ok()
	default:
		c.fail("unknown command, try help")
	}
}

func (c *Console) savePrefs() {
	p := c.fw.Ctrl.Prefs()
	SavePrefs(c.fw.store, &p)
}

func (c *Console) set(key, val []byte) {
	p := c.fw.Ctrl.Prefs()
	var v int32
	var ok bool
	switch {
	case eq(key, "temp"):
		v, ok = parseDeci(val)
		p.BrewTemp = v
	case eq(key, "dose"):
		v, ok = parseDeci(val)
		p.Dose = v
	case eq(key, "shot"):
		var u uint32
		u, ok = parseUint(val)
		p.ShotScale = int32(u)
	case eq(key, "idle"):
		var u uint32
		u, ok = parseUint(val)
		p.IdleOffMin = int32(u)
	default:
		c.fail("set temp|dose|shot|idle")
		return
	}
	if !ok {
		c.fail("bad number")
		return
	}
	clamped := c.fw.Ctrl.SetPrefs(c.fw.last, p)
	c.savePrefs()
	if clamped {
		c.s("clamped to limits: ")
		c.prefs()
		return
	}
	c.ok()
}

func (c *Console) setSched(a [][]byte) {
	i, ok := parseUint(a[1])
	if !ok || i < 1 || i > controller.NumSlots {
		c.fail("slot 1-4")
		return
	}
	p := c.fw.Ctrl.Prefs()
	s := &p.Slots[i-1]
	switch {
	case len(a) == 3 && eq(a[2], "off"):
		*s = controller.Slot{}
	case len(a) == 5:
		d, ok1 := parseDays(a[2])
		from, ok2 := parseHHMM(a[3])
		to, ok3 := parseHHMM(a[4])
		if !ok1 || !ok2 || !ok3 || from >= to {
			c.fail("usage: sched 1 weekdays 06:45 09:00")
			return
		}
		*s = controller.Slot{Days: d, From: from, To: to}
	default:
		c.fail("usage: sched 1 weekdays 06:45 09:00")
		return
	}
	c.fw.Ctrl.SetPrefs(c.fw.last, p)
	c.savePrefs()
	c.ok()
}

func (c *Console) status() {
	fw, ctrl := c.fw, c.fw.Ctrl
	in := &fw.In
	c.s("mode ")
	c.s(ctrl.Mode().String())
	if ctrl.Standby() {
		c.s(" (standby)")
	}
	if r := ctrl.Recipe(); r != nil {
		c.s(" ")
		c.s(r.Name())
		c.s(": ")
		c.s(ctrl.CurrentStep().Op.String())
	}
	if f := ctrl.Fault(); f != controller.FaultNone {
		c.s(", last fault: ")
		c.s(f.String())
	}
	c.s("\nboiler ")
	c.deci(in.BoilerTemp)
	c.s(" C, set ")
	c.deci(ctrl.Setpoint())
	c.s(" | brewer ")
	c.i(in.BrewerPos)
	c.s("% | cup ")
	c.yes(in.CupPresent)
	c.s(" | water low ")
	c.yes(in.WaterLow)
	c.s(" | beans low ")
	c.yes(in.BeansLow)
	c.s(" | bin full ")
	c.yes(in.GroundsBinFull)
	c.s("\nclock ")
	c.clock(in.Clock, in.ClockOK)
	c.s(" | uptime ")
	c.u(fw.last / 1000)
	c.s(" s\n")
}

func (c *Console) yes(b bool) {
	if b {
		c.s("yes")
	} else {
		c.s("no")
	}
}

func (c *Console) stats() {
	s := c.fw.Ctrl.Stats()
	c.s("drinks ")
	c.u(s.TotalDrinks())
	for id := controller.RecipeID(0); id < controller.NumRecipes; id++ {
		c.s(" | ")
		c.s(id.String())
		c.s(" ")
		c.u(uint32(s.Drinks[id]))
	}
	c.s("\nshots ")
	c.u(s.Shots)
	c.s(" | extraction min/avg/max ")
	c.deci(int32(s.ShotTimeMin))
	c.s("/")
	c.deci(int32(s.ShotTimeAvg()))
	c.s("/")
	c.deci(int32(s.ShotTimeMax))
	c.s(" s | brew temp avg ")
	c.deci(int32(s.ShotTempAvg()))
	c.s(" C\nwater ")
	c.u(s.WaterDeciMl / 10)
	c.s(" ml | ground ")
	c.deci(int32(s.GroundDeciG))
	c.s(" g | pucks ")
	c.u(s.Pucks)
	c.s("\nheater ")
	c.u(s.HeaterSec)
	c.s(" s | pump ")
	c.u(s.PumpSec)
	c.s(" s | boots ")
	c.u(uint32(s.Boots))
	c.s(" | watchdog resets ")
	c.u(uint32(s.WatchdogResets))
	c.s("\nfaults")
	none := true
	for f := controller.Fault(1); f < controller.NumFaults; f++ {
		if s.Faults[f] > 0 {
			none = false
			c.s(" | ")
			c.s(f.String())
			c.s(" ")
			c.u(uint32(s.Faults[f]))
		}
	}
	if none {
		c.s(" none")
	}
	c.nl()
}

func (c *Console) prefs() {
	p := c.fw.Ctrl.Prefs()
	c.s("temp ")
	c.deci(p.BrewTemp)
	c.s(" C | dose ")
	c.deci(p.Dose)
	c.s(" g | shot ")
	c.i(p.ShotScale)
	c.s("% | idle ")
	c.i(p.IdleOffMin)
	c.s(" min\n")
	c.sched()
}

func (c *Console) sched() {
	p := c.fw.Ctrl.Prefs()
	for i, s := range p.Slots {
		c.s("sched ")
		c.u(uint32(i + 1))
		c.s(" ")
		if s.Days == 0 {
			c.s("off\n")
			continue
		}
		c.days(s.Days)
		c.s(" ")
		c.hhmm(s.From)
		c.s("-")
		c.hhmm(s.To)
		c.nl()
	}
}

func (c *Console) faultLog() {
	any := false
	c.fw.faults.Each(func(e FaultEntry) {
		any = true
		c.s("#")
		c.u(uint32(e.Seq))
		c.s(" boot ")
		c.u(uint32(e.Boot))
		c.s(" ")
		c.clock(e.Clock, e.Clock != 0xffff)
		c.s(" ")
		c.eventText(e.Code, e.A, 0)
		c.nl()
	})
	if !any {
		c.s("no faults logged\n")
	}
}

// event prints one streamed log event.
func (c *Console) event(e *controller.Event) {
	if c.out == nil {
		return
	}
	c.s("[")
	c.deci(int32(e.T / 100))
	c.s("s] ")
	c.eventText(e.Code, e.A, e.B)
	c.nl()
}

func (c *Console) eventText(code controller.EventCode, a uint8, b int16) {
	switch code {
	case controller.EvBoot:
		c.s("boot: ")
		c.s(controller.BootReason(a).String())
	case controller.EvOrder:
		c.s("order ")
		c.s(controller.RecipeID(a).String())
	case controller.EvRefused:
		c.s("refused: ")
		c.s(controller.Fault(a).String())
	case controller.EvStep:
		c.s(controller.Op(a).String())
		if b != 0 {
			c.s(" ")
			c.deci(int32(b))
		}
	case controller.EvShot:
		c.s("shot pulled in ")
		c.deci(int32(b))
		c.s(" s")
	case controller.EvDone:
		c.s(controller.RecipeID(a).String())
		c.s(" ready, ")
		c.deci(int32(b))
		c.s(" ml")
	case controller.EvAbort:
		c.s("abort: ")
		c.s(controller.Fault(a).String())
	case controller.EvHalt:
		c.s("HALT: ")
		c.s(controller.Fault(a).String())
	case controller.EvCleaned:
		c.s("brewer emptied and parked")
	case controller.EvStandby:
		c.s("standby (")
		c.s(controller.Reason(a).String())
		c.s(")")
	case controller.EvWake:
		c.s("wake (")
		c.s(controller.Reason(a).String())
		c.s(")")
	case controller.EvPrefs:
		c.s("settings changed")
	default:
		c.s("?")
	}
}
