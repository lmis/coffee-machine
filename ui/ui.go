// Package ui is the touchscreen front end. It runs on a separate board
// (a Raspberry Pi Pico with a 320×240 ILI9341 + XPT2046 touch panel) and
// talks to the coffee machine's controller over the serial protocol, so
// the safety-critical Uno stays small and unchanged. The same code renders
// into a framebuffer in the browser test bench.
//
// It knows nothing about pins: feed it the bytes the machine sends, give
// it touches in screen coordinates, send the commands it returns, and let
// it draw into a gfx.Frame, which the board then sends to the panel.
package ui

import (
	"strconv"
	"strings"

	"github.com/lmis/coffee-machine/controller"
	"github.com/lmis/coffee-machine/ui/gfx"
)

// Screen size.
const (
	W = gfx.W
	H = gfx.H
)

// Machine is what the UI knows about the coffee machine, parsed from the
// protocol (see board.Console).
type Machine struct {
	Known    bool // a status line has arrived
	Mode     controller.Mode
	Standby  bool
	Fault    controller.Fault
	Recipe   int // 255 = none
	Op       controller.Op
	Temp     int // deci-°C
	Setpoint int
	Cup      bool
	WaterLow bool
	BeansLow bool
	BinFull  bool
	Clock    int // minute of week, 65535 = none

	Prefs     controller.Prefs
	PrefsOK   bool
	Recipes   [controller.NumRecipes]RecipeInfo
	Drinks    [controller.NumRecipes]int
	Shots     int
	ShotSum   int // deci-s
	TempSum   int
	WaterDml  int
	GroundDg  int
	Boots     int
	Watchdogs int
	Faults    int
}

// RecipeInfo is one recipe slot as the machine reports it.
type RecipeInfo struct {
	Name string
	Def  controller.RecipeDef
}

type screen uint8

const (
	scrHome screen = iota
	scrSettings
	scrStats
	scrRecipes
	scrEdit
	scrKeys
)

type button struct {
	label      string // what the button says, for tests and accessibility
	x, y, w, h int16
	do         func()
}

// UI is the touchscreen application.
type UI struct {
	M Machine

	scr      screen
	partial  []byte
	out      []string
	buttons  []button
	dirty    bool
	now      uint32
	lastPoll uint32
	lastStat uint32
	started  bool

	recipe  controller.Recipe // the drink being made, rebuilt locally from prefs
	stepIdx int

	editID   int    // recipe slot being edited
	keys     []byte // name being typed
	shift    bool
	toast    string
	toastBad bool
	toastEnd uint32
}

// New returns a UI that will start by asking the machine for its state.
func New() *UI {
	u := &UI{dirty: true}
	u.M.Recipe = 255
	u.M.Clock = 65535
	for i := range u.M.Recipes {
		u.M.Recipes[i] = RecipeInfo{Name: controller.DefaultNames[i], Def: controller.DefaultRecipes[i]}
	}
	return u
}

// Screen names the current screen (for tests and the web bench).
func (u *UI) Screen() string {
	switch u.scr {
	case scrSettings:
		return "settings"
	case scrStats:
		return "stats"
	case scrRecipes:
		return "recipes"
	case scrEdit:
		return "edit"
	case scrKeys:
		return "keyboard"
	}
	if u.brewing() {
		return "brewing"
	}
	return "home"
}

func (u *UI) send(cmd string) { u.out = append(u.out, cmd) }

// Tick advances the UI clock and returns the protocol commands to send to
// the machine now.
func (u *UI) Tick(now uint32) []string {
	u.now = now
	if !u.started {
		u.started = true
		u.send("p")
		u.send("r")
		u.send("t")
		u.send("s")
		u.lastPoll = now
	}
	if now-u.lastPoll >= 500 {
		u.lastPoll = now
		u.send("s")
	}
	if u.scr == scrStats && now-u.lastStat >= 3000 {
		u.lastStat = now
		u.send("t")
	}
	if u.toast != "" && now > u.toastEnd {
		u.toast = ""
		u.dirty = true
	}
	out := u.out
	u.out = nil
	return out
}

// Feed consumes bytes received from the machine.
func (u *UI) Feed(b []byte) {
	for _, c := range b {
		if c == '\n' {
			u.line(string(u.partial))
			u.partial = u.partial[:0]
		} else if len(u.partial) < 160 {
			u.partial = append(u.partial, c)
		}
	}
}

func atoiAll(f []string) ([]int, bool) {
	n := make([]int, len(f))
	for i, s := range f {
		v, err := strconv.Atoi(s)
		if err != nil {
			return nil, false
		}
		n[i] = v
	}
	return n, true
}

func (u *UI) line(l string) {
	if strings.HasPrefix(l, "R ") {
		u.recipeLine(l)
		return
	}
	f := strings.Fields(l)
	if len(f) == 0 {
		return
	}
	n, ok := atoiAll(f[1:])
	if !ok {
		return
	}
	m := &u.M
	before := *m
	switch f[0] {
	case "S":
		if len(n) < 14 {
			return
		}
		m.Known = true
		m.Mode, m.Standby, m.Fault = controller.Mode(n[0]), n[1] != 0, controller.Fault(n[2])
		m.Recipe, m.Op = n[3], controller.Op(n[4])
		m.Temp, m.Setpoint = n[5], n[6]
		m.Cup, m.WaterLow, m.BeansLow, m.BinFull = n[8] != 0, n[9] != 0, n[10] != 0, n[11] != 0
		m.Clock = n[12]
		// Temperature and clock change constantly; redraw only when the
		// shown value changes (whole degree, minute).
		if m.Temp/10 != before.Temp/10 || m.Clock != before.Clock {
			u.dirty = true
		}
		if m.Recipe != before.Recipe && m.Recipe != 255 && m.Recipe < int(controller.NumRecipes) {
			u.build()
			u.stepIdx = -1
		}
	case "P":
		if len(n) >= 4 {
			m.Prefs.BrewTemp, m.Prefs.Dose, m.Prefs.ShotScale, m.Prefs.IdleOffMin = int32(n[0]), int32(n[1]), int32(n[2]), int32(n[3])
			m.PrefsOK = true
			u.build() // the drink being made may predate the settings arriving
		}
	case "PS":
		if len(n) >= 4 && n[0] >= 1 && n[0] <= controller.NumSlots {
			m.Prefs.Slots[n[0]-1] = controller.Slot{Days: uint8(n[1]), From: uint16(n[2]), To: uint16(n[3])}
		}
	case "T":
		if len(n) >= 12 {
			m.Boots, m.Watchdogs, m.Shots = n[0], n[1], n[2]
			m.WaterDml, m.GroundDg = n[4], n[5]
			m.ShotSum, m.TempSum = n[10], n[11]
		}
	case "TD":
		for i := 0; i < len(n) && i < len(m.Drinks); i++ {
			m.Drinks[i] = n[i]
		}
	case "TF":
		m.Faults = 0
		for _, v := range n {
			m.Faults += v
		}
	case "E":
		if len(n) >= 4 {
			u.event(controller.EventCode(n[1]), n[2], n[3])
		}
		u.dirty = true
		return
	}
	if *m != before {
		// Ignore pure temperature/clock jitter, handled above.
		t := before
		t.Temp, t.Clock = m.Temp, m.Clock
		if t != *m {
			u.dirty = true
		}
	}
}

// recipeLine parses "R id pucks shot water dose temp name…".
func (u *UI) recipeLine(l string) {
	f := strings.SplitN(l, " ", 8)
	if len(f) < 8 {
		return
	}
	n, ok := atoiAll(f[1:7])
	if !ok || n[0] < 0 || n[0] >= int(controller.NumRecipes) {
		return
	}
	r := RecipeInfo{Name: f[7], Def: controller.RecipeDef{
		Pucks: uint8(n[1]), Shot: int16(n[2]), Water: int16(n[3]), Dose: int16(n[4]), Temp: int16(n[5]),
	}}
	if u.M.Recipes[n[0]] != r {
		u.M.Recipes[n[0]] = r
		u.dirty = true
	}
}

func (u *UI) event(code controller.EventCode, a, b int) {
	switch code {
	case controller.EvOrder:
		if a < int(controller.NumRecipes) {
			u.M.Recipe = a
			u.build()
		}
		u.stepIdx = -1
		u.scr = scrHome
	case controller.EvStep:
		u.stepIdx++
	case controller.EvDone:
		u.toast = u.name(a) + " ready · " + strconv.Itoa(b/10) + " ml"
		u.toastBad = false
		u.toastEnd = u.now + 8000
		u.send("t")
	case controller.EvAbort, controller.EvHalt:
		u.toast = "Stopped: " + controller.Fault(a).String()
		u.toastBad = true
		u.toastEnd = u.now + 8000
	case controller.EvRefused:
		u.toast = "Can't brew: " + controller.Fault(a).String()
		u.toastBad = true
		u.toastEnd = u.now + 6000
	case controller.EvPrefs:
		u.send("p")
	case controller.EvRecipe:
		u.send("r")
	}
	u.send("s")
}

// build recreates the steps of the drink being made, as the machine does,
// so the screen can show progress. Until the machine's settings arrive it
// assumes the defaults.
func (u *UI) build() {
	if u.M.Recipe < 0 || u.M.Recipe >= int(controller.NumRecipes) {
		return
	}
	p := &u.M.Prefs
	if !u.M.PrefsOK {
		p = &controller.DefaultPrefs
	}
	id := controller.RecipeID(u.M.Recipe)
	controller.Build(id, &u.M.Recipes[id].Def, p, &u.recipe)
}

func (u *UI) brewing() bool {
	return u.M.Mode == controller.ModeBrewing || u.M.Mode == controller.ModeCleanup
}

// Labels lists the buttons on the current screen, as last drawn.
func (u *UI) Labels() []string {
	l := make([]string, len(u.buttons))
	for i, b := range u.buttons {
		l[i] = b.label
	}
	return l
}

// Find returns the centre of the button labelled label on the current
// screen, as last drawn.
func (u *UI) Find(label string) (x, y int, ok bool) {
	for _, b := range u.buttons {
		if b.label == label {
			return int(b.x + b.w/2), int(b.y + b.h/2), true
		}
	}
	return 0, 0, false
}

// Touch handles a tap at screen coordinates.
func (u *UI) Touch(x, y int) {
	for _, b := range u.buttons {
		if int16(x) >= b.x && int16(x) < b.x+b.w && int16(y) >= b.y && int16(y) < b.y+b.h {
			b.do()
			u.dirty = true
			return
		}
	}
}

func deci(v int) string {
	s := ""
	if v < 0 {
		s, v = "-", -v
	}
	return s + strconv.Itoa(v/10) + "." + strconv.Itoa(v%10)
}

func clockText(m int) string {
	if m < 0 || m >= controller.MinutesPerWeek {
		return ""
	}
	const days = "MonTueWedThuFriSatSun"
	d, t := m/controller.MinutesPerDay, m%controller.MinutesPerDay
	return days[d*3:d*3+3] + " " + two(t/60) + ":" + two(t%60)
}

func two(v int) string {
	if v < 10 {
		return "0" + strconv.Itoa(v)
	}
	return strconv.Itoa(v)
}
