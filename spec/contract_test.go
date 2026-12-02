package spec

import (
	"strconv"
	"strings"
	"testing"
	"time"
)

// The serial protocol is the contract between the controller and anything
// that talks to it (the touchscreen, a PC). Its codes are spelled out here
// on purpose, rather than imported, so that a rewrite which changes them
// fails this suite.

// Modes (status field 1).
const (
	ModeIdle    = 0
	ModeBrewing = 1
	ModeCleanup = 2
	ModeHalted  = 3
)

// Faults.
const (
	FaultNone        = 0
	FaultNoWater     = 1
	FaultNoBeans     = 2
	FaultBinFull     = 3
	FaultNoCup       = 4
	FaultBrewerStuck = 5
	FaultHeatTimeout = 6
	FaultNoFlow      = 7
	FaultOverheat    = 8
	FaultSensor      = 9
	FaultCancelled   = 10
)

// Recipe steps.
const (
	OpEnd      = 0
	OpHeat     = 1
	OpGrind    = 2
	OpTamp     = 3
	OpExtract  = 4
	OpEject    = 5
	OpHotWater = 6
)

// Events ("E t code a b").
const (
	EvBoot    = 1  // a = boot reason
	EvOrder   = 2  // a = recipe slot (0-5)
	EvRefused = 3  // a = fault, b = slot
	EvStep    = 4  // a = op, b = argument
	EvShot    = 5  // a = slot, b = extraction deci-seconds
	EvDone    = 6  // a = slot, b = deci-ml poured
	EvAbort   = 7  // a = fault
	EvHalt    = 8  // a = fault
	EvCleaned = 9  // brewer emptied after an abort
	EvStandby = 10 // a = reason
	EvWake    = 11 // a = reason
	EvPrefs   = 12
	EvRecipe  = 13 // a = slot
)

// Boot reasons and standby/wake reasons.
const (
	BootPowerOn  = 0
	BootWatchdog = 1

	ReasonButton   = 0
	ReasonIdle     = 1
	ReasonSchedule = 2
	ReasonConsole  = 3
)

// Error codes ("X code").
const (
	ErrUnknown = 1
	ErrArgs    = 2
	ErrNoClock = 3
)

// EventName is a short name for an event code, for messages and goldens.
func EventName(code int) string {
	names := map[int]string{EvBoot: "boot", EvOrder: "order", EvRefused: "refused", EvStep: "step",
		EvShot: "shot", EvDone: "done", EvAbort: "abort", EvHalt: "halt", EvCleaned: "cleaned",
		EvStandby: "standby", EvWake: "wake", EvPrefs: "prefs", EvRecipe: "recipe"}
	if n, ok := names[code]; ok {
		return n
	}
	return "ev" + strconv.Itoa(code)
}

// ---- parsed replies ----

// Status is the reply to "s".
type Status struct {
	Mode, Standby, Fault, Recipe, Op int
	Temp, Setpoint                   int // deci-°C
	BrewerPos                        int
	Cup, WaterLow, BeansLow, BinFull bool
	WeekMinute                       int // local, 65535 = no clock
	UptimeS                          int
}

func ints(t *testing.T, line, tag string, n int) []int {
	t.Helper()
	f := strings.Fields(line)
	if len(f) != n+1 || f[0] != tag {
		t.Fatalf("expected %q line with %d numbers, got %q", tag, n, line)
	}
	out := make([]int, n)
	for i := range out {
		v, err := strconv.Atoi(f[i+1])
		if err != nil {
			t.Fatalf("bad number in %q", line)
		}
		out[i] = v
	}
	return out
}

// expectOK checks that a reply ends with "K" (or "K 1" when clamped is
// allowed) and returns the data lines before it.
func expectOK(t *testing.T, reply []string) []string {
	t.Helper()
	if len(reply) == 0 || (reply[len(reply)-1] != "K" && reply[len(reply)-1] != "K 1") {
		t.Fatalf("expected a reply ending in K, got %q", reply)
	}
	return reply[:len(reply)-1]
}

func (r *Rig) Status() Status {
	r.t.Helper()
	d := expectOK(r.t, r.Raw("s"))
	n := ints(r.t, d[0], "S", 14)
	return Status{n[0], n[1], n[2], n[3], n[4], n[5], n[6], n[7], n[8] == 1, n[9] == 1, n[10] == 1, n[11] == 1, n[12], n[13]}
}

func (r *Rig) Mode() int { return r.Status().Mode }

// Settings is the reply to "p".
type Settings struct {
	Temp, Dose, Shot, IdleMin, Zone, DST int
	Slots                                [4][3]int // days, from, to
}

func (r *Rig) Settings() Settings {
	r.t.Helper()
	d := expectOK(r.t, r.Raw("p"))
	if len(d) != 5 {
		r.t.Fatalf("settings reply %q", d)
	}
	n := ints(r.t, d[0], "P", 6)
	s := Settings{Temp: n[0], Dose: n[1], Shot: n[2], IdleMin: n[3], Zone: n[4], DST: n[5]}
	for i := 0; i < 4; i++ {
		v := ints(r.t, d[i+1], "PS", 4)
		if v[0] != i+1 {
			r.t.Fatalf("slot line %q out of order", d[i+1])
		}
		s.Slots[i] = [3]int{v[1], v[2], v[3]}
	}
	return s
}

// Recipe is one line of the reply to "r".
type Recipe struct {
	Pucks, Shot, Water, Dose, Temp int // deci units; 0 dose/temp = default
	Name                           string
}

func (r *Rig) Recipes() [6]Recipe {
	r.t.Helper()
	d := expectOK(r.t, r.Raw("r"))
	if len(d) != 6 {
		r.t.Fatalf("recipes reply %q", d)
	}
	var out [6]Recipe
	for i, line := range d {
		f := strings.SplitN(line, " ", 8)
		if len(f) != 8 || f[0] != "R" || f[1] != strconv.Itoa(i) {
			r.t.Fatalf("recipe line %q", line)
		}
		n := ints(r.t, strings.Join(f[:7], " "), "R", 6)
		out[i] = Recipe{n[1], n[2], n[3], n[4], n[5], f[7]}
	}
	return out
}

// Stats is the reply to "t".
type Stats struct {
	Boots, Watchdogs, Shots, Pucks, WaterDml, GroundDg, HeaterS, PumpS int
	ShotMinDs, ShotMaxDs, ShotSumDs, TempSum                           int
	Drinks                                                             [6]int
	Faults                                                             [10]int // index = fault code - 1
}

func (r *Rig) Stats() Stats {
	r.t.Helper()
	d := expectOK(r.t, r.Raw("t"))
	if len(d) != 3 {
		r.t.Fatalf("stats reply %q", d)
	}
	n := ints(r.t, d[0], "T", 12)
	s := Stats{n[0], n[1], n[2], n[3], n[4], n[5], n[6], n[7], n[8], n[9], n[10], n[11], [6]int{}, [10]int{}}
	copy(s.Drinks[:], ints(r.t, d[1], "TD", 6))
	copy(s.Faults[:], ints(r.t, d[2], "TF", 10))
	return s
}

// LogEntry is one line of the reply to "l": the persistent fault log.
type LogEntry struct {
	Seq, Boot, WeekMinute, Code, A int
}

func (r *Rig) FaultLog() []LogEntry {
	r.t.Helper()
	var out []LogEntry
	for _, line := range expectOK(r.t, r.Raw("l")) {
		n := ints(r.t, line, "L", 5)
		out = append(out, LogEntry{n[0], n[1], n[2], n[3], n[4]})
	}
	return out
}

// ---- event helpers ----

// codes lists the event codes in evs, for comparing sequences.
func codes(evs []Event) []int {
	out := make([]int, len(evs))
	for i, e := range evs {
		out[i] = e.Code
	}
	return out
}

// find returns the events with the given code.
func find(evs []Event, code int) []Event {
	var out []Event
	for _, e := range evs {
		if e.Code == code {
			out = append(out, e)
		}
	}
	return out
}

// steps lists the (op, argument) pairs of the step events in evs.
func steps(evs []Event) [][2]int {
	var out [][2]int
	for _, e := range find(evs, EvStep) {
		out = append(out, [2]int{e.A, e.B})
	}
	return out
}

// ---- common flows ----

// Brew presses slot and waits for the drink to be made, failing on a
// refusal or abort. It returns the events of this drink.
func (r *Rig) Brew(slot int) []Event {
	r.t.Helper()
	mark := r.Mark()
	r.Press(slot)
	r.MustRunUntil(time.Second, "the order to start", func() bool {
		return len(find(r.EventsSince(mark), EvOrder)) > 0 || len(find(r.EventsSince(mark), EvRefused)) > 0
	})
	if ref := find(r.EventsSince(mark), EvRefused); len(ref) > 0 {
		r.t.Fatalf("slot %d refused: fault %d", slot, ref[0].A)
	}
	r.MustRunUntil(15*time.Minute, "the drink to finish", func() bool {
		evs := r.EventsSince(mark)
		return len(find(evs, EvDone)) > 0 || len(find(evs, EvAbort)) > 0 || len(find(evs, EvHalt)) > 0
	})
	evs := r.EventsSince(mark)
	if ab := append(find(evs, EvAbort), find(evs, EvHalt)...); len(ab) > 0 {
		r.t.Fatalf("slot %d stopped: %v", slot, ab)
	}
	r.Run(100 * time.Millisecond)
	return r.EventsSince(mark)
}

// WarmUp waits until the ready light is on.
func (r *Rig) WarmUp() {
	r.t.Helper()
	r.MustRunUntil(10*time.Minute, "the ready light", func() bool { return r.Lights().Ready })
}

// within checks |got-want| <= tol.
func within(t *testing.T, what string, got, want, tol float64) {
	t.Helper()
	if got < want-tol || got > want+tol {
		t.Errorf("%s = %.2f, want %.2f ± %.2f", what, got, want, tol)
	}
}

// noSpill checks nothing beyond a drip was spilled. The controller acts
// every 10 ms, so a cup pulled mid-tick can catch one tick of flow.
func noSpill(t *testing.T, r *Rig) {
	t.Helper()
	w, g := r.Spilled()
	if w > 0.1 || g > 0 {
		t.Errorf("spilled %.2f ml water, %.2f g grounds", w, g)
	}
}
