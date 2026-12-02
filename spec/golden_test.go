package spec

import (
	"flag"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"
)

// The golden layer: complete transcripts of canonical sessions, compared
// line by line with spec/testdata/*.golden. Any change in behaviour shows
// up as a diff here, even one the semantic tests tolerate. After an
// intended change, regenerate and review the diff:
//
//	go test ./spec -run Golden -update
//	git diff spec/testdata
//
// Times are rounded to 0.1 s and temperatures to 0.1 °C.
var update = flag.Bool("update", false, "rewrite the golden transcripts in spec/testdata")

func checkGolden(t *testing.T, name, got string) {
	t.Helper()
	path := filepath.Join("testdata", name+".golden")
	if *update {
		if err := os.MkdirAll("testdata", 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(got), 0o644); err != nil {
			t.Fatal(err)
		}
		return
	}
	want, err := os.ReadFile(path)
	if err != nil {
		t.Fatalf("%v (run with -update to create it)", err)
	}
	if got == string(want) {
		return
	}
	g, w := strings.Split(got, "\n"), strings.Split(string(want), "\n")
	for i := 0; i < len(g) || i < len(w); i++ {
		var gl, wl string
		if i < len(g) {
			gl = g[i]
		}
		if i < len(w) {
			wl = w[i]
		}
		if gl != wl {
			t.Fatalf("%s differs from line %d:\n got: %s\nwant: %s\n(run with -update if the change is intended)", path, i+1, gl, wl)
		}
	}
}

// recorder writes a transcript.
type recorder struct {
	b strings.Builder
	r *Rig
}

func (rec *recorder) printf(format string, a ...any) { fmt.Fprintf(&rec.b, format+"\n", a...) }

func (rec *recorder) event(e Event, since time.Duration) {
	rec.printf("%7.1fs  %-8s %3d %5d", (e.T - since).Seconds(), EventName(e.Code), e.A, e.B)
}

func (rec *recorder) events(evs []Event, since time.Duration) {
	for _, e := range evs {
		rec.event(e, since)
	}
}

func onOff(b bool, s string) string {
	if b {
		return s
	}
	return strings.Repeat(".", len(s))
}

// state is one line of physical state.
func (rec *recorder) state() {
	r := rec.r
	o, l, c := r.Outputs(), r.Lights(), r.Cup()
	rec.printf("%7.1fs  boiler %5.1f  brewer %5.1f  out %s%s%s%s%s%s  lights %s%s%s%s%s%s%s%s  cup %5.1f ml %4.1f g  tank %6.1f  beans %5.1f  bin %d",
		r.Elapsed().Seconds(), r.Boiler(), r.Brewer(),
		onOff(o.Heater, "H"), onOff(o.Pump, "P"), onOff(o.Valve, "V"), onOff(o.Grinder, "G"), onOff(o.MotorUp, "U"), onOff(o.MotorDown, "D"),
		onOff(l.Ready, "R"), onOff(l.Busy, "B"), onOff(l.Error, "E"), onOff(l.WaterLow, "W"), onOff(l.BeansLow, "b"), onOff(l.BinFull, "F"), onOff(l.NeedCup, "C"), onOff(l.Standby, "S"),
		c.ML, c.Coffee, r.Tank(), r.Beans(), r.BinPucks())
}

func (rec *recorder) cup() {
	c := rec.r.Cup()
	w, g := rec.r.Spilled()
	rec.printf("cup %.1f ml, %.1f g coffee, %d pucks, water %.1f..%.1f °C; spilled %.2f ml, %.2f g", c.ML, c.Coffee, c.Pucks, c.MinTemp, c.MaxTemp, w, g)
}

// A doppio from cold: every event, and the physical state every 5 s.
func TestGoldenDoppioFromCold(t *testing.T) {
	r := NewRig(t)
	rec := &recorder{r: r}
	mark := r.Mark()
	r.Press(2)
	for !(len(find(r.EventsSince(mark), EvDone)) > 0) && r.Elapsed() < 10*time.Minute {
		r.Run(5 * time.Second)
		rec.state()
	}
	r.Run(5 * time.Second)
	rec.state()
	rec.printf("events:")
	rec.events(r.Events(), 0)
	rec.cup()
	checkGolden(t, "doppio-from-cold", rec.b.String())
}

// Every factory drink on a hot machine: its events and its cup.
func TestGoldenMenu(t *testing.T) {
	rec := &recorder{}
	for slot := 1; slot <= 6; slot++ {
		r := NewRig(t)
		rec.r = r
		r.WarmUp()
		start := r.Elapsed()
		rec.printf("== slot %d", slot)
		rec.events(r.Brew(slot), start)
		rec.cup()
		rec.printf("bin %d, tank %.1f ml, beans %.1f g", r.BinPucks(), r.Tank(), r.Beans())
	}
	checkGolden(t, "menu", rec.b.String())
}

// What happens in each fault: the events from the order to the end.
func TestGoldenFaults(t *testing.T) {
	rec := &recorder{}
	run := func(name string, setup func(r *Rig), during func(r *Rig)) {
		r := NewRig(t)
		rec.r = r
		r.WarmUp()
		setup(r)
		start, mark := r.Elapsed(), r.Mark()
		r.Press(2)
		during(r)
		r.RunUntil(15*time.Minute, func() bool { return !r.Busy() && r.Elapsed()-start > time.Second })
		r.Run(time.Second)
		rec.printf("== %s", name)
		rec.events(r.EventsSince(mark), start)
		rec.cup()
		s := r.Status()
		rec.printf("mode %d fault %d brewer %d; bin %d", s.Mode, s.Fault, s.BrewerPos, r.BinPucks())
	}
	nothing := func(*Rig) {}
	pouring := func(r *Rig) bool { return r.Cup().ML > 10 }
	run("no water", func(r *Rig) { r.SetTank(100) }, nothing)
	run("no beans", func(r *Rig) { r.SetBeans(5) }, nothing)
	run("bin full", func(r *Rig) { r.SetBin(BinCapacity) }, nothing)
	run("no cup", func(r *Rig) { r.RemoveCup() }, nothing)
	run("cup pulled and returned", nothing, func(r *Rig) {
		r.RunUntil(5*time.Minute, func() bool { return pouring(r) })
		r.RemoveCup()
		r.Run(5 * time.Second)
		r.ReturnCup()
	})
	run("tank runs dry", nothing, func(r *Rig) {
		r.RunUntil(5*time.Minute, func() bool { return pouring(r) })
		r.SetTank(0)
	})
	run("beans run out", func(r *Rig) { r.SetBeans(BeansLowBelowG + 3) }, nothing)
	run("cancel", nothing, func(r *Rig) {
		r.RunUntil(5*time.Minute, func() bool { return pouring(r) })
		r.PressCancel()
	})
	run("pump dead", func(r *Rig) { r.Break("pump") }, nothing)
	run("heater dead", func(r *Rig) { r.Break("heater"); r.SetTank(1500) }, nothing)
	run("brewer stuck", func(r *Rig) { r.Break("brewer") }, nothing)
	run("thermistor unplugged", nothing, func(r *Rig) { r.Run(2 * time.Second); r.Break("thermistor") })
	checkGolden(t, "faults", rec.b.String())
}

// Every protocol query, exactly, on a fresh machine and after some use.
func TestGoldenProtocol(t *testing.T) {
	r := NewRig(t)
	rec := &recorder{r: r}
	ask := func(lines ...string) {
		for _, l := range lines {
			rec.printf("> %s", l)
			for _, reply := range r.Raw(l) {
				rec.printf("%s", reply)
			}
		}
	}
	rec.printf("== fresh")
	ask("s", "p", "r", "t", "l", "c")
	r.Brew(2)
	r.FreshCup()
	ask("P 0 935", "P 3 45", "P 4 60", "P 5 1", "S 1 31 405 540", "W 2 0 2", "W 2 1 400", "N 2 Cortado", "F 5")
	r.RemoveCup()
	r.Press(1)
	r.MustRunUntil(5*time.Minute, "abort", func() bool { return r.Status().Fault == FaultNoCup })
	r.MustRunUntil(time.Minute, "cleanup", func() bool { return !r.Busy() })
	rec.printf("== after a doppio, edits and a no-cup abort")
	ask("s", "p", "r", "t", "l", "c")
	rec.printf("== errors")
	ask("q", "b 6", "P 6 1", "P 0 1500", "S 9 1 1 2", "N 7 x", "W 0 9 1", "c -1", "o")
	checkGolden(t, "protocol", rec.b.String())
}

// A console session, as a person sees it.
func TestGoldenConsole(t *testing.T) {
	r := NewRig(t)
	rec := &recorder{r: r}
	typed := func(cmds ...string) {
		for _, c := range cmds {
			rec.printf("> %s", c)
			rec.b.WriteString(r.Console(c))
		}
	}
	typed("help", "status", "prefs", "recipes", "time")
	r.Brew(2)
	typed("stats", "log", "set temp 93.5", "set dose 12", "zone +01:00 eu", "time", "sched 1 weekdays 06:45 09:00",
		"sched", "recipe 3 name Cortado", "recipe 3 pucks 2", "recipe 3 shot 40", "recipes", "brew mocha", "bogus", "status")
	checkGolden(t, "console", rec.b.String())
}

// A tour of the touchscreen: after each tap, the screen and its buttons.
func TestGoldenTouchscreen(t *testing.T) {
	r := NewRig(t)
	rec := &recorder{r: r}
	show := func(action string) {
		rec.printf("%-22s -> %-9s %q", action, r.Screen(), r.Buttons())
	}
	r.Run(time.Second)
	show("power on")
	for _, b := range []string{"Settings", "Temperature +", "Warm up", "Recipes", "Americano", "Hot water –", "Rename"} {
		r.Tap(b)
		show("tap " + b)
	}
	r.TypeText("X")
	show("type X")
	for _, b := range []string{"Cancel", "Done", "Done", "Done", "Stats", "Done", "Standby", "Wake", "Espresso"} {
		r.Tap(b)
		show("tap " + b)
	}
	r.MustRunUntil(10*time.Minute, "home", func() bool { return r.Screen() == "home" })
	show("drink finished")
	checkGolden(t, "touchscreen", rec.b.String())
}

// A whole Monday in Berlin with a breakfast warm-up and three drinks:
// every event against the local wall clock.
func TestGoldenDay(t *testing.T) {
	r := NewRig(t)
	r.Console("zone +01:00 eu")
	r.Console("sched 1 weekdays 06:45 09:00")
	utc0 := time.Date(2026, 11, 29, 23, 0, 0, 0, time.UTC) // Monday 00:00 Berlin
	r.SetClock(utc0)
	set := r.Elapsed()
	rec := &recorder{r: r}
	mark := r.Mark()
	drinkAt := map[string]int{"07:15": 2, "12:30": 1, "16:05": 5}
	for i := 0; i < 24*60; i++ {
		local := r.Clock().Add(time.Hour).Format("15:04")
		if slot, ok := drinkAt[local]; ok {
			r.FreshCup()
			r.Press(slot)
		}
		r.Run(time.Minute)
	}
	berlin := time.FixedZone("CET", 3600)
	for _, e := range r.EventsSince(mark) {
		wall := utc0.Add(e.T - set).In(berlin)
		rec.printf("%s  %-8s %3d %5d", wall.Format("Mon 15:04:05.0"), EventName(e.Code), e.A, e.B)
	}
	rec.printf("stats: %+v", r.Stats())
	checkGolden(t, "day", rec.b.String())
}
