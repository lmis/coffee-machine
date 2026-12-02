package controller

import "testing"

// world is a minimal stand-in for the machine: the brewer follows its
// motor, water flows while pumping. Enough to walk a recipe to any step.
type world struct {
	c   Controller
	in  Readings
	out Commands
	now uint32
}

func newWorld() *world {
	w := &world{}
	w.c.Init(&DefaultConfig, &DefaultPrefs)
	w.in = Readings{BoilerTemp: 920, CupPresent: true, BrewerPos: PosReceive}
	return w
}

func (w *world) tick() {
	w.c.Tick(w.now, &w.in, &w.out)
	w.in.BrewerPos += int32(w.out.BrewerMotor)
	if w.out.Pump {
		w.in.FlowTotal++
	}
	w.now += 10
}

func (w *world) until(t *testing.T, what string, cond func() bool) {
	t.Helper()
	for i := 0; i < 100000; i++ {
		w.tick()
		if cond() {
			return
		}
	}
	t.Fatalf("never reached: %s", what)
}

// The last line of defence: whatever the recipe logic wants, the pump and
// valve drop in the same tick the chamber reads as open or the cup goes,
// and the grinder stops the tick the chamber leaves the chute. These
// feed the controller readings the simulator cannot produce (a position
// sensor glitch), so they live here rather than in the spec.
func TestInterlockCutsPumpAndValve(t *testing.T) {
	w := newWorld()
	w.c.Press(RecipeButton(Doppio))
	w.until(t, "pumping", func() bool { return w.out.Pump })

	glitch := w.in
	glitch.BrewerPos = PosReceive
	var out Commands
	w.c.Tick(w.now, &glitch, &out)
	if out.Pump || out.BrewValve {
		t.Error("pump or valve on with the chamber reading open")
	}
	noCup := w.in
	noCup.CupPresent = false
	w.c.Tick(w.now+10, &noCup, &out)
	if out.Pump || out.BrewValve {
		t.Error("pump or valve on without a cup")
	}
}

func TestInterlockCutsGrinder(t *testing.T) {
	w := newWorld()
	w.c.Press(RecipeButton(Doppio))
	w.until(t, "grinding", func() bool { return w.out.Grinder })
	glitch := w.in
	glitch.BrewerPos = PosClose
	var out Commands
	w.c.Tick(w.now, &glitch, &out)
	if out.Grinder {
		t.Error("grinder on with the chamber away from the chute")
	}
}
