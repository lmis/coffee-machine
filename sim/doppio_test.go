package sim

import (
	"math"
	"testing"

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/controller"
)

// order presses a button and waits for the controller to start brewing.
func order(t *testing.T, h *Bench, button controller.Button) {
	t.Helper()
	h.M.Press(button)
	if !h.RunUntil(500, Busy) {
		t.Fatalf("machine did not start brewing (fault: %v)", h.FW.Ctrl.Fault())
	}
}

// brew orders a drink and waits for the machine to finish.
func brew(t *testing.T, h *Bench, button controller.Button) {
	t.Helper()
	order(t, h, button)
	if !h.RunUntil(10*60*1000, Idle) {
		t.Fatalf("drink not finished after 10 minutes; step %v", h.FW.Ctrl.CurrentStep().Op)
	}
}

// MaxDrip is the most water one control tick of pumping can spill (6 ml/s
// through an empty chamber for 10 ms is 0.06 ml).
const MaxDrip = 0.1

// noDamage checks that nothing ended up anywhere but in the cup.
func noDamage(t *testing.T, m *Machine) {
	t.Helper()
	// The firmware updates its outputs every control tick (10 ms), so a cup
	// pulled mid-tick can catch at most one tick of flow: a drip.
	if m.SpilledWater > MaxDrip {
		t.Errorf("spilled %.1f ml of water", m.SpilledWater)
	}
	if m.SpilledGrounds > 0 {
		t.Errorf("spilled %.1f g of grounds", m.SpilledGrounds)
	}
	if m.MaxBoilerTemp > 110 {
		t.Errorf("boiler reached %.1f °C", m.MaxBoilerTemp)
	}
}

// isDoppio checks the cup against what a doppio should be:
// two pucks, ~18 g of coffee, ~60 ml, brewed at 88-96 °C.
func isDoppio(t *testing.T, cup Cup) {
	t.Helper()
	t.Logf("cup: %.1f ml, %.1f g coffee, %d pucks, water %.1f..%.1f °C (avg %.1f)",
		cup.Volume, cup.Coffee, cup.Pucks, cup.MinTemp, cup.MaxTemp, cup.AvgTemp())
	if math.Abs(cup.Volume-60) > 2 {
		t.Errorf("volume %.1f ml, want 60 ml", cup.Volume)
	}
	if math.Abs(cup.Coffee-18) > 0.5 {
		t.Errorf("coffee %.1f g, want 18 g", cup.Coffee)
	}
	if cup.Pucks != 2 {
		t.Errorf("%d pucks, want 2", cup.Pucks)
	}
	if cup.MinTemp < 88 || cup.MaxTemp > 96 {
		t.Errorf("brew water %.1f..%.1f °C, want within 88..96", cup.MinTemp, cup.MaxTemp)
	}
}

func TestDoppioFromColdStart(t *testing.T) {
	h := NewBench()
	brew(t, h, ButtonDoppio)

	isDoppio(t, h.M.Cup)
	noDamage(t, h.M)
	if f := h.FW.Ctrl.Fault(); f != controller.FaultNone {
		t.Errorf("fault %v", f)
	}
	if h.FW.Ctrl.DrinksMade() != 1 {
		t.Errorf("drinks made = %d", h.FW.Ctrl.DrinksMade())
	}
	if h.W.ShootThru != 0 {
		t.Errorf("H-bridge shoot-through %d times", h.W.ShootThru)
	}
	if h.W.LEDs&board.LedReady == 0 {
		t.Errorf("ready light off after brewing: LEDs %08b", h.W.LEDs)
	}
	if h.M.BinPucks != 2 {
		t.Errorf("bin has %d pucks, want 2", h.M.BinPucks)
	}
	if h.M.Chamber != 0 {
		t.Errorf("chamber still holds %.1f g", h.M.Chamber)
	}
	if h.M.BrewerPos != float64(controller.PosReceive) && math.Abs(h.M.BrewerPos-float64(controller.PosReceive)) > 1.5 {
		t.Errorf("brewer parked at %.1f, want %d", h.M.BrewerPos, controller.PosReceive)
	}
	t.Logf("doppio took %.1f s from a cold start", h.M.Time)
}

func TestEspresso(t *testing.T) {
	h := NewBench()
	brew(t, h, ButtonEspresso)
	c := h.M.Cup
	if math.Abs(c.Volume-30) > 1.5 || math.Abs(c.Coffee-9) > 0.3 || c.Pucks != 1 {
		t.Errorf("espresso cup: %.1f ml, %.1f g, %d pucks", c.Volume, c.Coffee, c.Pucks)
	}
	noDamage(t, h.M)
}

func TestDoppioWhenAlreadyHotIsQuick(t *testing.T) {
	h := NewBench()
	h.Run(3 * 60 * 1000) // warm up
	if !h.FW.Out.LedReady {
		t.Fatalf("not ready after warm-up, boiler %.1f °C", h.M.BoilerTemp)
	}
	start := h.M.Time
	brew(t, h, ButtonDoppio)
	isDoppio(t, h.M.Cup)
	noDamage(t, h.M)
	if d := h.M.Time - start; d > 120 {
		t.Errorf("hot doppio took %.0f s", d)
	}
}

func TestManyDoppiosInARow(t *testing.T) {
	h := NewBench()
	for i := 0; i < 4; i++ {
		h.M.PlaceCup()
		brew(t, h, ButtonDoppio)
		isDoppio(t, h.M.Cup)
	}
	noDamage(t, h.M)
	if h.FW.Ctrl.DrinksMade() != 4 || h.M.BinPucks != 8 {
		t.Errorf("made %d drinks, %d pucks in bin", h.FW.Ctrl.DrinksMade(), h.M.BinPucks)
	}
}
