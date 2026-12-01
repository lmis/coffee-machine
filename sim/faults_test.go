package sim

import (
	"math"
	"math/rand"
	"testing"

	"github.com/lmis/coffee-machine/controller"
)

// refuses checks that the button is ignored with the given fault and that
// nothing moves.
func refuses(t *testing.T, h *Harness, want controller.Fault) {
	t.Helper()
	h.M.Press(ButtonDoppio)
	h.Run(2000)
	if h.C.Mode() != controller.ModeIdle {
		t.Fatalf("mode %v, want idle", h.C.Mode())
	}
	if got := h.C.Fault(); got != want {
		t.Fatalf("fault %v, want %v", got, want)
	}
	if !h.Out.LedError {
		t.Error("error LED off")
	}
	if h.M.Cup.Volume != 0 || h.M.Chamber != 0 {
		t.Error("machine did something anyway")
	}
}

// abortsWith runs until idle and checks the fault and a clean brewer.
func abortsWith(t *testing.T, h *Harness, want controller.Fault) {
	t.Helper()
	if !h.RunUntil(10*60*1000, Idle) {
		t.Fatalf("never returned to idle (mode %v)", h.C.Mode())
	}
	if got := h.C.Fault(); got != want {
		t.Fatalf("fault %v, want %v", got, want)
	}
	if h.M.Chamber != 0 {
		t.Errorf("chamber not emptied after abort: %.1f g", h.M.Chamber)
	}
	if math.Abs(h.M.BrewerPos-float64(controller.PosReceive)) > 1.5 {
		t.Errorf("brewer at %.1f after abort", h.M.BrewerPos)
	}
	noDamage(t, h.M)
}

func TestRefusesWithoutWater(t *testing.T) {
	h := NewHarness()
	h.M.Tank = 100
	refuses(t, h, controller.FaultNoWater)
	if !h.Out.LedWaterLow {
		t.Error("water LED off")
	}
}

func TestRefusesWithoutBeans(t *testing.T) {
	h := NewHarness()
	h.M.Hopper = 5
	refuses(t, h, controller.FaultNoBeans)
}

func TestRefusesWithFullBin(t *testing.T) {
	h := NewHarness()
	h.M.BinPucks = BinCapacity
	refuses(t, h, controller.FaultBinFull)
	// Empty the bin and try again: now it works.
	h.M.BinPucks = 0
	brew(t, h, ButtonDoppio)
	isDoppio(t, h.M.Cup)
	if h.C.Fault() != controller.FaultNone {
		t.Errorf("fault not cleared: %v", h.C.Fault())
	}
}

func TestWaitsForCup(t *testing.T) {
	h := NewHarness()
	h.M.CupPresent = false
	order(t, h, ButtonDoppio)
	// Heat, grind, tamp, then wait at the spout.
	if !h.RunUntil(5*60*1000, func(h *Harness) bool { return h.Out.LedNeedCup && h.C.CurrentStep().Op == controller.OpExtract }) {
		t.Fatal("never asked for a cup")
	}
	h.Run(10000)
	if h.M.SpilledWater != 0 {
		t.Fatal("poured without a cup")
	}
	h.M.PlaceCup()
	if !h.RunUntil(5*60*1000, Idle) {
		t.Fatal("did not finish")
	}
	isDoppio(t, h.M.Cup)
	noDamage(t, h.M)
}

func TestGivesUpWithoutCup(t *testing.T) {
	h := NewHarness()
	h.M.CupPresent = false
	order(t, h, ButtonDoppio)
	abortsWith(t, h, controller.FaultNoCup)
	if h.M.BinPucks != 1 {
		t.Errorf("unused puck should be in the bin, bin has %d", h.M.BinPucks)
	}
}

func TestCupPulledMidShot(t *testing.T) {
	h := NewHarness()
	order(t, h, ButtonDoppio)
	if !h.RunUntil(5*60*1000, func(h *Harness) bool { return h.M.Cup.Volume > 10 }) {
		t.Fatal("never started pouring")
	}
	cup := h.M.Cup
	h.M.CupPresent = false
	h.Run(5000)
	h.M.CupPresent = true
	h.M.Cup = cup // same cup back
	if !h.RunUntil(5*60*1000, Idle) {
		t.Fatal("did not finish")
	}
	isDoppio(t, h.M.Cup)
	noDamage(t, h.M)
}

func TestTankRunsDryMidShot(t *testing.T) {
	h := NewHarness()
	h.M.Tank = 200 // above the switch, but not enough for everything
	h.Run(3 * 60 * 1000)
	h.M.Tank = 160
	order(t, h, ButtonDoppio)
	if !h.RunUntil(60*1000, func(h *Harness) bool { return h.M.Cup.Volume > 5 }) {
		t.Fatal("never started pouring")
	}
	h.M.Tank = 0 // someone pulled the tank
	abortsWith(t, h, controller.FaultNoWater)
	if h.Out.Pump {
		t.Error("pump still running")
	}
}

func TestBeansRunOutWhileGrinding(t *testing.T) {
	h := NewHarness()
	h.Run(3 * 60 * 1000)
	h.M.Hopper = BeansLowAt + 3 // runs out after ~2 s of grinding
	order(t, h, ButtonDoppio)
	abortsWith(t, h, controller.FaultNoBeans)
	if h.M.Cup.Volume != 0 {
		t.Error("poured with a short dose")
	}
}

func TestCancel(t *testing.T) {
	h := NewHarness()
	order(t, h, ButtonDoppio)
	if !h.RunUntil(5*60*1000, func(h *Harness) bool { return h.M.Cup.Volume > 5 }) {
		t.Fatal("never started pouring")
	}
	h.M.Press(ButtonCancel)
	abortsWith(t, h, controller.FaultCancelled)
	if h.M.Cup.Volume > 7 {
		t.Errorf("kept pouring after cancel: %.1f ml", h.M.Cup.Volume)
	}
}

func TestIgnoresSecondOrderWhileBrewing(t *testing.T) {
	h := NewHarness()
	order(t, h, ButtonDoppio)
	h.Run(1000)
	h.M.Press(ButtonEspresso)
	h.Run(1000)
	if r := h.C.Recipe(); r == nil || r.Name() != "Doppio" {
		t.Fatalf("recipe changed to %v", r)
	}
	h.RunUntil(10*60*1000, Idle)
	isDoppio(t, h.M.Cup)
}

func TestBrewerStuck(t *testing.T) {
	h := NewHarness()
	h.Run(3 * 60 * 1000)
	h.M.Faults.BrewerStuck = true
	h.M.Press(ButtonDoppio)
	h.RunUntil(60*1000, func(h *Harness) bool { return h.C.Fault() == controller.FaultBrewerStuck })
	if h.C.Fault() != controller.FaultBrewerStuck {
		t.Fatalf("fault %v", h.C.Fault())
	}
	h.Run(60 * 1000)
	if h.C.Mode() != controller.ModeHalted {
		t.Fatalf("mode %v, want halted (cannot clean up a stuck brewer)", h.C.Mode())
	}
	if h.Out.BrewerMotor != 0 || h.Out.Heater || h.Out.Pump {
		t.Error("actuators still driven while halted")
	}
	if h.M.SpilledWater > 0 {
		t.Error("spilled water")
	}
}

func TestPumpDead(t *testing.T) {
	h := NewHarness()
	h.M.Faults.PumpDead = true
	order(t, h, ButtonDoppio)
	abortsWith(t, h, controller.FaultNoFlow)
}

func TestHeaterDead(t *testing.T) {
	h := NewHarness()
	h.M.Faults.HeaterDead = true
	order(t, h, ButtonDoppio)
	abortsWith(t, h, controller.FaultHeatTimeout)
	if h.M.Cup.Volume != 0 {
		t.Error("brewed with cold water")
	}
}

func TestHeaterRelayWelded(t *testing.T) {
	h := NewHarness()
	h.M.Faults.HeaterWelded = true
	h.RunUntil(10*60*1000, func(h *Harness) bool { return h.C.Mode() == controller.ModeHalted })
	if h.C.Fault() != controller.FaultOverheat {
		t.Fatalf("fault %v, want overheat", h.C.Fault())
	}
	if h.Out.Heater {
		t.Error("controller still commanding heater")
	}
	h.M.Press(ButtonDoppio)
	h.Run(1000)
	if h.C.Mode() != controller.ModeHalted {
		t.Error("accepted an order while halted")
	}
}

func TestSensorDisconnected(t *testing.T) {
	h := NewHarness()
	h.M.Faults.SensorOpen = true
	h.Run(100)
	if h.C.Mode() != controller.ModeHalted || h.C.Fault() != controller.FaultSensor {
		t.Fatalf("mode %v fault %v", h.C.Mode(), h.C.Fault())
	}
	h.Run(60 * 1000)
	if h.M.BoilerTemp > AmbientTemp+0.1 {
		t.Error("heated with a broken sensor")
	}
}

// Random chaos: cups yanked, buttons mashed, supplies refilled at random.
// Whatever happens, nothing may be spilled and the boiler must stay sane.
func TestChaosNeverSpills(t *testing.T) {
	for seed := int64(1); seed <= 20; seed++ {
		rng := rand.New(rand.NewSource(seed))
		h := NewHarness()
		h.Observer = func(h *Harness) {
			if h.Out.Pump && (!h.M.CupPresent || h.M.BrewerPos < float64(controller.PosClose)-1.5) {
				t.Fatalf("seed %d: pump on without sealed chamber and cup", seed)
			}
		}
		for i := 0; i < 400; i++ {
			switch rng.Intn(12) {
			case 0:
				h.M.Press(ButtonDoppio)
			case 1:
				h.M.Press(ButtonEspresso)
			case 2:
				h.M.Press(ButtonCancel)
			case 3:
				h.M.CupPresent = !h.M.CupPresent
			case 4:
				h.M.Tank = 1500
			case 5:
				h.M.Hopper = 250
			case 6:
				h.M.BinPucks = 0
			}
			h.Run(uint32(rng.Intn(5000)))
		}
		noDamage(t, h.M)
		t.Logf("seed %d: %d drinks, last fault %v", seed, h.C.DrinksMade(), h.C.Fault())
		if h.C.Mode() == controller.ModeHalted {
			t.Errorf("seed %d: halted with %v", seed, h.C.Fault())
		}
	}
}

// The final interlock: even mid-shot, if the brewer reports it is not
// sealed or the cup vanishes, the pump and valve must drop that same tick.
func TestInterlockCutsPumpImmediately(t *testing.T) {
	h := NewHarness()
	order(t, h, ButtonDoppio)
	if !h.RunUntil(5*60*1000, func(h *Harness) bool { return h.Out.Pump }) {
		t.Fatal("never pumped")
	}
	var in controller.Readings
	var out controller.Commands
	h.M.Sense(&in)
	in.BrewerPos = controller.PosReceive // position sensor glitch
	h.C.Tick(h.Now, &in, &out)
	if out.Pump || out.BrewValve {
		t.Error("pump/valve on with unsealed chamber")
	}
	h.M.Sense(&in)
	in.CupPresent = false
	h.C.Tick(h.Now+10, &in, &out)
	if out.Pump || out.BrewValve {
		t.Error("pump/valve on without a cup")
	}
}

// Grinding must stop if the chamber is not under the chute.
func TestInterlockCutsGrinder(t *testing.T) {
	h := NewHarness()
	order(t, h, ButtonDoppio)
	if !h.RunUntil(5*60*1000, func(h *Harness) bool { return h.Out.Grinder }) {
		t.Fatal("never ground")
	}
	var in controller.Readings
	var out controller.Commands
	h.M.Sense(&in)
	in.BrewerPos = controller.PosClose
	h.C.Tick(h.Now, &in, &out)
	if out.Grinder {
		t.Error("grinder on with chamber away from the chute")
	}
}
