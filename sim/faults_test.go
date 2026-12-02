package sim

import (
	"math"
	"math/rand"
	"testing"

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/controller"
)

// refuses checks that the button is ignored with the given fault and that
// nothing moves.
func refuses(t *testing.T, h *Bench, want controller.Fault) {
	t.Helper()
	h.M.Press(ButtonDoppio)
	h.Run(2000)
	if h.FW.Ctrl.Mode() != controller.ModeIdle {
		t.Fatalf("mode %v, want idle", h.FW.Ctrl.Mode())
	}
	if got := h.FW.Ctrl.Fault(); got != want {
		t.Fatalf("fault %v, want %v", got, want)
	}
	if !h.FW.Out.LedError {
		t.Error("error LED off")
	}
	if h.M.Cup.Volume != 0 || h.M.Chamber != 0 {
		t.Error("machine did something anyway")
	}
}

// abortsWith runs until idle and checks the fault and a clean brewer.
func abortsWith(t *testing.T, h *Bench, want controller.Fault) {
	t.Helper()
	if !h.RunUntil(10*60*1000, Idle) {
		t.Fatalf("never returned to idle (mode %v)", h.FW.Ctrl.Mode())
	}
	if got := h.FW.Ctrl.Fault(); got != want {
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
	h := NewBench()
	h.M.Tank = 100
	refuses(t, h, controller.FaultNoWater)
	if !h.FW.Out.LedWaterLow {
		t.Error("water LED off")
	}
}

func TestRefusesWithoutBeans(t *testing.T) {
	h := NewBench()
	h.M.Hopper = 5
	refuses(t, h, controller.FaultNoBeans)
}

func TestRefusesWithFullBin(t *testing.T) {
	h := NewBench()
	h.M.BinPucks = BinCapacity
	refuses(t, h, controller.FaultBinFull)
	// Empty the bin and try again: now it works.
	h.M.BinPucks = 0
	brew(t, h, ButtonDoppio)
	isDoppio(t, h.M.Cup)
	if h.FW.Ctrl.Fault() != controller.FaultNone {
		t.Errorf("fault not cleared: %v", h.FW.Ctrl.Fault())
	}
}

func TestWaitsForCup(t *testing.T) {
	h := NewBench()
	h.M.CupPresent = false
	order(t, h, ButtonDoppio)
	// Heat, grind, tamp, then wait at the spout.
	if !h.RunUntil(5*60*1000, func(h *Bench) bool { return h.FW.Out.LedNeedCup && h.FW.Ctrl.CurrentStep().Op == controller.OpExtract }) {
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
	h := NewBench()
	h.M.CupPresent = false
	order(t, h, ButtonDoppio)
	abortsWith(t, h, controller.FaultNoCup)
	if h.M.BinPucks != 1 {
		t.Errorf("unused puck should be in the bin, bin has %d", h.M.BinPucks)
	}
}

func TestCupPulledMidShot(t *testing.T) {
	h := NewBench()
	order(t, h, ButtonDoppio)
	if !h.RunUntil(5*60*1000, func(h *Bench) bool { return h.M.Cup.Volume > 10 }) {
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
	h := NewBench()
	h.M.Tank = 200 // above the switch, but not enough for everything
	h.Run(3 * 60 * 1000)
	h.M.Tank = 160
	order(t, h, ButtonDoppio)
	if !h.RunUntil(60*1000, func(h *Bench) bool { return h.M.Cup.Volume > 5 }) {
		t.Fatal("never started pouring")
	}
	h.M.Tank = 0 // someone pulled the tank
	abortsWith(t, h, controller.FaultNoWater)
	if h.FW.Out.Pump {
		t.Error("pump still running")
	}
}

func TestBeansRunOutWhileGrinding(t *testing.T) {
	h := NewBench()
	h.Run(3 * 60 * 1000)
	h.M.Hopper = BeansLowAt + 3 // runs out after ~2 s of grinding
	order(t, h, ButtonDoppio)
	abortsWith(t, h, controller.FaultNoBeans)
	if h.M.Cup.Volume != 0 {
		t.Error("poured with a short dose")
	}
}

func TestCancel(t *testing.T) {
	h := NewBench()
	order(t, h, ButtonDoppio)
	if !h.RunUntil(5*60*1000, func(h *Bench) bool { return h.M.Cup.Volume > 5 }) {
		t.Fatal("never started pouring")
	}
	h.M.Press(ButtonCancel)
	abortsWith(t, h, controller.FaultCancelled)
	if h.M.Cup.Volume > 7 {
		t.Errorf("kept pouring after cancel: %.1f ml", h.M.Cup.Volume)
	}
}

func TestIgnoresSecondOrderWhileBrewing(t *testing.T) {
	h := NewBench()
	order(t, h, ButtonDoppio)
	h.Run(1000)
	h.M.Press(ButtonEspresso)
	h.Run(1000)
	if r := h.FW.Ctrl.Recipe(); r == nil || r.Name() != "Doppio" {
		t.Fatalf("recipe changed to %v", r)
	}
	h.RunUntil(10*60*1000, Idle)
	isDoppio(t, h.M.Cup)
}

func TestBrewerStuck(t *testing.T) {
	h := NewBench()
	h.Run(3 * 60 * 1000)
	h.M.Faults.BrewerStuck = true
	h.M.Press(ButtonDoppio)
	h.RunUntil(60*1000, func(h *Bench) bool { return h.FW.Ctrl.Fault() == controller.FaultBrewerStuck })
	if h.FW.Ctrl.Fault() != controller.FaultBrewerStuck {
		t.Fatalf("fault %v", h.FW.Ctrl.Fault())
	}
	h.Run(60 * 1000)
	if h.FW.Ctrl.Mode() != controller.ModeHalted {
		t.Fatalf("mode %v, want halted (cannot clean up a stuck brewer)", h.FW.Ctrl.Mode())
	}
	if h.FW.Out.BrewerMotor != 0 || h.FW.Out.Heater || h.FW.Out.Pump {
		t.Error("actuators still driven while halted")
	}
	if h.M.SpilledWater > MaxDrip {
		t.Error("spilled water")
	}
}

func TestPumpDead(t *testing.T) {
	h := NewBench()
	h.M.Faults.PumpDead = true
	order(t, h, ButtonDoppio)
	abortsWith(t, h, controller.FaultNoFlow)
}

func TestHeaterDead(t *testing.T) {
	h := NewBench()
	h.M.Faults.HeaterDead = true
	order(t, h, ButtonDoppio)
	abortsWith(t, h, controller.FaultHeatTimeout)
	if h.M.Cup.Volume != 0 {
		t.Error("brewed with cold water")
	}
}

func TestHeaterRelayWelded(t *testing.T) {
	h := NewBench()
	h.M.Faults.HeaterWelded = true
	h.RunUntil(10*60*1000, func(h *Bench) bool { return h.FW.Ctrl.Mode() == controller.ModeHalted })
	if h.FW.Ctrl.Fault() != controller.FaultOverheat {
		t.Fatalf("fault %v, want overheat", h.FW.Ctrl.Fault())
	}
	if h.FW.Out.Heater {
		t.Error("controller still commanding heater")
	}
	h.M.Press(ButtonDoppio)
	h.Run(1000)
	if h.FW.Ctrl.Mode() != controller.ModeHalted {
		t.Error("accepted an order while halted")
	}
}

func TestSensorDisconnected(t *testing.T) {
	h := NewBench()
	h.M.Faults.SensorOpen = true
	h.Run(100)
	if h.FW.Ctrl.Mode() != controller.ModeHalted || h.FW.Ctrl.Fault() != controller.FaultSensor {
		t.Fatalf("mode %v fault %v", h.FW.Ctrl.Mode(), h.FW.Ctrl.Fault())
	}
	h.Run(60 * 1000)
	if h.M.BoilerTemp > AmbientTemp+0.1 {
		t.Error("heated with a broken sensor")
	}
}

// Random chaos: cups yanked, buttons mashed, supplies refilled at random.
// Whatever happens, nothing beyond a drip may be spilled and the boiler
// must stay sane.
func TestChaosNeverSpills(t *testing.T) {
	for seed := int64(1); seed <= 20; seed++ {
		rng := rand.New(rand.NewSource(seed))
		h := NewBench()
		unsafeMs := 0
		h.Observer = func(h *Bench) {
			// The pump must stop within one control tick of the cup going or
			// the chamber opening.
			if h.W.Commands().Pump && (!h.M.CupPresent || h.M.BrewerPos < float64(controller.PosClose)-1.5) {
				unsafeMs++
				if unsafeMs > board.TickMs {
					t.Fatalf("seed %d: pump ran %d ms without a sealed chamber and cup", seed, unsafeMs)
				}
			} else {
				unsafeMs = 0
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
		t.Logf("seed %d: %d drinks, last fault %v", seed, h.FW.Ctrl.DrinksMade(), h.FW.Ctrl.Fault())
		if h.FW.Ctrl.Mode() == controller.ModeHalted {
			t.Errorf("seed %d: halted with %v", seed, h.FW.Ctrl.Fault())
		}
	}
}

// The final interlock: even mid-shot, if the brewer reports it is not
// sealed or the cup vanishes, the pump and valve must drop that same tick.
func TestInterlockCutsPumpImmediately(t *testing.T) {
	h := NewBench()
	order(t, h, ButtonDoppio)
	if !h.RunUntil(5*60*1000, func(h *Bench) bool { return h.FW.Out.Pump }) {
		t.Fatal("never pumped")
	}
	var in controller.Readings
	var out controller.Commands
	in = h.FW.In
	in.BrewerPos = controller.PosReceive // position sensor glitch
	h.FW.Ctrl.Tick(h.Now, &in, &out)
	if out.Pump || out.BrewValve {
		t.Error("pump/valve on with unsealed chamber")
	}
	in = h.FW.In
	in.CupPresent = false
	h.FW.Ctrl.Tick(h.Now+10, &in, &out)
	if out.Pump || out.BrewValve {
		t.Error("pump/valve on without a cup")
	}
}

// Grinding must stop if the chamber is not under the chute.
func TestInterlockCutsGrinder(t *testing.T) {
	h := NewBench()
	order(t, h, ButtonDoppio)
	if !h.RunUntil(5*60*1000, func(h *Bench) bool { return h.FW.Out.Grinder }) {
		t.Fatal("never ground")
	}
	var in controller.Readings
	var out controller.Commands
	in = h.FW.In
	in.BrewerPos = controller.PosClose
	h.FW.Ctrl.Tick(h.Now, &in, &out)
	if out.Grinder {
		t.Error("grinder on with chamber away from the chute")
	}
}
