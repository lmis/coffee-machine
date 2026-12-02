package spec

import (
	"testing"
	"time"
)

// Orders are refused up front when supplies are short; nothing moves.
func TestRefusals(t *testing.T) {
	cases := []struct {
		name  string
		setup func(r *Rig)
		slot  int
		fault int
		light func(Lights) bool
	}{
		{"water low", func(r *Rig) { r.SetTank(TankLowBelowML - 50) }, 2, FaultNoWater, func(l Lights) bool { return l.WaterLow }},
		{"beans low", func(r *Rig) { r.SetBeans(BeansLowBelowG - 10) }, 2, FaultNoBeans, func(l Lights) bool { return l.BeansLow }},
		{"bin full", func(r *Rig) { r.SetBin(BinCapacity) }, 1, FaultBinFull, func(l Lights) bool { return l.BinFull }},
		{"water low, hot water", func(r *Rig) { r.SetTank(TankLowBelowML - 50) }, 6, FaultNoWater, func(l Lights) bool { return l.WaterLow }},
	}
	for _, c := range cases {
		t.Run(c.name, func(t *testing.T) {
			r := NewRig(t)
			c.setup(r)
			r.Run(time.Second)
			mark := r.Mark()
			r.Press(c.slot)
			r.Run(2 * time.Second)
			evs := r.EventsSince(mark)
			ref := find(evs, EvRefused)
			if len(ref) != 1 || ref[0].A != c.fault || ref[0].B != c.slot-1 || len(find(evs, EvOrder)) != 0 {
				t.Fatalf("events %v", evs)
			}
			l := r.Lights()
			if !l.Error || l.Busy || l.Ready || !c.light(l) {
				t.Errorf("lights %+v", l)
			}
			if o := r.Outputs(); o.Pump || o.Grinder || o.MotorUp || o.MotorDown {
				t.Errorf("something moved: %+v", o)
			}
			if s := r.Status(); s.Mode != ModeIdle || s.Fault != c.fault {
				t.Errorf("status %+v", s)
			}
			if r.Stats().Faults[c.fault-1] != 1 {
				t.Error("refusal not counted")
			}
		})
	}
}

// Once the shortage is fixed the next order goes through and the error
// light goes out.
func TestRefusalClearsWhenFixed(t *testing.T) {
	r := NewRig(t)
	r.SetBin(BinCapacity)
	r.Press(2)
	r.Run(time.Second)
	r.SetBin(0)
	r.Brew(2)
	if l := r.Lights(); l.Error || l.BinFull {
		t.Errorf("lights %+v", l)
	}
	if r.Status().Fault != FaultNone {
		t.Error("fault not cleared by a good drink")
	}
}

// Supply lights follow the switches whether or not anything is ordered.
func TestSupplyLights(t *testing.T) {
	r := NewRig(t)
	r.WarmUp()
	if l := r.Lights(); l.WaterLow || l.BeansLow || l.BinFull || !l.Ready {
		t.Fatalf("lights with full supplies %+v", l)
	}
	r.SetTank(10)
	r.SetBeans(1)
	r.SetBin(BinCapacity)
	r.Run(100 * time.Millisecond)
	if l := r.Lights(); !l.WaterLow || !l.BeansLow || !l.BinFull || l.Ready {
		t.Errorf("lights with empty supplies %+v", l)
	}
	r.SetTank(1500)
	r.SetBeans(250)
	r.SetBin(0)
	r.Run(100 * time.Millisecond)
	if l := r.Lights(); l.WaterLow || l.BeansLow || l.BinFull || !l.Ready {
		t.Errorf("lights after refilling %+v", l)
	}
}

// cleanedUp checks the state after an aborted drink: brewer emptied and
// parked under the grinder, machine idle with the fault reported.
func cleanedUp(t *testing.T, r *Rig, fault int) {
	t.Helper()
	r.MustRunUntil(time.Minute, "cleanup", func() bool { return !r.Busy() })
	s := r.Status()
	if s.Mode != ModeIdle || s.Fault != fault {
		t.Errorf("status after abort %+v, want fault %d", s, fault)
	}
	if s.BrewerPos < 79 || s.BrewerPos > 81 {
		t.Errorf("brewer parked at %d%%", s.BrewerPos)
	}
	if o := r.Outputs(); o.Pump || o.Valve || o.Grinder || o.MotorUp || o.MotorDown {
		t.Errorf("outputs after cleanup %+v", o)
	}
	noSpill(t, r)
}

// Without a cup the machine waits at the spout, asking for one.
func TestWaitsForCupThenPours(t *testing.T) {
	r := NewRig(t)
	r.RemoveCup()
	r.Press(2)
	r.MustRunUntil(5*time.Minute, "the cup light", func() bool { return r.Lights().NeedCup })
	r.Run(20 * time.Second)
	if r.Outputs().Pump {
		t.Fatal("pumping without a cup")
	}
	r.FreshCup()
	r.MustRunUntil(10*time.Minute, "the drink", func() bool { return !r.Busy() })
	within(t, "volume", r.Cup().ML, 60, 1.5)
	noSpill(t, r)
}

// It gives up after a minute and throws the unused puck away.
func TestGivesUpWithoutCup(t *testing.T) {
	r := NewRig(t)
	r.RemoveCup()
	mark := r.Mark()
	r.Press(2)
	// The cup light is on from the order; the minute's patience starts at
	// the spout.
	r.Run(time.Second)
	if !r.Lights().NeedCup {
		t.Error("no cup light while waiting to brew without a cup")
	}
	r.MustRunUntil(5*time.Minute, "the pour step", func() bool {
		for _, s := range steps(r.EventsSince(mark)) {
			if s[0] == OpExtract {
				return true
			}
		}
		return false
	})
	waitStart := r.Elapsed()
	r.MustRunUntil(2*time.Minute, "the abort", func() bool { return len(find(r.EventsSince(mark), EvAbort)) > 0 })
	within(t, "seconds waited", (r.Elapsed() - waitStart).Seconds(), 60, 1)
	cleanedUp(t, r, FaultNoCup)
	if r.BinPucks() != 1 {
		t.Errorf("bin %d, want the one unused puck", r.BinPucks())
	}
	if !r.Lights().Error {
		t.Error("error light off")
	}
	evs := r.EventsSince(mark)
	if c := codes(evs); c[len(c)-2] != EvAbort || c[len(c)-1] != EvCleaned {
		t.Errorf("events end %v", evs[len(evs)-3:])
	}
}

// Pulling the cup mid-shot pauses the pump; returning it finishes the drink.
func TestCupPulledMidShot(t *testing.T) {
	r := NewRig(t)
	r.Press(2)
	r.MustRunUntil(5*time.Minute, "pouring", func() bool { return r.Cup().ML > 10 })
	r.RemoveCup()
	r.Run(20 * time.Millisecond)
	for i := 0; i < 50; i++ {
		r.Run(100 * time.Millisecond)
		if r.Outputs().Pump {
			t.Fatal("pump running with the cup away")
		}
	}
	r.ReturnCup()
	r.MustRunUntil(10*time.Minute, "the drink", func() bool { return !r.Busy() })
	within(t, "volume", r.Cup().ML, 60, 1.5)
	noSpill(t, r)
}

func TestTankRunsDryMidShot(t *testing.T) {
	r := NewRig(t)
	r.Press(2)
	r.MustRunUntil(5*time.Minute, "pouring", func() bool { return r.Cup().ML > 5 })
	r.SetTank(0)
	cleanedUp(t, r, FaultNoWater)
}

func TestBeansRunOutWhileGrinding(t *testing.T) {
	r := NewRig(t)
	r.WarmUp()
	r.SetBeans(BeansLowBelowG + 3) // about 2 s of grinding left
	r.Press(2)
	cleanedUp(t, r, FaultNoBeans)
	if r.Cup().ML != 0 {
		t.Error("poured a short dose")
	}
}

func TestCancelMidShot(t *testing.T) {
	r := NewRig(t)
	r.Press(2)
	r.MustRunUntil(5*time.Minute, "pouring", func() bool { return r.Cup().ML > 5 })
	r.PressCancel()
	cleanedUp(t, r, FaultCancelled)
	if r.Cup().ML > 7 {
		t.Errorf("kept pouring after cancel: %.1f ml", r.Cup().ML)
	}
	if r.Lights().Error {
		t.Error("a cancel is not an error")
	}
}

func TestPumpDead(t *testing.T) {
	r := NewRig(t)
	r.Break("pump")
	mark := r.Mark()
	r.Press(2)
	r.MustRunUntil(5*time.Minute, "extraction", func() bool {
		for _, s := range steps(r.EventsSince(mark)) {
			if s[0] == OpExtract {
				return true
			}
		}
		return false
	})
	start := r.Elapsed()
	r.MustRunUntil(time.Minute, "the abort", func() bool { return len(find(r.EventsSince(mark), EvAbort)) > 0 })
	within(t, "seconds until no-flow", (r.Elapsed() - start).Seconds(), 4, 1)
	cleanedUp(t, r, FaultNoFlow)
}

func TestHeaterDead(t *testing.T) {
	r := NewRig(t)
	r.Break("heater")
	mark := r.Mark()
	r.Press(2)
	r.MustRunUntil(10*time.Minute, "the abort", func() bool { return len(find(r.EventsSince(mark), EvAbort)) > 0 })
	within(t, "seconds until heat timeout", r.Elapsed().Seconds(), 300, 2)
	cleanedUp(t, r, FaultHeatTimeout)
	if r.Cup().ML != 0 {
		t.Error("brewed with cold water")
	}
}

// haltedSafely checks a halt: everything off, orders ignored.
func haltedSafely(t *testing.T, r *Rig, fault int) {
	t.Helper()
	s := r.Status()
	if s.Mode != ModeHalted || s.Fault != fault {
		t.Fatalf("status %+v, want halted with fault %d", s, fault)
	}
	if o := r.Outputs(); o != (Outputs{}) {
		t.Errorf("outputs while halted %+v", o)
	}
	if l := r.Lights(); !l.Error || l.Ready || l.Busy {
		t.Errorf("lights while halted %+v", l)
	}
	mark := r.Mark()
	r.Press(2)
	r.Run(2 * time.Second)
	if len(find(r.EventsSince(mark), EvOrder)) != 0 || r.Mode() != ModeHalted {
		t.Error("accepted an order while halted")
	}
}

func TestBrewerStuckHalts(t *testing.T) {
	r := NewRig(t)
	r.WarmUp()
	r.Break("brewer")
	mark := r.Mark()
	r.Press(2)
	r.MustRunUntil(time.Minute, "the halt", func() bool { return len(find(r.EventsSince(mark), EvHalt)) > 0 })
	evs := r.EventsSince(mark)
	if a := find(evs, EvAbort); len(a) != 1 || a[0].A != FaultBrewerStuck {
		t.Errorf("abort %v", a)
	}
	// The abort's cleanup cannot move the brewer either, so it halts.
	if h := find(evs, EvHalt); h[0].A != FaultBrewerStuck {
		t.Errorf("halt %v", h)
	}
	haltedSafely(t, r, FaultBrewerStuck)
	noSpill(t, r)
}

// A welded heater relay: the firmware cuts its output at 120 °C and halts.
func TestWeldedHeaterRelayHalts(t *testing.T) {
	r := NewRig(t)
	r.Break("heater relay")
	mark := r.Mark()
	r.MustRunUntil(10*time.Minute, "the halt", func() bool { return len(find(r.EventsSince(mark), EvHalt)) > 0 })
	if h := find(r.EventsSince(mark), EvHalt); h[0].A != FaultOverheat {
		t.Errorf("halt %v", h)
	}
	within(t, "boiler at halt", r.Boiler(), 121, 2.5)
	haltedSafely(t, r, FaultOverheat)
}

// An unplugged thermistor halts within one tick; the heater never comes on.
func TestThermistorUnpluggedHalts(t *testing.T) {
	r := NewRig(t)
	r.Break("thermistor")
	r.Run(50 * time.Millisecond)
	haltedSafely(t, r, FaultSensor)
	r.Run(time.Minute)
	if r.Boiler() > 20.5 {
		t.Errorf("heated with no sensor: %.1f °C", r.Boiler())
	}
}

// A halt lasts until power is cycled; with the fault repaired the machine
// works again.
func TestHaltNeedsPowerCycle(t *testing.T) {
	r := NewRig(t)
	r.Break("thermistor")
	r.Run(time.Second)
	r.Fix("thermistor")
	r.Run(10 * time.Second)
	if r.Mode() != ModeHalted {
		t.Fatal("recovered from a halt by itself")
	}
	r.PowerCycle()
	r.Brew(2)
	within(t, "volume", r.Cup().ML, 60, 1.5)
}
