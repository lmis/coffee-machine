package sim

import (
	"testing"

	"github.com/lmis/coffee-machine/controller"
)

// The whole firmware, from ADC counts to relay pins, makes a doppio.
func TestFirmwareOnBenchMakesDoppio(t *testing.T) {
	b := NewBench()
	b.M.Press(ButtonDoppio)
	if !b.RunUntil(1000, func(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeBrewing }) {
		t.Fatalf("button not recognised (fault %v)", b.FW.Ctrl.Fault())
	}
	if !b.RunUntil(10*60*1000, func(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeIdle }) {
		t.Fatalf("not done; step %v", b.FW.Ctrl.CurrentStep().Op)
	}
	isDoppio(t, b.M.Cup)
	noDamage(t, b.M)
	if b.FW.Ctrl.Fault() != controller.FaultNone {
		t.Errorf("fault %v", b.FW.Ctrl.Fault())
	}
	if b.W.ShootThru != 0 {
		t.Errorf("H-bridge shoot-through %d times", b.W.ShootThru)
	}
	if b.W.LEDs&1 == 0 {
		t.Errorf("ready LED off after brewing, LEDs %08b", b.W.LEDs)
	}
	t.Logf("bench doppio in %.1f s", b.M.Time)
}

func TestFirmwareOnBenchDetectsOpenThermistor(t *testing.T) {
	b := NewBench()
	b.M.Faults.SensorOpen = true
	b.RunUntil(100, func(*Bench) bool { return false })
	if b.FW.Ctrl.Mode() != controller.ModeHalted || b.FW.Ctrl.Fault() != controller.FaultSensor {
		t.Fatalf("mode %v fault %v", b.FW.Ctrl.Mode(), b.FW.Ctrl.Fault())
	}
	if b.W.Commands().Heater {
		t.Error("heater pin high")
	}
}

func TestFirmwareOnBenchCancelButton(t *testing.T) {
	b := NewBench()
	b.M.Press(ButtonDoppio)
	b.RunUntil(5*60*1000, func(b *Bench) bool { return b.M.Cup.Volume > 5 })
	b.M.Press(ButtonCancel)
	b.RunUntil(60*1000, func(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeIdle })
	if b.FW.Ctrl.Fault() != controller.FaultCancelled {
		t.Fatalf("fault %v", b.FW.Ctrl.Fault())
	}
	noDamage(t, b.M)
}
