package spec

import (
	"math/rand"
	"testing"
	"time"
)

// Random abuse: buttons mashed, cups yanked, supplies emptied and refilled,
// time skipped. On every millisecond the output pins must keep the safety
// rules; afterwards nothing beyond a drip is spilled and the machine still
// works.
func TestSafetyUnderRandomAbuse(t *testing.T) {
	for seed := int64(1); seed <= 12; seed++ {
		rng := rand.New(rand.NewSource(seed))
		r := NewRig(t)
		var unsafeMs, unchuteMs int
		check := func() {
			o := r.Outputs()
			// Water only flows into a cup through a sealed chamber; the
			// controller acts every 10 ms, so allow one tick of reaction.
			if o.Pump && (!r.Cup().Present || r.Brewer() < 88.5) {
				unsafeMs++
			} else {
				unsafeMs = 0
			}
			// The grinder only runs with the chamber under the chute.
			if o.Grinder && (r.Brewer() < 78 || r.Brewer() > 82) {
				unchuteMs++
			} else {
				unchuteMs = 0
			}
			if unsafeMs > 10 || unchuteMs > 10 {
				t.Fatalf("seed %d: pump %d ms unsafe, grinder %d ms off the chute", seed, unsafeMs, unchuteMs)
			}
			if o.MotorUp && o.MotorDown {
				t.Fatalf("seed %d: H-bridge driven both ways", seed)
			}
		}
		for i := 0; i < 250; i++ {
			switch rng.Intn(13) {
			case 0, 1:
				r.Press(1 + rng.Intn(6))
			case 2:
				r.PressCancel()
			case 3:
				if r.Cup().Present {
					r.RemoveCup()
				} else {
					r.FreshCup()
				}
			case 4:
				r.SetTank(1500)
			case 5:
				r.SetBeans(250)
			case 6:
				r.SetBin(0)
			case 7:
				r.SetTank(float64(rng.Intn(300)))
			}
			for end := r.Elapsed() + time.Duration(rng.Intn(5000))*time.Millisecond; r.Elapsed() < end; {
				r.Run(time.Millisecond)
				check()
			}
		}
		noSpill(t, r)
		if r.MaxBoiler() > 100 {
			t.Errorf("seed %d: boiler reached %.1f °C", seed, r.MaxBoiler())
		}
		if r.ShootThrough() != 0 {
			t.Errorf("seed %d: H-bridge shoot-through", seed)
		}
		if r.Mode() == ModeHalted {
			t.Errorf("seed %d: halted", seed)
		}
	}
}

// The heater is never driven in standby or when halted.
func TestHeaterOffWhenItShouldBe(t *testing.T) {
	r := NewRig(t)
	r.WarmUp()
	r.PressCancel() // standby
	for i := 0; i < 600; i++ {
		r.Run(100 * time.Millisecond)
		if r.Outputs().Heater {
			t.Fatal("heater on in standby")
		}
	}
}

// ---- heat ----

func TestWarmUp(t *testing.T) {
	r := NewRig(t)
	r.Run(100 * time.Millisecond)
	if o := r.Outputs(); !o.Heater {
		t.Error("heater off on a cold start")
	}
	if l := r.Lights(); l.Ready {
		t.Error("ready while cold")
	}
	r.WarmUp()
	within(t, "seconds to ready", r.Elapsed().Seconds(), 93, 5)
}

// Idle, the thermostat holds the boiler around the 92 °C setpoint.
func TestThermostatHoldsTemperature(t *testing.T) {
	r := NewRig(t)
	r.WarmUp()
	r.Run(time.Minute)
	lo, hi := 999.0, 0.0
	for i := 0; i < 6000; i++ {
		r.Run(100 * time.Millisecond)
		lo, hi = min(lo, r.Boiler()), max(hi, r.Boiler())
		if !r.Lights().Ready {
			t.Fatalf("ready light dropped at %.1f °C", r.Boiler())
		}
	}
	if lo < 91 || hi > 93.5 {
		t.Errorf("idle boiler %.1f..%.1f °C, want within 91..93.5", lo, hi)
	}
}
