package sim

import (
	"math"
	"strings"
	"testing"

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/controller"
)

// ---- recipes ----

func TestEveryRecipe(t *testing.T) {
	cases := []struct {
		id            controller.RecipeID
		ml, g         float64
		pucks, binned int
	}{
		{controller.Espresso, 30, 9, 1, 1},
		{controller.Doppio, 60, 18, 2, 2},
		{controller.Ristretto, 18, 9, 1, 1},
		{controller.Lungo, 80, 9, 1, 1},
		{controller.Americano, 180, 18, 2, 2},
		{controller.HotWater, 200, 0, 0, 0},
	}
	for _, c := range cases {
		t.Run(c.id.String(), func(t *testing.T) {
			h := NewHarness()
			brew(t, h, controller.RecipeButton(c.id))
			cup := h.M.Cup
			if math.Abs(cup.Volume-c.ml) > 2 || math.Abs(cup.Coffee-c.g) > 0.5 || cup.Pucks != c.pucks {
				t.Errorf("cup %.1f ml, %.1f g, %d pucks; want %.0f ml, %.0f g, %d", cup.Volume, cup.Coffee, cup.Pucks, c.ml, c.g, c.pucks)
			}
			if h.M.BinPucks != c.binned {
				t.Errorf("bin %d pucks", h.M.BinPucks)
			}
			minT := 88.0
			if controller.DefaultRecipes[c.id].Water > 0 {
				minT = 85 // hot water for an americano may dip a little; coffee may not
			}
			if cup.MinTemp < minT || cup.MaxTemp > 96 {
				t.Errorf("water %.1f..%.1f °C", cup.MinTemp, cup.MaxTemp)
			}
			if h.C.Stats().Drinks[c.id] != 1 {
				t.Errorf("not counted in stats")
			}
			noDamage(t, h.M)
		})
	}
}

func TestHotWaterNeedsNoBeans(t *testing.T) {
	h := NewHarness()
	h.M.Hopper = 0
	h.M.BinPucks = BinCapacity
	brew(t, h, controller.RecipeButton(controller.HotWater))
	if h.M.Cup.Volume < 198 {
		t.Errorf("hot water %.1f ml", h.M.Cup.Volume)
	}
}

// ---- bench helpers ----

func benchBrew(t *testing.T, b *Bench, id controller.RecipeID) {
	t.Helper()
	b.M.Press(controller.RecipeButton(id))
	if !b.RunUntil(1000, func(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeBrewing }) {
		t.Fatalf("%v not started (fault %v)", id, b.FW.Ctrl.Fault())
	}
	if !b.RunUntil(10*60*1000, func(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeIdle }) {
		t.Fatalf("%v not finished", id)
	}
}

func mustContain(t *testing.T, out string, want ...string) {
	t.Helper()
	for _, w := range want {
		if !strings.Contains(out, w) {
			t.Errorf("output missing %q:\n%s", w, out)
		}
	}
}

// ---- preferences ----

func TestPrefsChangeTheDrink(t *testing.T) {
	b := NewBench()
	mustContain(t, b.Type("set temp 94.0"), "ok")
	mustContain(t, b.Type("set dose 10"), "ok")
	mustContain(t, b.Type("set shot 120"), "ok")
	benchBrew(t, b, controller.Doppio)
	c := b.M.Cup
	t.Logf("cup %.1f ml %.1f g at %.1f..%.1f °C", c.Volume, c.Coffee, c.MinTemp, c.MaxTemp)
	if math.Abs(c.Volume-72) > 2 || math.Abs(c.Coffee-20) > 0.5 {
		t.Errorf("cup %.1f ml %.1f g, want 72 ml 20 g", c.Volume, c.Coffee)
	}
	if c.MinTemp < 92 || c.MaxTemp > 96 {
		t.Errorf("brewed at %.1f..%.1f °C, want around 94", c.MinTemp, c.MaxTemp)
	}
}

func TestPrefsAreClampedAndSurviveReboot(t *testing.T) {
	b := NewBench()
	mustContain(t, b.Type("set temp 150"), "clamped")
	mustContain(t, b.Type("set temp hot"), "error")
	b.Type("set dose 9.5")
	b.Type("sched 1 weekdays 06:45 09:00")
	b.PowerCycle()
	out := b.Type("prefs")
	mustContain(t, out, "temp 96.0", "dose 9.5", "sched 1 MTWTF-- 06:45-09:00")
}

func TestCorruptEEPROMFallsBackToDefaults(t *testing.T) {
	b := NewBench()
	b.Type("set temp 94")
	for i := 0; i < 64; i++ {
		b.E.B[i] ^= 0x5a
	}
	b.PowerCycle()
	if got := *b.FW.Ctrl.Prefs(); got != controller.DefaultPrefs {
		t.Errorf("prefs after corruption: %+v", got)
	}
	benchBrew(t, b, controller.Doppio)
	isDoppio(t, b.M.Cup)
}

// ---- watchdog ----

func TestWatchdogRecoversHungFirmware(t *testing.T) {
	b := NewBench()
	b.M.Press(ButtonDoppio)
	// Crash while the boiler is heating: the heater pin is high.
	if !b.RunUntil(60000, func(b *Bench) bool { return b.W.Commands().Heater && b.M.BoilerTemp > 50 }) {
		t.Fatal("heater never on")
	}
	b.Hung = true
	hungAt := b.Now
	if !b.RunUntil(2000, func(b *Bench) bool { return b.Reboots == 1 }) {
		t.Fatal("watchdog never fired")
	}
	if d := b.Now - hungAt; d > board.WatchdogMs+5 {
		t.Errorf("recovered after %d ms", d)
	}
	if cmd := b.W.Commands(); cmd.Heater || cmd.Pump || cmd.Grinder || cmd.BrewerMotor != 0 {
		t.Errorf("outputs not off after watchdog reset: %+v", cmd)
	}
	b.Run(100)
	s := b.FW.Ctrl.Stats()
	if s.WatchdogResets != 1 || s.Boots != 2 {
		t.Errorf("boots %d watchdog resets %d", s.Boots, s.WatchdogResets)
	}
	mustContain(t, b.Type("log"), "boot: watchdog")
	mustContain(t, b.Text(), "boot: watchdog")
	// And the machine still works afterwards.
	b.M.PlaceCup()
	benchBrew(t, b, controller.Doppio)
	isDoppio(t, b.M.Cup)
}

// Without the watchdog, a crash with the heater on boils the machine dry
// of safety: only the hardware thermal fuse would stop it. This documents
// why the watchdog exists.
func TestWithoutWatchdogACrashOverheats(t *testing.T) {
	b := NewBench()
	b.NoWatchdog = true
	b.RunUntil(60000, func(b *Bench) bool { return b.W.Commands().Heater })
	b.Hung = true
	b.Run(5 * 60 * 1000)
	if b.M.BoilerTemp < 150 {
		t.Errorf("expected runaway heating, boiler at %.0f °C", b.M.BoilerTemp)
	}
}

// ---- stats and logging ----

func TestStatsCountAndPersist(t *testing.T) {
	b := NewBench()
	benchBrew(t, b, controller.Doppio)
	b.M.PlaceCup()
	benchBrew(t, b, controller.Doppio)
	b.M.PlaceCup()
	benchBrew(t, b, controller.Espresso)
	b.M.CupPresent = false
	b.M.Press(ButtonDoppio)
	b.RunUntil(5*60*1000, func(b *Bench) bool { return b.FW.Ctrl.Fault() == controller.FaultNoCup })
	b.RunUntil(60*1000, func(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeIdle })

	b.PowerCycle()
	s := b.FW.Ctrl.Stats()
	if s.Drinks[controller.Doppio] != 2 || s.Drinks[controller.Espresso] != 1 {
		t.Errorf("drinks %v", s.Drinks)
	}
	if s.Shots != 5 || s.Pucks != 6 {
		t.Errorf("shots %d pucks %d", s.Shots, s.Pucks)
	}
	if s.GroundDeciG != 540 {
		t.Errorf("ground %d deci-g", s.GroundDeciG)
	}
	if s.WaterDeciMl < 1490 || s.WaterDeciMl > 1520 {
		t.Errorf("water %d deci-ml", s.WaterDeciMl)
	}
	if s.Faults[controller.FaultNoCup] != 1 {
		t.Errorf("faults %v", s.Faults)
	}
	if avg := s.ShotTimeAvg(); avg < 230 || avg > 270 {
		t.Errorf("average shot %d deci-s", avg)
	}
	if s.HeaterSec < 60 || s.PumpSec < 100 {
		t.Errorf("heater %d s pump %d s", s.HeaterSec, s.PumpSec)
	}
	out := b.Type("stats")
	t.Log("\n" + out)
	mustContain(t, out, "drinks 3", "Doppio 2", "Espresso 1", "shots 5", "no cup 1", "boots 2")
	mustContain(t, b.Type("log"), "abort: no cup")
}

func TestEventsStreamToSerial(t *testing.T) {
	b := NewBench()
	benchBrew(t, b, controller.Doppio)
	mustContain(t, b.Text(), "boot: power on", "order Doppio", "grind 9.0", "shot pulled in", "Doppio ready, 60.")
}

func TestEEPROMWearIsSmall(t *testing.T) {
	b := NewBench()
	b.E.Writes = 0 // first boot writes the factory recipes once; measure drinks only
	for i := 0; i < 10; i++ {
		b.M.PlaceCup()
		benchBrew(t, b, controller.Espresso)
	}
	// Each drink rewrites only the stats bytes that changed.
	perDrink := float64(b.E.Writes) / 10
	t.Logf("%.1f EEPROM byte writes per drink", perDrink)
	if perDrink > 40 {
		t.Errorf("%.1f EEPROM writes per drink", perDrink)
	}
}

// ---- power, standby and schedules ----

func TestIdleTimeoutGoesToStandby(t *testing.T) {
	h := NewHarness()
	h.Run(31 * 60 * 1000)
	if !h.C.Standby() || !h.Out.LedStandby {
		t.Fatal("not in standby after 31 idle minutes")
	}
	if h.Out.Heater {
		t.Error("heater on in standby")
	}
	h.Run(20 * 60 * 1000)
	if h.M.BoilerTemp > 80 {
		t.Errorf("boiler still %.1f °C", h.M.BoilerTemp)
	}
	// A drink button wakes it and brews.
	brew(t, h, ButtonDoppio)
	isDoppio(t, h.M.Cup)
}

func TestCancelButtonTogglesStandby(t *testing.T) {
	h := NewHarness()
	h.Run(1000)
	h.M.Press(ButtonCancel)
	h.Run(500)
	if !h.C.Standby() {
		t.Fatal("cancel while idle should switch off")
	}
	h.M.Press(ButtonCancel)
	h.Run(500)
	if h.C.Standby() {
		t.Fatal("cancel in standby should switch on")
	}
}

func TestScheduleWarmsUpForBreakfast(t *testing.T) {
	b := NewBench()
	b.Type("sched 1 weekdays 06:45 09:00")
	b.Type("time 2026-11-29 23:00")
	// Overnight the idle timeout puts it to sleep.
	b.Run(60 * 60 * 1000)
	if !b.FW.Ctrl.Standby() {
		t.Fatal("not asleep at midnight")
	}
	// Monday 06:45 (7 h 45 min after 23:00, we are at 00:00): hot and ready.
	b.Run((6*60 + 45) * 60 * 1000)
	if b.FW.Ctrl.Standby() || b.M.BoilerTemp < 90 || b.W.LEDs&board.LedReady == 0 {
		t.Fatalf("at Mon 06:45: standby %v, boiler %.1f °C, LEDs %08b", b.FW.Ctrl.Standby(), b.M.BoilerTemp, b.W.LEDs)
	}
	// Stays on through the slot even though nobody touches it (to 08:59).
	b.Run((2*60 + 14) * 60 * 1000)
	if b.FW.Ctrl.Standby() {
		t.Fatal("slept during the scheduled slot")
	}
	// Idle timeout after the slot ends at 09:00.
	b.Run(35 * 60 * 1000)
	if !b.FW.Ctrl.Standby() {
		t.Fatal("still on 35 min after the slot")
	}
	mustContain(t, b.Text(), "wake (schedule)", "standby (idle timeout)")

	// Saturday morning: stays cold.
	b.Type("time 2026-12-05 06:00")
	b.Run(2 * 60 * 60 * 1000)
	if !b.FW.Ctrl.Standby() || b.M.BoilerTemp > 40 {
		t.Errorf("Saturday: standby %v boiler %.1f", b.FW.Ctrl.Standby(), b.M.BoilerTemp)
	}
}

func TestNoClockMeansNoScheduleButStillWorks(t *testing.T) {
	b := NewBench()
	b.M.NoRTC = true
	b.PowerCycle()
	mustContain(t, b.Type("time 2026-11-30 07:00"), "error: no clock fitted")
	mustContain(t, b.Type("!c 99999 2"), "error: bad arguments")
	mustContain(t, b.Type("time"), "no clock")
	benchBrew(t, b, controller.Doppio)
	isDoppio(t, b.M.Cup)
}

// ---- console ----

func TestConsole(t *testing.T) {
	b := NewBench()
	b.Type("time 2026-12-02 10:15")
	mustContain(t, b.Type("help"), "status", "sched")
	mustContain(t, b.Type("status"), "mode idle", "boiler", "clock Wed 10:15")
	mustContain(t, b.Type("bogus"), "error: unknown command")
	mustContain(t, b.Type("!q"), "error: unknown command")
	mustContain(t, b.Type("!P 0 abc"), "error: bad arguments")
	mustContain(t, b.Type("!S 1 31 600 500"), "error: bad arguments")
	mustContain(t, b.Type("sched 9 daily 07:00 08:00"), "error")
	mustContain(t, b.Type("sched 2 daily 09:00 08:00"), "error")
	mustContain(t, b.Type("brew mocha"), "error: unknown drink")
	mustContain(t, b.Type("brew hot water"), "ok")
	b.RunUntil(5*60*1000, func(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeBrewing })
	b.RunUntil(10*60*1000, func(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeIdle })
	if b.M.Cup.Volume < 198 {
		t.Errorf("console-ordered hot water: %.1f ml", b.M.Cup.Volume)
	}
	mustContain(t, b.Type("off"), "ok")
	if !b.FW.Ctrl.Standby() {
		t.Error("off did not switch off")
	}
	mustContain(t, b.Type("clear stats"), "ok")
	if b.FW.Ctrl.Stats().TotalDrinks() != 0 {
		t.Error("stats not cleared")
	}
}
