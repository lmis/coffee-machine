package spec

import (
	"testing"
	"time"
)

// Lifetime stats after a scripted session, and across a power cut.
func TestStats(t *testing.T) {
	r := NewRig(t)
	r.Brew(2)
	r.FreshCup()
	r.Brew(2)
	r.FreshCup()
	r.Brew(1)
	r.RemoveCup()
	r.Press(2)
	r.MustRunUntil(5*time.Minute, "the no-cup abort", func() bool { return r.Status().Fault == FaultNoCup })
	r.MustRunUntil(time.Minute, "cleanup", func() bool { return !r.Busy() })
	r.PowerCycle()
	s := r.Stats()
	if s.Drinks != [6]int{1, 2, 0, 0, 0, 0} || s.Shots != 5 || s.Pucks != 6 || s.GroundDg != 540 || s.Boots != 2 || s.Watchdogs != 0 {
		t.Errorf("stats %+v", s)
	}
	within(t, "water dl", float64(s.WaterDml), 1505, 15)
	within(t, "average shot ds", float64(s.ShotSumDs)/float64(s.Shots), 250, 15)
	within(t, "average brew temp", float64(s.TempSum)/float64(s.Shots)/10, 91.8, 0.6)
	if s.ShotMinDs > s.ShotMaxDs || s.ShotMinDs < 200 || s.ShotMaxDs > 300 {
		t.Errorf("shot min %d max %d", s.ShotMinDs, s.ShotMaxDs)
	}
	if s.Faults != [10]int{0, 0, 0, 1, 0, 0, 0, 0, 0, 0} {
		t.Errorf("faults %v", s.Faults)
	}
	if s.HeaterS < 100 || s.PumpS < 100 {
		t.Errorf("heater %d s pump %d s", s.HeaterS, s.PumpS)
	}
	r.Console("clear stats")
	if s := r.Stats(); s.Shots != 0 || s.Drinks != [6]int{} {
		t.Errorf("after clear %+v", s)
	}
}

// The fault log keeps boots, aborts and halts (not cancels), with the wall
// clock, through power cuts.
func TestFaultLog(t *testing.T) {
	r := NewRig(t)
	r.RemoveCup()
	r.Press(1)
	r.MustRunUntil(5*time.Minute, "abort", func() bool { return r.Status().Fault == FaultNoCup })
	r.MustRunUntil(time.Minute, "cleanup", func() bool { return !r.Busy() })
	r.FreshCup()
	r.Press(1)
	r.Run(time.Second)
	r.PressCancel()
	r.MustRunUntil(time.Minute, "cleanup", func() bool { return !r.Busy() })
	r.PowerCycle()
	log := r.FaultLog()
	want := []LogEntry{
		{0, 1, 7 * 60, EvBoot, BootPowerOn},
		{1, 1, log[1].WeekMinute, EvAbort, FaultNoCup},
		{2, 2, log[2].WeekMinute, EvBoot, BootPowerOn},
	}
	if len(log) != 3 || log[0] != want[0] || log[1] != want[1] || log[2] != want[2] {
		t.Fatalf("log %+v", log)
	}
	if log[1].WeekMinute < 7*60+2 || log[1].WeekMinute > 7*60+3 {
		t.Errorf("abort logged at minute %d", log[1].WeekMinute)
	}
	r.Console("clear log")
	if l := r.FaultLog(); len(l) != 0 {
		t.Errorf("after clear %+v", l)
	}
}

// The log keeps the 16 most recent entries.
func TestFaultLogKeeps16(t *testing.T) {
	r := NewRig(t)
	for i := 0; i < 20; i++ {
		r.PowerCycle()
	}
	log := r.FaultLog()
	if len(log) != 16 || log[0].Seq != 5 || log[15].Seq != 20 || log[15].Boot != 21 {
		t.Errorf("log %+v", log)
	}
}

// A crash with the heater on: the watchdog reboots within half a second,
// every output drops, the reboot is logged and counted, and the machine
// works afterwards.
func TestWatchdogRecoversCrash(t *testing.T) {
	r := NewRig(t)
	r.Press(2)
	r.MustRunUntil(time.Minute, "heating", func() bool { return r.Outputs().Heater && r.Boiler() > 50 })
	r.Crash()
	crashed := r.Elapsed()
	for r.Reboots() == 0 && r.Elapsed()-crashed < 2*time.Second {
		r.Run(time.Millisecond)
		if r.Reboots() == 0 && !r.Outputs().Heater {
			t.Fatal("outputs changed while the firmware was frozen")
		}
	}
	within(t, "ms to reboot", float64((r.Elapsed() - crashed).Milliseconds()), 500, 2)
	// At the reboot every output drops; the fresh firmware then resumes
	// heating on its own.
	if o := r.Outputs(); o != (Outputs{}) {
		t.Errorf("outputs at the reboot %+v", o)
	}
	r.Run(time.Second)
	if b := find(r.Events(), EvBoot); len(b) != 2 || b[1].A != BootWatchdog {
		t.Errorf("boot events %v", b)
	}
	if s := r.Stats(); s.Watchdogs != 1 || s.Boots != 2 {
		t.Errorf("stats %+v", s)
	}
	if log := r.FaultLog(); log[len(log)-1].Code != EvBoot || log[len(log)-1].A != BootWatchdog {
		t.Errorf("log %+v", log)
	}
	// The interrupted drink is not resumed; a new order works.
	if r.Mode() != ModeIdle {
		t.Error("not idle after the reboot")
	}
	r.FreshCup()
	r.Brew(2)
	within(t, "volume", r.Cup().ML, 60, 1.5)
}

// Without the watchdog the same crash leaves the heater on: only a
// hardware thermal fuse would stop it. This is why the watchdog exists.
func TestCrashWithoutWatchdogRunsAway(t *testing.T) {
	r := NewRig(t)
	r.RemoveWatchdog()
	r.MustRunUntil(time.Minute, "heating", func() bool { return r.Outputs().Heater })
	r.Crash()
	r.Run(5 * time.Minute)
	if r.Boiler() < 150 || !r.Outputs().Heater {
		t.Errorf("boiler %.0f °C, heater %v", r.Boiler(), r.Outputs().Heater)
	}
}

// A power cut loses the drink in progress but nothing stored.
func TestPowerCutMidDrink(t *testing.T) {
	r := NewRig(t)
	r.Console("set temp 93")
	r.Press(2)
	r.MustRunUntil(5*time.Minute, "pouring", func() bool { return r.Cup().ML > 10 })
	r.PowerCycle()
	r.Run(time.Second)
	if s := r.Status(); s.Mode != ModeIdle || s.Setpoint != 930 {
		t.Errorf("status after power cut %+v", s)
	}
	if b := find(r.Events(), EvBoot); b[len(b)-1].A != BootPowerOn {
		t.Errorf("boot reason %v", b)
	}
}

// EEPROM is written sparingly: about 30 bytes per drink.
func TestEEPROMWear(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	before := r.EEPROMWrites()
	for i := 0; i < 10; i++ {
		r.FreshCup()
		r.Brew(1)
	}
	perDrink := float64(r.EEPROMWrites()-before) / 10
	if perDrink > 40 {
		t.Errorf("%.1f EEPROM byte writes per drink", perDrink)
	}
}
