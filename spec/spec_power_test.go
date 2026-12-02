package spec

import (
	"strings"
	"testing"
	"time"
)

// After 30 idle minutes the machine goes to standby: heater off, standby
// light on, boiler cools.
func TestIdleTimeoutToStandby(t *testing.T) {
	r := NewRig(t)
	mark := r.Mark()
	r.MustRunUntil(40*time.Minute, "standby", func() bool { return r.Lights().Standby })
	within(t, "minutes to standby", r.Elapsed().Minutes(), 30, 0.1)
	if sb := find(r.EventsSince(mark), EvStandby); len(sb) != 1 || sb[0].A != ReasonIdle {
		t.Errorf("standby events %v", sb)
	}
	if l := r.Lights(); l.Ready {
		t.Error("ready light in standby")
	}
	if s := r.Status(); s.Standby != 1 || s.Mode != ModeIdle {
		t.Errorf("status %+v", s)
	}
	r.Run(20 * time.Minute)
	if r.Boiler() > 80 {
		t.Errorf("boiler still %.1f °C after 20 min standby", r.Boiler())
	}
}

// Activity restarts the idle timer: the timeout counts from the last drink.
func TestIdleTimeoutCountsFromLastDrink(t *testing.T) {
	r := NewRig(t)
	r.Run(25 * time.Minute)
	r.Brew(1)
	done := r.Elapsed()
	r.MustRunUntil(40*time.Minute, "standby", func() bool { return r.Lights().Standby })
	within(t, "minutes after the drink", (r.Elapsed() - done).Minutes(), 30, 0.2)
}

// A drink button wakes the machine and brews.
func TestDrinkWakesFromStandby(t *testing.T) {
	r := NewRig(t)
	r.PressCancel()
	if !r.Lights().Standby {
		t.Fatal("cancel while idle should switch to standby")
	}
	r.Run(5 * time.Minute)
	mark := r.Mark()
	r.Brew(2)
	if w := find(r.EventsSince(mark), EvWake); len(w) != 1 || w[0].A != ReasonButton {
		t.Errorf("wake events %v", w)
	}
	within(t, "volume", r.Cup().ML, 60, 1.5)
}

// The cancel/power button toggles standby when idle.
func TestCancelTogglesStandby(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	r.PressCancel()
	if !r.Lights().Standby {
		t.Fatal("not in standby")
	}
	r.PressCancel()
	if r.Lights().Standby {
		t.Fatal("still in standby")
	}
}

func TestIdleTimeoutSetting(t *testing.T) {
	r := NewRig(t)
	r.Console("set idle 5")
	r.MustRunUntil(10*time.Minute, "standby", func() bool { return r.Lights().Standby })
	within(t, "minutes", r.Elapsed().Minutes(), 5, 0.1)

	r2 := NewRig(t)
	r2.Console("set idle 0")
	r2.Run(5 * time.Hour)
	if r2.Lights().Standby {
		t.Error("idle 0 should mean never")
	}
}

// ---- schedule ----

// The weekday warm-up heats 5 minutes early, stays on through the slot,
// then the idle timeout applies again.
func TestScheduleWarmsUpForBreakfast(t *testing.T) {
	r := NewRig(t)
	r.Console("sched 1 weekdays 06:45 09:00")
	r.SetClock(time.Date(2026, 11, 29, 23, 0, 0, 0, time.UTC)) // Sunday night
	r.MustRunUntil(2*time.Hour, "standby", func() bool { return r.Lights().Standby })
	mark := r.Mark()
	r.MustRunUntil(10*time.Hour, "the wake-up", func() bool { return !r.Lights().Standby })
	if got := r.Clock().Format("Mon 15:04"); got != "Mon 06:40" {
		t.Errorf("woke at %s, want Mon 06:40", got)
	}
	if w := find(r.EventsSince(mark), EvWake); len(w) != 1 || w[0].A != ReasonSchedule {
		t.Errorf("wake events %v", w)
	}
	r.MustRunUntil(10*time.Minute, "ready", func() bool { return r.Lights().Ready })
	if r.Clock().After(time.Date(2026, 11, 30, 6, 45, 0, 0, time.UTC)) {
		t.Errorf("not ready by 06:45 (ready at %s)", r.Clock().Format("15:04"))
	}
	r.MustRunUntil(4*time.Hour, "standby after the slot", func() bool { return r.Lights().Standby })
	if got := r.Clock().Format("15:04"); got != "09:30" {
		t.Errorf("standby at %s, want 09:30 (slot end + idle timeout)", got)
	}
}

func TestScheduleSkipsTheWeekend(t *testing.T) {
	r := NewRig(t)
	r.Console("sched 1 weekdays 06:45 09:00")
	r.SetClock(time.Date(2026, 12, 4, 23, 0, 0, 0, time.UTC)) // Friday night
	mark := r.Mark()
	r.Run(36 * time.Hour) // to Sunday 11:00
	for _, e := range find(r.EventsSince(mark), EvWake) {
		t.Errorf("woke at the weekend: %v", e)
	}
	if !r.Lights().Standby {
		t.Error("not in standby on Sunday")
	}
}

// Without a clock module, schedules are inert and everything else works.
func TestNoClock(t *testing.T) {
	r := NewRig(t)
	r.Console("sched 1 daily 00:00 23:59")
	r.RemoveClock()
	if got := r.Console("time 2026-11-30 07:00"); !strings.Contains(got, "no clock") {
		t.Errorf("setting the time without a clock: %q", got)
	}
	r.Run(time.Second)
	if s := r.Status(); s.WeekMinute != 65535 {
		t.Errorf("status clock %d, want 65535 (none)", s.WeekMinute)
	}
	r.Brew(2)
	r.MustRunUntil(40*time.Minute, "standby", func() bool { return r.Lights().Standby })
}

// ---- clock, zones and daylight saving ----

// The clock module keeps UTC; local time comes from the zone setting.
func TestLocalTimeFromZone(t *testing.T) {
	r := NewRig(t)
	r.Run(2 * time.Second)
	if got := r.Status().WeekMinute; got != 7*60 {
		t.Errorf("week minute %d, want Monday 07:00 (UTC)", got)
	}
	r.Console("zone +09:00 none")
	r.Run(2 * time.Second)
	if got := r.Status().WeekMinute; got != 16*60 {
		t.Errorf("week minute %d, want Monday 16:00 in UTC+9", got)
	}
	if !r.Clock().Equal(Epoch.Add(4 * time.Second).Truncate(time.Minute)) {
		t.Errorf("changing the zone touched the clock module: %v", r.Clock())
	}
}

// EU summer time: 01:59 CET becomes 03:00 CEST; the module is untouched.
func TestEUSummerTime(t *testing.T) {
	r := NewRig(t)
	r.Console("zone +01:00 eu")
	r.SetClock(time.Date(2026, 3, 29, 0, 50, 0, 0, time.UTC))
	r.Run(2 * time.Second)
	if got := r.Console("time"); !strings.Contains(got, "Sun 2026-03-29 01:50 ·") {
		t.Errorf("before: %q", got)
	}
	r.Run(20 * time.Minute)
	if got := r.Console("time"); !strings.Contains(got, "Sun 2026-03-29 03:10 (summer time)") {
		t.Errorf("after: %q", got)
	}
}

// US rules, and setting the clock by local time.
func TestUSLocalTimeEntry(t *testing.T) {
	r := NewRig(t)
	r.Console("zone -05:00 us")
	if got := r.Console("time 2026-07-04 08:00"); !strings.Contains(got, "Sat 2026-07-04 08:00 (summer time)") {
		t.Errorf("reply %q", got)
	}
	if want := time.Date(2026, 7, 4, 12, 0, 0, 0, time.UTC); !r.Clock().Equal(want) {
		t.Errorf("module holds %v, want %v", r.Clock(), want)
	}
	if got := r.Console("time 2026-01-15 08:00"); !strings.Contains(got, "Thu 2026-01-15 08:00 ·") {
		t.Errorf("winter reply %q", got)
	}
	if want := time.Date(2026, 1, 15, 13, 0, 0, 0, time.UTC); !r.Clock().Equal(want) {
		t.Errorf("module holds %v, want %v", r.Clock(), want)
	}
}

// Schedules follow local time across the change: the 06:45 warm-up wakes
// at 05:40 UTC in winter and 04:40 UTC in summer (Berlin).
func TestScheduleFollowsDST(t *testing.T) {
	for _, c := range []struct {
		name string
		day  int
		wake time.Time
	}{
		{"winter", 23, time.Date(2026, 3, 23, 5, 40, 0, 0, time.UTC)},
		{"summer", 30, time.Date(2026, 3, 30, 4, 40, 0, 0, time.UTC)},
	} {
		t.Run(c.name, func(t *testing.T) {
			r := NewRig(t)
			r.Console("zone +01:00 eu")
			r.Console("sched 1 weekdays 06:45 09:00")
			r.Console("set idle 20")
			r.SetClock(time.Date(2026, 3, c.day, 3, 0, 0, 0, time.UTC))
			r.MustRunUntil(3*time.Hour, "standby", func() bool { return r.Lights().Standby })
			r.MustRunUntil(3*time.Hour, "the wake-up", func() bool { return !r.Lights().Standby })
			if !r.Clock().Equal(c.wake) {
				t.Errorf("woke at %v, want %v", r.Clock(), c.wake)
			}
		})
	}
}
