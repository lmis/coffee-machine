package sim

import (
	"fmt"
	"testing"

	"github.com/lmis/coffee-machine/board"
)

// The real-time clock keeps UTC; the firmware shows local time and moves
// it an hour when summer time starts, without touching the clock module.
func TestClockFollowsDST(t *testing.T) {
	b := NewBench()
	mustContain(t, b.Type("zone +01:00 eu"), "ok")
	b.Raw(fmt.Sprintf("c %d", board.MinutesAt(2026, 3, 29, 0, 50))) // 01:50 CET
	mustContain(t, b.Type("time"), "Sun 2026-03-29 01:50 · UTC+01:00 EU")
	b.Run(20*60*1000 + 2000) // past 01:00 UTC: clocks go forward; the RTC is read once a second
	out := b.Type("time")
	mustContain(t, out, "Sun 2026-03-29 03:10 (summer time)")
	mustContain(t, b.Type("status"), "clock Sun 03:10")
	if utc := b.M.UTC(); utc != board.MinutesAt(2026, 3, 29, 1, 10) {
		t.Errorf("the RTC itself moved: %d", utc)
	}
}

// Setting the clock by local time works in any zone, including US rules.
func TestSetClockInLocalTime(t *testing.T) {
	b := NewBench()
	b.Type("zone -05:00 us")
	mustContain(t, b.Type("time 2026-07-04 08:00"), "Sat 2026-07-04 08:00 (summer time)")
	if got, want := b.M.UTC(), board.MinutesAt(2026, 7, 4, 12, 0); got != want {
		t.Errorf("RTC holds %d, want %d (12:00 UTC)", got, want)
	}
}

// The weekday warm-up at 06:45 follows local time on both sides of the
// spring change, so it wakes at 05:40 UTC in winter and 04:40 UTC in summer.
func TestScheduleFollowsLocalTimeAcrossDST(t *testing.T) {
	for _, c := range []struct {
		name string
		day  int32 // Monday in March 2026
		wake uint32
	}{
		{"winter", 23, board.MinutesAt(2026, 3, 23, 5, 40)},
		{"summer", 30, board.MinutesAt(2026, 3, 30, 4, 40)},
	} {
		t.Run(c.name, func(t *testing.T) {
			b := NewBench()
			b.Type("zone +01:00 eu")
			b.Type("sched 1 weekdays 06:45 09:00")
			b.Type("set idle 20")
			b.Raw(fmt.Sprintf("c %d", board.MinutesAt(2026, 3, c.day, 3, 0)))
			// Idle timeout first puts it to sleep.
			if !b.RunUntil(3*60*60*1000, func(b *Bench) bool { return b.FW.Ctrl.Standby() }) {
				t.Fatal("never went to standby")
			}
			if !b.RunUntil(3*60*60*1000, func(b *Bench) bool { return !b.FW.Ctrl.Standby() }) {
				t.Fatal("schedule never woke it")
			}
			if got := b.M.UTC(); got != c.wake {
				y, m, d := board.CivilFromDays(int32(got / 1440))
				t.Errorf("woke at %04d-%02d-%02d %02d:%02d UTC, want 06:40 local", y, m, d, got%1440/60, got%60)
			}
		})
	}
}
