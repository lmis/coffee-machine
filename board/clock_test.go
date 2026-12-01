package board

import (
	"testing"
	"time"

	"github.com/lmis/coffee-machine/controller"
)

// The calendar maths must agree with Go's time package for every day of
// the century.
func TestCalendarMatchesGo(t *testing.T) {
	start := time.Date(2000, 1, 1, 0, 0, 0, 0, time.UTC)
	for day := int32(0); day < 36525; day++ {
		ref := start.AddDate(0, 0, int(day))
		if got := DaysFromCivil(int32(ref.Year()), int32(ref.Month()), int32(ref.Day())); got != day {
			t.Fatalf("DaysFromCivil(%s) = %d, want %d", ref.Format("2006-01-02"), got, day)
		}
		y, m, d := CivilFromDays(day)
		if y != int32(ref.Year()) || m != int32(ref.Month()) || d != int32(ref.Day()) {
			t.Fatalf("CivilFromDays(%d) = %d-%d-%d, want %s", day, y, m, d, ref.Format("2006-01-02"))
		}
		wantWd := (int32(ref.Weekday()) + 6) % 7 // Go: Sunday = 0; ours: Monday = 0
		if Weekday(day) != wantWd {
			t.Fatalf("weekday of %s = %d, want %d", ref.Format("2006-01-02"), Weekday(day), wantWd)
		}
	}
}

// DST must agree with the real tz database for Berlin and New York, for
// every hour of several years, including the transition hours.
func TestDSTMatchesTimezoneDatabase(t *testing.T) {
	zones := []struct {
		name string
		p    controller.Prefs
	}{
		{"Europe/Berlin", controller.Prefs{ZoneOffset: 60, DST: DSTEU}},
		{"Europe/London", controller.Prefs{ZoneOffset: 0, DST: DSTEU}},
		{"America/New_York", controller.Prefs{ZoneOffset: -300, DST: DSTUS}},
		{"America/Los_Angeles", controller.Prefs{ZoneOffset: -480, DST: DSTUS}},
		{"Asia/Tokyo", controller.Prefs{ZoneOffset: 540, DST: DSTNone}},
	}
	for _, z := range zones {
		loc, err := time.LoadLocation(z.name)
		if err != nil {
			t.Skipf("no tz database: %v", err)
		}
		from := time.Date(2024, 1, 1, 0, 0, 0, 0, time.UTC)
		to := time.Date(2028, 1, 1, 0, 0, 0, 0, time.UTC)
		for ts := from; ts.Before(to); ts = ts.Add(30 * time.Minute) {
			utc := uint32(ts.Sub(time.Date(2000, 1, 1, 0, 0, 0, 0, time.UTC)).Minutes())
			local, _ := LocalMinutes(utc, &z.p)
			_, off := ts.In(loc).Zone()
			if want := int32(utc) + int32(off/60); int32(local) != want {
				t.Fatalf("%s at %s UTC: local offset %d min, want %d", z.name, ts.Format("2006-01-02 15:04"), int32(local)-int32(utc), off/60)
			}
			// Round trip, except in the repeated hour where two UTC times
			// map to one local time.
			if back := UTCFromLocal(local, &z.p); back != utc {
				if alt, _ := LocalMinutes(back, &z.p); alt != local {
					t.Fatalf("%s: UTCFromLocal(%d) = %d, want %d", z.name, local, back, utc)
				}
			}
		}
	}
}

func TestWeekMinute(t *testing.T) {
	// 2026-12-01 is a Tuesday.
	if got := WeekMinute(MinutesAt(2026, 12, 1, 7, 30)); got != controller.MinutesPerDay+7*60+30 {
		t.Errorf("Tue 07:30 = %d", got)
	}
}
