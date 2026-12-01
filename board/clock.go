package board

import "github.com/lmis/coffee-machine/controller"

// Time keeping. The real-time clock holds UTC, which never jumps, as
// minutes since 2000-01-01 00:00. Local time is derived from the zone in
// the preferences: a fixed offset plus an optional daylight-saving rule.
// Everything here is integer arithmetic, small enough for the Uno.

// DST rules.
const (
	DSTNone = 0
	DSTEU   = 1 // last Sunday of March 01:00 UTC to last Sunday of October 01:00 UTC
	DSTUS   = 2 // second Sunday of March 02:00 local to first Sunday of November 02:00 local
)

// monthStart is the day of the year each month starts on (non-leap).
var monthStart = [13]uint16{0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334, 365}

// DaysFromCivil counts days from 2000-01-01 to the given date. It is valid
// for 2000 to 2099, where every fourth year is a leap year, which keeps it
// small on the Uno.
func DaysFromCivil(y, m, d int32) int32 {
	yy := y - 2000
	days := yy*365 + (yy+3)/4 + int32(monthStart[m-1]) + d - 1
	if m > 2 && yy%4 == 0 {
		days++
	}
	return days
}

// CivilFromDays is the inverse of DaysFromCivil.
func CivilFromDays(z int32) (y, m, d int32) {
	y = 2000 + z/1461*4
	r := z % 1461
	leap := r < 366
	if !leap {
		r -= 366
		y += 1 + r/365
		r %= 365
	}
	m = 1
	for {
		end := int32(monthStart[m])
		if leap && m >= 2 {
			end++
		}
		if r < end {
			break
		}
		m++
	}
	start := int32(monthStart[m-1])
	if leap && m > 2 {
		start++
	}
	return y, m, r - start + 1
}

// Weekday of a day number, Monday = 0. 2000-01-01 was a Saturday.
func Weekday(days int32) int32 { return (days + 5) % 7 }

func lastSunday(y, m int32) int32 {
	last := DaysFromCivil(y, m+1, 1) - 1
	return last - (Weekday(last)+1)%7
}

func nthSunday(y, m, n int32) int32 {
	first := DaysFromCivil(y, m, 1)
	return first + (6-Weekday(first)+7)%7 + 7*(n-1)
}

// InDST reports whether daylight saving time is in force at utc (minutes
// since 2000) for a zone with standard offset off minutes and rule.
func InDST(utc uint32, off int32, rule uint8) bool {
	if rule == DSTNone {
		return false
	}
	y, _, _ := CivilFromDays((int32(utc) + off) / controller.MinutesPerDay)
	var start, end int32
	switch rule {
	case DSTEU:
		start = lastSunday(y, 3)*controller.MinutesPerDay + 60
		end = lastSunday(y, 10)*controller.MinutesPerDay + 60
	case DSTUS:
		start = nthSunday(y, 3, 2)*controller.MinutesPerDay + 120 - off
		end = nthSunday(y, 11, 1)*controller.MinutesPerDay + 120 - off - 60
	default:
		return false
	}
	return int32(utc) >= start && int32(utc) < end
}

// LocalMinutes converts UTC to local minutes since 2000 for the zone in p.
func LocalMinutes(utc uint32, p *controller.Prefs) (local uint32, dst bool) {
	off := int32(p.ZoneOffset)
	dst = InDST(utc, off, p.DST)
	if dst {
		off += 60
	}
	return uint32(int32(utc) + off), dst
}

// UTCFromLocal converts local minutes since 2000 back to UTC. In the hour
// that happens twice when clocks go back, it picks the second (standard
// time); a local time skipped when clocks go forward is read as standard.
func UTCFromLocal(local uint32, p *controller.Prefs) uint32 {
	utc := uint32(int32(local) - int32(p.ZoneOffset))
	if InDST(utc-60, int32(p.ZoneOffset), p.DST) && InDST(utc, int32(p.ZoneOffset), p.DST) {
		utc -= 60
	}
	return utc
}

// WeekMinute is the minute of the week (Monday 00:00 = 0) of a local time.
func WeekMinute(local uint32) uint16 {
	days := int32(local / controller.MinutesPerDay)
	return uint16(Weekday(days)*controller.MinutesPerDay + int32(local%controller.MinutesPerDay))
}

// MinutesAt is a convenience for building times: minutes since 2000 of a
// date and time of day.
func MinutesAt(y, mo, d, h, mi int32) uint32 {
	return uint32(DaysFromCivil(y, mo, d)*controller.MinutesPerDay + h*60 + mi)
}
