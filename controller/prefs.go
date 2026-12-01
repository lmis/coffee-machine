package controller

// Minutes in a day and a week, for the wall clock.
const (
	MinutesPerDay  = 24 * 60
	MinutesPerWeek = 7 * MinutesPerDay
)

// WarmLeadMin is how long before a scheduled slot the boiler starts heating,
// so that the machine is hot when the slot begins.
const WarmLeadMin = 5

// Slot is one entry of the weekly warm-up schedule: on the days in Days
// (bit 0 = Monday … bit 6 = Sunday) keep the machine hot from From to To,
// in minutes since midnight. A slot with Days == 0 is unused.
type Slot struct {
	Days     uint8
	From, To uint16
}

// NumSlots is the number of schedule entries.
const NumSlots = 4

// Prefs are the user's settings. They are validated before use, so a
// corrupted or silly value can never reach the hardware.
type Prefs struct {
	BrewTemp   int32 // deci-°C
	Dose       int32 // deci-g of coffee per puck
	ShotScale  int32 // percent of each recipe's standard shot volume
	IdleOffMin int32 // minutes idle before standby, 0 = never
	Slots      [NumSlots]Slot
	ZoneOffset int16 // standard time, minutes east of UTC (e.g. 60 for Berlin)
	DST        uint8 // daylight-saving rule: 0 none, 1 EU, 2 US (see board)
}

// Hard limits for preferences.
const (
	MinBrewTemp, MaxBrewTemp     = 850, 960
	MinDose, MaxDose             = 70, 110 // the chamber holds 12 g
	MinShotScale, MaxShotScale   = 70, 150
	MaxIdleOffMin                = 240
	MinZoneOffset, MaxZoneOffset = -720, 840
	MaxDSTRule                   = 2
)

// DefaultPrefs is what a new or reset machine uses.
var DefaultPrefs = Prefs{
	BrewTemp:   920,
	Dose:       90,
	ShotScale:  100,
	IdleOffMin: 30,
}

//go:noinline
func clamp(v *int32, lo, hi int32) bool {
	switch {
	case *v < lo:
		*v = lo
	case *v > hi:
		*v = hi
	default:
		return false
	}
	return true
}

// Validate forces every field into its legal range. It reports whether
// anything had to be changed.
func (p *Prefs) Validate() bool {
	changed := clamp(&p.BrewTemp, MinBrewTemp, MaxBrewTemp)
	changed = clamp(&p.Dose, MinDose, MaxDose) || changed
	changed = clamp(&p.ShotScale, MinShotScale, MaxShotScale) || changed
	changed = clamp(&p.IdleOffMin, 0, MaxIdleOffMin) || changed
	zone := int32(p.ZoneOffset)
	if clamp(&zone, MinZoneOffset, MaxZoneOffset) || zone%15 != 0 {
		p.ZoneOffset = int16(zone - zone%15)
		changed = true
	}
	if p.DST > MaxDSTRule {
		p.DST = 0
		changed = true
	}
	for i := range p.Slots {
		s := &p.Slots[i]
		if s.Days&0x80 != 0 {
			s.Days &= 0x7f
			changed = true
		}
		if s.Days != 0 && (s.From >= MinutesPerDay || s.To > MinutesPerDay || s.From >= s.To) {
			*s = Slot{}
			changed = true
		}
	}
	return changed
}

// covers reports whether the slot is active at minute-of-week m.
func (s Slot) covers(m uint16) bool {
	day, t := m/MinutesPerDay, m%MinutesPerDay
	return s.Days&(1<<day) != 0 && t >= s.From && t < s.To
}

// Scheduled reports whether any slot is active at minute-of-week m.
func (p *Prefs) Scheduled(m uint16) bool {
	m %= MinutesPerWeek
	for _, s := range p.Slots {
		if s.covers(m) {
			return true
		}
	}
	return false
}

// WantHot reports whether the schedule wants the boiler hot at minute m,
// including the warm-up lead before a slot starts.
func (p *Prefs) WantHot(m uint16) bool {
	return p.Scheduled(m) || p.Scheduled(m+WarmLeadMin)
}
