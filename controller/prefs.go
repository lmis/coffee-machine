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
}

// Hard limits for preferences.
const (
	MinBrewTemp, MaxBrewTemp   = 850, 960
	MinDose, MaxDose           = 70, 110 // the chamber holds 12 g
	MinShotScale, MaxShotScale = 70, 150
	MaxIdleOffMin              = 240
)

// DefaultPrefs is what a new or reset machine uses.
var DefaultPrefs = Prefs{
	BrewTemp:   920,
	Dose:       90,
	ShotScale:  100,
	IdleOffMin: 30,
}

func clamp(v, lo, hi int32) int32 {
	if v < lo {
		return lo
	}
	if v > hi {
		return hi
	}
	return v
}

// Validate forces every field into its legal range. It reports whether
// anything had to be changed.
func (p *Prefs) Validate() bool {
	before := *p
	p.BrewTemp = clamp(p.BrewTemp, MinBrewTemp, MaxBrewTemp)
	p.Dose = clamp(p.Dose, MinDose, MaxDose)
	p.ShotScale = clamp(p.ShotScale, MinShotScale, MaxShotScale)
	p.IdleOffMin = clamp(p.IdleOffMin, 0, MaxIdleOffMin)
	for i := range p.Slots {
		s := &p.Slots[i]
		s.Days &= 0x7f
		if s.From >= MinutesPerDay || s.To > MinutesPerDay || s.From >= s.To {
			*s = Slot{}
		}
	}
	return *p != before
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
