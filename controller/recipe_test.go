package controller

import "testing"

// Every recipe, including the largest one a user can define, must fit in
// the step array with room for the end marker; Build would otherwise drop
// steps silently.
func TestRecipesFit(t *testing.T) {
	p := DefaultPrefs
	p.ShotScale = MaxShotScale
	defs := DefaultRecipes[:]
	defs = append(defs, RecipeDef{Pucks: MaxPucks, Shot: MaxShot, Water: MaxWater})
	for i, def := range defs {
		want := int(def.Pucks) * 5
		if def.Water > 0 {
			want += 2
		}
		if want >= MaxSteps {
			t.Errorf("recipe %d needs %d steps, only %d fit", i, want, MaxSteps-1)
		}
		var r Recipe
		Build(0, &def, &p, &r)
		n := 0
		for n < MaxSteps && r.Steps[n].Op != OpEnd {
			n++
		}
		if n != want {
			t.Errorf("recipe %d built %d steps, want %d", i, n, want)
		}
	}
}

func TestRecipeValidate(t *testing.T) {
	d := RecipeDef{Pucks: 7, Shot: 5, Water: 9999, Dose: 300, Temp: 2000}
	if !d.Validate() {
		t.Fatal("expected clamping")
	}
	if d != (RecipeDef{Pucks: MaxPucks, Shot: MinShot, Water: MaxWater, Dose: MaxDose, Temp: MaxBrewTemp}) {
		t.Errorf("clamped to %+v", d)
	}
	empty := RecipeDef{}
	empty.Validate()
	if empty.Water < MinWater {
		t.Errorf("a recipe with no coffee must at least pour water: %+v", empty)
	}
	for _, def := range DefaultRecipes {
		if def.Validate() {
			t.Errorf("factory recipe %+v is out of range", def)
		}
	}
}

func TestRecipeUsesItsOwnDoseAndTemp(t *testing.T) {
	var r Recipe
	Build(0, &RecipeDef{Pucks: 1, Shot: 300, Dose: 100, Temp: 940}, &DefaultPrefs, &r)
	if r.Steps[0].Arg != 940 || r.Steps[1].Arg != 100 {
		t.Errorf("steps %+v", r.Steps[:2])
	}
	Build(0, &RecipeDef{Pucks: 1, Shot: 300}, &DefaultPrefs, &r)
	if r.Steps[0].Arg != DefaultPrefs.BrewTemp || r.Steps[1].Arg != DefaultPrefs.Dose {
		t.Errorf("defaults not used: %+v", r.Steps[:2])
	}
}

func TestPrefsValidate(t *testing.T) {
	p := Prefs{BrewTemp: 2000, Dose: 0, ShotScale: 1000, IdleOffMin: -5,
		Slots: [NumSlots]Slot{{Days: 0xff, From: 600, To: 500}, {Days: 1, From: 60, To: 120}}}
	if !p.Validate() {
		t.Fatal("expected clamping")
	}
	if p.BrewTemp != MaxBrewTemp || p.Dose != MinDose || p.ShotScale != MaxShotScale || p.IdleOffMin != 0 {
		t.Errorf("clamped to %+v", p)
	}
	if p.Slots[0] != (Slot{}) {
		t.Errorf("backwards slot kept: %+v", p.Slots[0])
	}
	if p.Slots[1].Days != 1 {
		t.Errorf("good slot dropped")
	}
	if p.Validate() {
		t.Error("validating twice changed something")
	}
}

func TestSchedule(t *testing.T) {
	p := DefaultPrefs
	p.Slots[0] = Slot{Days: 0x1f, From: 6*60 + 45, To: 9 * 60} // weekdays 06:45-09:00
	mon := uint16(0)
	sat := uint16(5 * MinutesPerDay)
	cases := []struct {
		m    uint16
		want bool
	}{
		{mon + 6*60 + 39, false},
		{mon + 6*60 + 40, true}, // warm-up lead
		{mon + 8*60 + 59, true},
		{mon + 9*60, false},
		{sat + 7*60, false},
		{4*MinutesPerDay + 7*60, true}, // Friday
	}
	for _, c := range cases {
		if got := p.WantHot(c.m); got != c.want {
			t.Errorf("WantHot(%d) = %v", c.m, got)
		}
	}
}

func TestConfigSanitizeAvoidsDivideByZero(t *testing.T) {
	cfg := DefaultConfig
	cfg.GrindRate = 0
	var c Controller
	c.Init(&cfg, &DefaultPrefs)
	if c.cfg.GrindRate <= 0 {
		t.Fatal("zero grind rate accepted")
	}
}

func TestLogRing(t *testing.T) {
	var l Log
	for i := 0; i < LogSize+5; i++ {
		l.Add(Event{T: uint32(i)})
	}
	if _, ok := l.At(4); ok {
		t.Error("overwritten event still readable")
	}
	if e, ok := l.At(5); !ok || e.T != 5 {
		t.Errorf("oldest kept event: %+v %v", e, ok)
	}
	if l.Oldest() != 5 || l.Next() != LogSize+5 {
		t.Errorf("oldest %d next %d", l.Oldest(), l.Next())
	}
}
