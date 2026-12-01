package controller

import "testing"

// Every recipe, at the largest settings, must fit in the step array with
// room for the end marker; Build would otherwise drop steps silently.
func TestRecipesFit(t *testing.T) {
	p := DefaultPrefs
	p.ShotScale = MaxShotScale
	for id := RecipeID(0); id < NumRecipes; id++ {
		def := Recipes[id]
		want := int(def.Pucks) * 5
		if def.Water > 0 {
			want += 2
		}
		if want >= MaxSteps {
			t.Errorf("%s needs %d steps, only %d fit", def.Name, want, MaxSteps-1)
		}
		var r Recipe
		Build(id, &p, &r)
		n := 0
		for n < MaxSteps && r.Steps[n].Op != OpEnd {
			n++
		}
		if n != want {
			t.Errorf("%s built %d steps, want %d", def.Name, n, want)
		}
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
	c := New(cfg, DefaultPrefs)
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
