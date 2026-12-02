package spec

import (
	"strings"
	"testing"
	"time"
)

// A renamed, edited recipe brews to its own settings, by button and by name.
func TestEditedRecipe(t *testing.T) {
	r := NewRig(t)
	for _, cmd := range []string{"recipe 3 name Cortado", "recipe 3 pucks 2", "recipe 3 shot 40", "recipe 3 temp 94", "recipe 3 dose 10"} {
		if got := r.Console(cmd); got != "ok\n" {
			t.Fatalf("%s: %q", cmd, got)
		}
	}
	if got := r.Recipes()[2]; got != (Recipe{2, 400, 0, 100, 940, "Cortado"}) {
		t.Errorf("recipe %+v", got)
	}
	evs := r.Brew(3) // the third hard button
	c := r.Cup()
	within(t, "volume", c.ML, 80, 1.5)
	within(t, "coffee", c.Coffee, 20, 0.5)
	if c.MinTemp < 92 || c.MaxTemp > 96 {
		t.Errorf("brewed at %.1f..%.1f °C", c.MinTemp, c.MaxTemp)
	}
	if s := steps(evs); s[0] != [2]int{OpHeat, 940} || s[1] != [2]int{OpGrind, 100} || s[3] != [2]int{OpExtract, 400} {
		t.Errorf("steps %v", s)
	}
	if !strings.Contains(r.Transcript(), "Cortado ready, 80.") {
		t.Error("transcript does not name the drink")
	}
	// By name on the console, in any case.
	r.FreshCup()
	r.Console("recipes")
	r.Console("brew cortado")
	r.MustRunUntil(time.Second, "busy", r.Busy)
	r.MustRunUntil(10*time.Minute, "done", func() bool { return !r.Busy() })
	within(t, "volume by name", r.Cup().ML, 80, 1.5)
	if r.Stats().Drinks[2] != 2 {
		t.Error("drinks not counted in the slot")
	}
}

// Recipe edits survive a power cut.
func TestRecipesPersist(t *testing.T) {
	r := NewRig(t)
	r.Console("recipe 6 name Tea water")
	r.Console("recipe 6 water 250")
	r.Console("recipe 1 dose 8.5")
	r.PowerCycle()
	got := r.Recipes()
	if got[5] != (Recipe{0, 0, 2500, 0, 0, "Tea water"}) || got[0].Dose != 85 {
		t.Errorf("after power cycle %+v", got)
	}
}

// Factory reset puts one slot back, name included.
func TestRecipeFactoryReset(t *testing.T) {
	r := NewRig(t)
	r.Console("recipe 3 name Mine")
	r.Console("recipe 3 shot 50")
	r.Console("recipe 3 reset")
	if got := r.Recipes()[2]; got != (Recipe{1, 180, 0, 0, 0, "Ristretto"}) {
		t.Errorf("after reset %+v", got)
	}
}

// Recipe values are kept within safe, sensible limits.
func TestRecipeLimits(t *testing.T) {
	cases := []struct {
		line  string
		reply string
		want  Recipe // slot 0 afterwards
	}{
		{"W 0 1 5000", "K 1", Recipe{1, 1500, 0, 0, 0, "Espresso"}},
		{"W 0 1 50", "K 1", Recipe{1, 100, 0, 0, 0, "Espresso"}},
		{"W 0 0 5", "K 1", Recipe{2, 300, 0, 0, 0, "Espresso"}},
		{"W 0 2 50", "K 1", Recipe{1, 300, 100, 0, 0, "Espresso"}},
		{"W 0 2 9999", "K 1", Recipe{1, 300, 3000, 0, 0, "Espresso"}},
		{"W 0 3 200", "K 1", Recipe{1, 300, 0, 110, 0, "Espresso"}},
		{"W 0 3 0", "K", Recipe{1, 300, 0, 0, 0, "Espresso"}},
		{"W 0 4 2000", "K 1", Recipe{1, 300, 0, 0, 960, "Espresso"}},
		{"W 0 4 935", "K", Recipe{1, 300, 0, 0, 935, "Espresso"}},
		{"W 0 5 1", "X 2", Recipe{1, 300, 0, 0, 0, "Espresso"}},
		{"W 6 1 300", "X 2", Recipe{1, 300, 0, 0, 0, "Espresso"}},
		{"N 0 Very Long Name Indeed", "K", Recipe{1, 300, 0, 0, 0, "Very Long Na"}},
		{"N 0   Flat White  ", "K", Recipe{1, 300, 0, 0, 0, "Flat White"}},
		{"N 0", "X 2", Recipe{1, 300, 0, 0, 0, "Espresso"}},
		{"N 9 Mocha", "X 2", Recipe{1, 300, 0, 0, 0, "Espresso"}},
	}
	for _, c := range cases {
		t.Run(c.line, func(t *testing.T) {
			r := NewRig(t)
			r.Run(100 * time.Millisecond)
			if got := r.Raw(c.line); len(got) != 1 || got[0] != c.reply {
				t.Errorf("reply %q, want %q", got, c.reply)
			}
			if got := r.Recipes()[0]; got != c.want {
				t.Errorf("slot 1 %+v, want %+v", got, c.want)
			}
		})
	}
}

// A recipe with neither coffee nor water still pours at least 10 ml.
func TestEmptyRecipeStillPours(t *testing.T) {
	r := NewRig(t)
	r.Console("recipe 2 pucks 0")
	r.Console("recipe 2 water 0")
	if got := r.Recipes()[1]; got.Pucks != 0 || got.Water != 100 {
		t.Errorf("recipe %+v", got)
	}
	r.Brew(2)
	within(t, "volume", r.Cup().ML, 10, 1)
}

// Corrupt recipes in EEPROM fall back to the factory menu.
func TestCorruptRecipesFallBack(t *testing.T) {
	r := NewRig(t)
	r.Console("recipe 1 name Broken")
	r.CorruptEEPROM(EEPROMRecipes+20, 1)
	r.PowerCycle()
	if got := r.Recipes()[0]; got != (Recipe{1, 300, 0, 0, 0, "Espresso"}) {
		t.Errorf("after corruption %+v", got)
	}
}
