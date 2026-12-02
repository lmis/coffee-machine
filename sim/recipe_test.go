package sim

import (
	"math"
	"testing"

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/controller"
)

func TestEditRecipeAndBrewIt(t *testing.T) {
	b := NewBench()
	for _, cmd := range []string{"recipe 3 name Cortado", "recipe 3 pucks 2", "recipe 3 shot 40", "recipe 3 temp 94"} {
		mustContain(t, b.Type(cmd), "ok")
	}
	mustContain(t, b.Type("recipes"), "3 Cortado: 2 pucks × 40 ml · dose default · temp 94.0°")
	b.Type("brew cortado")
	if !b.RunUntil(1000, func(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeBrewing }) {
		t.Fatal("brew by name did not start")
	}
	b.RunUntil(10*60*1000, func(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeIdle })
	c := b.M.Cup
	t.Logf("cortado: %.1f ml, %.1f g, %.1f..%.1f °C", c.Volume, c.Coffee, c.MinTemp, c.MaxTemp)
	if math.Abs(c.Volume-80) > 2 || math.Abs(c.Coffee-18) > 0.5 || c.Pucks != 2 {
		t.Errorf("cup %.1f ml %.1f g %d pucks, want 80 ml 18 g 2 pucks", c.Volume, c.Coffee, c.Pucks)
	}
	if c.MinTemp < 92 || c.MaxTemp > 96 {
		t.Errorf("brewed at %.1f..%.1f °C, want about 94", c.MinTemp, c.MaxTemp)
	}
	mustContain(t, b.Text(), "order Cortado", "Cortado ready, 80.")

	// Everything survives a power cut.
	b.PowerCycle()
	if got := board.RecipeName(b.E, 2); got != "Cortado" {
		t.Errorf("name after reboot %q", got)
	}
	if d := b.FW.Ctrl.Recipes()[2]; d != (controller.RecipeDef{Pucks: 2, Shot: 400, Temp: 940}) {
		t.Errorf("recipe after reboot %+v", d)
	}
	if b.FW.Ctrl.Stats().Drinks[2] != 1 {
		t.Error("drink not counted in its slot")
	}
}

func TestRecipeLimitsAndBadInput(t *testing.T) {
	b := NewBench()
	mustContain(t, b.Type("recipe 1 shot 500"), "ok, clamped")
	if got := b.FW.Ctrl.Recipes()[0].Shot; got != controller.MaxShot {
		t.Errorf("shot %d, want clamped to %d", got, controller.MaxShot)
	}
	mustContain(t, b.Type("!N 9 Mocha"), "error: bad arguments")
	mustContain(t, b.Type("!N 1"), "error: bad arguments")
	mustContain(t, b.Type("!W 1 9 1"), "error: bad arguments")
	mustContain(t, b.Type("!N 0 Very Long Name Indeed"), "ok")
	if got := board.RecipeName(b.E, 0); got != "Very Long Na" {
		t.Errorf("long name stored as %q, want 12 characters", got)
	}
	// A recipe with no coffee and no water still pours something.
	b.Type("recipe 2 pucks 0")
	b.Type("recipe 2 water 0")
	if d := b.FW.Ctrl.Recipes()[1]; d.Water < controller.MinWater {
		t.Errorf("empty recipe allowed: %+v", d)
	}
}

func TestRecipeFactoryReset(t *testing.T) {
	b := NewBench()
	b.Type("recipe 3 name Mine")
	b.Type("recipe 3 shot 50")
	mustContain(t, b.Type("recipe 3 reset"), "ok")
	if got := board.RecipeName(b.E, 2); got != "Ristretto" {
		t.Errorf("name %q after reset", got)
	}
	if b.FW.Ctrl.Recipes()[2] != controller.DefaultRecipes[2] {
		t.Errorf("recipe %+v after reset", b.FW.Ctrl.Recipes()[2])
	}
}

func TestCorruptRecipesFallBackToFactory(t *testing.T) {
	b := NewBench()
	b.Type("recipe 1 name Broken")
	b.E.B[448+20] ^= 0xff
	b.PowerCycle()
	if got := board.RecipeName(b.E, 0); got != "Espresso" {
		t.Errorf("name %q after corruption", got)
	}
	brew(t, b, controller.RecipeButton(controller.Doppio))
	isDoppio(t, b.M.Cup)
}

// The touchscreen edits a recipe and types its name on the keyboard.
func TestTouchscreenEditsRecipe(t *testing.T) {
	p := newPanel(t)
	steps := []struct {
		at     [2]int
		screen string
	}{
		{tapSettings, "settings"},
		{[2]int{160, 188}, "recipes"}, // Recipes row
		{[2]int{160, 104}, "edit"},    // third slot
	}
	for _, s := range steps {
		tap(p, s.at)
		p.Run(300)
		if p.U.Screen() != s.screen {
			t.Fatalf("screen %s, want %s", p.U.Screen(), s.screen)
		}
	}
	tap(p, [2]int{292, 107}) // shot +5 ml
	p.Run(300)
	if got := p.B.FW.Ctrl.Recipes()[2].Shot; got != 230 {
		t.Errorf("shot %d after +, want 230", got)
	}
	tap(p, [2]int{270, 50}) // Rename
	p.Run(100)
	if p.U.Screen() != "keyboard" {
		t.Fatalf("screen %s", p.U.Screen())
	}
	for i := 0; i < 12; i++ {
		tap(p, [2]int{293, 181}) // Del
	}
	key := func(row, i int) [2]int {
		x0 := []int{6, 6, 21, 54}[row]
		y := []int{79, 113, 147, 181}[row]
		return [2]int{x0 + i*31 + 14, y}
	}
	snapNow := func() { snap(t, p, "touch-9-keyboard.png") }
	tap(p, [2]int{28, 181}) // shift
	for _, k := range [][2]int{key(3, 2), key(1, 8), key(1, 3), key(1, 4), key(2, 0), key(2, 2), key(1, 8)} {
		tap(p, k) // C o r t a d o
	}
	snapNow()
	tap(p, [2]int{277, 215}) // Save
	p.Run(500)
	if got := board.RecipeName(p.B.E, 2); got != "Cortado" {
		t.Fatalf("name %q after typing", got)
	}
	snap(t, p, "touch-8-recipe-edit.png")
	tap(p, [2]int{237, 220}) // Done
	p.Run(300)
	snap(t, p, "touch-10-recipes.png")
	tap(p, [2]int{160, 220}) // Done
	p.Run(300)
	tap(p, tapDone)
	p.Run(500)
	if p.U.Screen() != "home" || p.U.M.Recipes[2].Name != "Cortado" {
		t.Errorf("home shows %q", p.U.M.Recipes[2].Name)
	}
	snap(t, p, "touch-11-home-cortado.png")
}
