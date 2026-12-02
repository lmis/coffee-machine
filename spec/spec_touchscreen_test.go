package spec

import (
	"reflect"
	"testing"
	"time"
)

// The touchscreen is specified by what its buttons say and what tapping
// them does, never by where they are or how they look.

var homeButtons = []string{"Espresso", "Doppio", "Ristretto", "Lungo", "Americano", "Hot water", "Standby", "Settings", "Stats"}

func buttonsAre(t *testing.T, r *Rig, screen string, want []string) {
	t.Helper()
	if r.Screen() != screen {
		t.Fatalf("screen %q, want %q", r.Screen(), screen)
	}
	if got := r.Buttons(); !reflect.DeepEqual(got, want) {
		t.Errorf("%s buttons\n got %q\nwant %q", screen, got, want)
	}
}

func TestTouchscreenHome(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	buttonsAre(t, r, "home", homeButtons)
	r.Snapshot("touch-1-home-heating")
}

func TestTouchscreenOrders(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	r.Tap("Doppio")
	buttonsAre(t, r, "brewing", []string{"Cancel"})
	r.MustRunUntil(5*time.Minute, "pouring", func() bool { return r.Cup().ML > 10 })
	r.Snapshot("touch-2-brewing")
	r.MustRunUntil(5*time.Minute, "home", func() bool { return r.Screen() == "home" })
	within(t, "volume", r.Cup().ML, 60, 1.5)
	r.Snapshot("touch-3-doppio-ready")
}

func TestTouchscreenNeedsCup(t *testing.T) {
	r := NewRig(t)
	r.RemoveCup()
	r.Run(time.Second)
	r.Tap("Lungo")
	r.MustRunUntil(5*time.Minute, "the pour step", func() bool { return r.Status().Op == OpExtract })
	r.Run(time.Second)
	r.Snapshot("touch-4-place-cup")
	r.FreshCup()
	r.MustRunUntil(5*time.Minute, "home", func() bool { return r.Screen() == "home" })
	within(t, "volume", r.Cup().ML, 80, 1.5)
}

func TestTouchscreenCancel(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	r.Tap("Lungo")
	r.MustRunUntil(5*time.Minute, "pouring", func() bool { return r.Cup().ML > 5 })
	r.Tap("Cancel")
	r.MustRunUntil(time.Minute, "home", func() bool { return r.Screen() == "home" && !r.Busy() })
	if r.Status().Fault != FaultCancelled {
		t.Error("not cancelled")
	}
}

func TestTouchscreenStandby(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	r.Tap("Standby")
	r.Run(time.Second)
	if !r.Lights().Standby {
		t.Fatal("not in standby")
	}
	want := append(append([]string{}, homeButtons[:6]...), "Wake", "Settings", "Stats")
	buttonsAre(t, r, "home", want)
	r.Snapshot("touch-6-standby")
	r.Tap("Wake")
	r.Run(time.Second)
	if r.Lights().Standby {
		t.Fatal("still in standby")
	}
	// A drink tile wakes it too.
	r.Tap("Standby")
	r.Run(time.Second)
	r.Tap("Espresso")
	r.MustRunUntil(10*time.Minute, "the drink", func() bool { return r.Cup().ML > 29 && !r.Busy() })
}

var settingsButtons = []string{
	"Temperature –", "Temperature +", "Coffee per puck –", "Coffee per puck +",
	"Shot size –", "Shot size +", "Standby after –", "Standby after +",
	"Warm up", "Recipes", "Done",
}

func TestTouchscreenSettings(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	r.Tap("Settings")
	buttonsAre(t, r, "settings", settingsButtons)
	for _, b := range []string{"Temperature +", "Temperature +", "Coffee per puck –", "Shot size +", "Standby after –", "Warm up"} {
		r.Tap(b)
	}
	r.Run(time.Second)
	s := r.Settings()
	if s.Temp != 930 || s.Dose != 85 || s.Shot != 110 || s.IdleMin != 25 || s.Slots[0] != [3]int{31, 405, 540} {
		t.Errorf("settings %+v", s)
	}
	r.Snapshot("touch-5-settings")
	r.Tap("Warm up")
	r.Run(time.Second)
	if r.Settings().Slots[0] != [3]int{} {
		t.Error("warm-up did not toggle off")
	}
	r.Tap("Done")
	buttonsAre(t, r, "home", homeButtons)
	r.PowerCycle()
	if r.Settings().Temp != 930 {
		t.Error("touchscreen setting not kept through a power cut")
	}
}

func TestTouchscreenStats(t *testing.T) {
	r := NewRig(t)
	r.Brew(2)
	r.Tap("Stats")
	r.Run(time.Second)
	buttonsAre(t, r, "stats", []string{"Done"})
	r.Snapshot("touch-7-stats")
	r.Tap("Done")
	buttonsAre(t, r, "home", homeButtons)
}

var editButtons = []string{
	"Rename", "Pucks –", "Pucks +", "Shot per puck –", "Shot per puck +", "Hot water –", "Hot water +",
	"Coffee per puck –", "Coffee per puck +", "Temperature –", "Temperature +", "Factory reset", "Done",
}

func TestTouchscreenEditsRecipe(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	r.Tap("Settings")
	r.Tap("Recipes")
	buttonsAre(t, r, "recipes", append(append([]string{}, homeButtons[:6]...), "Done"))
	r.Tap("Ristretto")
	buttonsAre(t, r, "edit", editButtons)
	for _, b := range []string{"Pucks +", "Shot per puck +", "Hot water +", "Coffee per puck +", "Temperature –"} {
		r.Tap(b)
	}
	r.Run(time.Second)
	if got := r.Recipes()[2]; got != (Recipe{2, 230, 100, 95, 915, "Ristretto"}) {
		t.Errorf("after edits %+v", got)
	}
	r.Tap("Rename")
	if r.Screen() != "keyboard" {
		t.Fatalf("screen %s", r.Screen())
	}
	for i := 0; i < 12; i++ {
		r.Tap("Del")
	}
	r.TypeText("Cortado 2")
	r.Snapshot("touch-9-keyboard")
	r.Tap("Save")
	r.Run(time.Second)
	if got := r.Recipes()[2].Name; got != "Cortado 2" {
		t.Errorf("name %q", got)
	}
	r.Snapshot("touch-8-recipe-edit")
	r.Tap("Done")
	r.Snapshot("touch-10-recipes")
	r.Tap("Done")
	r.Tap("Done")
	if r.Buttons()[2] != "Cortado 2" {
		t.Errorf("home tile %q", r.Buttons()[2])
	}
	r.Snapshot("touch-11-home-cortado")
	// Factory reset from the editor.
	r.Tap("Settings")
	r.Tap("Recipes")
	r.Tap("Cortado 2")
	r.Tap("Factory reset")
	r.Run(time.Second)
	if got := r.Recipes()[2]; got != (Recipe{1, 180, 0, 0, 0, "Ristretto"}) {
		t.Errorf("after factory reset %+v", got)
	}
}

// Cancelling the keyboard keeps the old name.
func TestTouchscreenKeyboardCancel(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	r.Tap("Settings")
	r.Tap("Recipes")
	r.Tap("Lungo")
	r.Tap("Rename")
	r.TypeText("xyz")
	r.Tap("Cancel")
	if r.Screen() != "edit" || r.Recipes()[3].Name != "Lungo" {
		t.Errorf("screen %s, name %q", r.Screen(), r.Recipes()[3].Name)
	}
}

// The touchscreen follows changes made elsewhere: the console, the hard
// buttons, a reboot of the controller.
func TestTouchscreenFollowsTheMachine(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	r.Console("recipe 1 name Short")
	r.Run(time.Second)
	if r.Buttons()[0] != "Short" {
		t.Errorf("tile %q after a console rename", r.Buttons()[0])
	}
	r.Console("off")
	r.Run(time.Second)
	if !r.HasButton("Wake") {
		t.Error("touchscreen missed standby")
	}
	r.Console("on")
	r.Press(2)
	r.Run(time.Second)
	if r.Screen() != "brewing" {
		t.Errorf("screen %s while a hard-button order brews", r.Screen())
	}
	r.PowerCycle()
	r.Run(2 * time.Second)
	r.Tap("Short")
	r.MustRunUntil(10*time.Minute, "the drink", func() bool { return r.Cup().ML > 29 && !r.Busy() })
}
