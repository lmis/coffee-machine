package ui

import (
	"testing"

	"github.com/lmis/coffee-machine/controller"
	"github.com/lmis/coffee-machine/ui/gfx"
)

// An order can arrive before the machine has told the screen its
// settings; the steps shown must still be real ones.
func TestOrderBeforePrefs(t *testing.T) {
	u := New()
	u.Feed([]byte("E 0 2 1 0\n")) // order doppio
	if got := u.recipe.Steps[0].Arg; got != controller.DefaultPrefs.BrewTemp {
		t.Fatalf("heat step %d before prefs, want the default", got)
	}
	u.Feed([]byte("P 940 95 120 30\n"))
	if got := u.recipe.Steps[0].Arg; got != 940 {
		t.Errorf("heat step %d after prefs, want 940", got)
	}
	if got := u.recipe.Steps[3].Arg; got != 360 {
		t.Errorf("extract step %d after prefs, want 360 (120 %% of 30 ml)", got)
	}
}

func TestProtocolParsing(t *testing.T) {
	u := New()
	u.Feed([]byte("S 1 0 0 1 4 921 920 90 0 0 0 0 3495 12\nTD 1 2 0 0 0 0\nT 2 1 3 3 0 0 0 0 0 0 750 0\n"))
	m := &u.M
	if !m.Known || m.Mode != controller.ModeBrewing || m.Op != controller.OpExtract || m.Temp != 921 || m.Cup {
		t.Errorf("status parsed as %+v", m)
	}
	if m.Drinks[controller.Doppio] != 2 || m.Shots != 3 || m.Watchdogs != 1 {
		t.Errorf("stats parsed as drinks %v shots %d wd %d", m.Drinks, m.Shots, m.Watchdogs)
	}
	// Garbage and partial lines are ignored safely.
	u.Feed([]byte("S x y\nE 1 2\nZZZ\nS 1 0"))
	if m.Mode != controller.ModeBrewing {
		t.Error("garbage changed state")
	}
}

func TestEveryScreenDraws(t *testing.T) {
	u := New()
	var f gfx.Frame
	u.Draw(&f) // connecting
	u.Feed([]byte("P 920 90 100 30\nS 0 0 0 255 0 921 920 80 1 0 0 0 420 1\n"))
	for _, scr := range []screen{scrHome, scrSettings, scrStats} {
		u.scr, u.dirty = scr, true
		if !u.Draw(&f) || len(u.buttons) == 0 {
			t.Errorf("screen %d drew no buttons", scr)
		}
	}
	u.scr = scrHome
	u.Feed([]byte("S 1 0 0 1 4 921 920 90 0 0 0 0 420 1\n"))
	u.dirty = true
	u.Draw(&f)
	if u.Screen() != "brewing" {
		t.Errorf("screen %s while brewing", u.Screen())
	}
}
