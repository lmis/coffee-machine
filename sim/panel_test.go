package sim

import (
	"image"
	"image/png"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/lmis/coffee-machine/controller"
)

// Screen coordinates of the touchscreen controls (see ui/draw.go).
var (
	tapDoppio   = [2]int{162, 88}
	tapLungo    = [2]int{57, 155}
	tapPower    = [2]int{57, 214}
	tapSettings = [2]int{160, 214}
	tapStats    = [2]int{263, 214}
	tapDone     = [2]int{160, 218}
	tapCancel   = [2]int{160, 211}
	tapTempUp   = [2]int{291, 48}
	tapWarmup   = [2]int{269, 176}
)

func tap(p *Panel, at [2]int) { p.Tap(at[0], at[1]) }

// snap saves the screen as a PNG when SCREENSHOTS names a directory, at
// 2× scale so it is legible in docs.
func snap(t *testing.T, p *Panel, name string) {
	dir := os.Getenv("SCREENSHOTS")
	if dir == "" {
		return
	}
	p.Sync()
	src := image.NewRGBA(image.Rect(0, 0, 320, 240))
	p.FB.RGBA(src.Pix)
	dst := image.NewRGBA(image.Rect(0, 0, 640, 480))
	for y := 0; y < 480; y++ {
		for x := 0; x < 640; x++ {
			dst.Set(x, y, src.At(x/2, y/2))
		}
	}
	f, err := os.Create(filepath.Join(dir, name))
	if err != nil {
		t.Fatal(err)
	}
	defer f.Close()
	png.Encode(f, dst)
}

func newPanel(t *testing.T) *Panel {
	t.Helper()
	b := NewBenchAt(7 * 60)
	p := NewPanel(b)
	if !p.RunUntil(2000, func(p *Panel) bool { return p.U.M.Known && p.U.M.PrefsOK }) {
		t.Fatal("touchscreen never heard from the machine")
	}
	return p
}

func TestTouchscreenMakesDoppio(t *testing.T) {
	p := newPanel(t)
	p.Run(1000)
	snap(t, p, "touch-1-home-heating.png")
	tap(p, tapDoppio)
	if !p.RunUntil(2000, func(p *Panel) bool { return p.U.Screen() == "brewing" }) {
		t.Fatalf("screen %s after tapping doppio", p.U.Screen())
	}
	p.RunUntil(5*60*1000, func(p *Panel) bool { return p.U.M.Op == controller.OpExtract && p.B.M.Cup.Volume > 10 })
	snap(t, p, "touch-2-brewing.png")
	if !p.RunUntil(10*60*1000, func(p *Panel) bool { return p.U.Screen() == "home" && p.B.M.Cup.Volume > 55 }) {
		t.Fatal("never finished")
	}
	isDoppio(t, p.B.M.Cup)
	snap(t, p, "touch-3-doppio-ready.png")
	if p.U.M.Drinks[controller.Doppio] != 1 {
		t.Errorf("touchscreen stats: %v", p.U.M.Drinks)
	}
}

func TestTouchscreenNeedsCup(t *testing.T) {
	p := newPanel(t)
	p.B.M.CupPresent = false
	tap(p, tapLungo)
	if !p.RunUntil(5*60*1000, func(p *Panel) bool { return p.U.M.Op == controller.OpExtract && !p.U.M.Cup }) {
		t.Fatal("never waited for a cup")
	}
	p.Run(1000)
	snap(t, p, "touch-4-place-cup.png")
	p.B.M.PlaceCup()
	p.RunUntil(5*60*1000, func(p *Panel) bool { return p.U.Screen() == "home" })
	if p.B.M.Cup.Volume < 78 {
		t.Errorf("lungo %.1f ml", p.B.M.Cup.Volume)
	}
}

func TestTouchscreenCancel(t *testing.T) {
	p := newPanel(t)
	tap(p, tapLungo)
	p.RunUntil(5*60*1000, func(p *Panel) bool { return p.B.M.Cup.Volume > 5 })
	tap(p, tapCancel)
	if !p.RunUntil(60*1000, func(p *Panel) bool { return p.B.FW.Ctrl.Fault() == controller.FaultCancelled }) {
		t.Fatal("cancel did nothing")
	}
	p.RunUntil(60*1000, func(p *Panel) bool { return p.U.Screen() == "home" })
	if !strings.Contains(p.U.Screen(), "home") {
		t.Errorf("screen %s", p.U.Screen())
	}
}

func TestTouchscreenSettings(t *testing.T) {
	p := newPanel(t)
	tap(p, tapSettings)
	p.Run(200)
	if p.U.Screen() != "settings" {
		t.Fatalf("screen %s", p.U.Screen())
	}
	tap(p, tapTempUp)
	p.Run(200)
	tap(p, tapTempUp)
	p.Run(200)
	tap(p, tapWarmup)
	p.Run(500)
	snap(t, p, "touch-5-settings.png")
	got := p.B.FW.Ctrl.Prefs()
	if got.BrewTemp != 930 {
		t.Errorf("temp %d after two taps on +", got.BrewTemp)
	}
	if got.Slots[0] != (controller.Slot{Days: 0x1f, From: 405, To: 540}) {
		t.Errorf("warm-up toggle set %+v", got.Slots[0])
	}
	// Saved to EEPROM: survives a power cut.
	p.B.PowerCycle()
	if p.B.FW.Ctrl.Prefs().BrewTemp != 930 {
		t.Error("touchscreen setting not persisted")
	}
	tap(p, tapDone)
	p.Run(200)
	if p.U.Screen() != "home" {
		t.Errorf("screen %s after done", p.U.Screen())
	}
}

func TestTouchscreenPowerAndStats(t *testing.T) {
	p := newPanel(t)
	tap(p, tapPower)
	p.Run(1000)
	if !p.B.FW.Ctrl.Standby() || !p.U.M.Standby {
		t.Fatal("power button did not switch to standby")
	}
	snap(t, p, "touch-6-standby.png")
	// A drink tile wakes it and brews.
	tap(p, tapDoppio)
	p.RunUntil(10*60*1000, func(p *Panel) bool { return p.B.FW.Ctrl.DrinksMade() == 1 && p.U.Screen() == "home" })
	tap(p, tapStats)
	p.Run(500)
	if p.U.Screen() != "stats" || p.U.M.Shots != 2 {
		t.Errorf("screen %s, shots %d", p.U.Screen(), p.U.M.Shots)
	}
	snap(t, p, "touch-7-stats.png")
}
