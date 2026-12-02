package spec

import (
	"strings"
	"testing"
	"time"
)

func TestFactorySettings(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	want := Settings{Temp: 920, Dose: 90, Shot: 100, IdleMin: 30, Zone: 0, DST: 0}
	if got := r.Settings(); got != want {
		t.Errorf("factory settings %+v, want %+v", got, want)
	}
}

// Each setting changes the drink as you would expect.
func TestSettingsChangeTheDrink(t *testing.T) {
	r := NewRig(t)
	for _, cmd := range []string{"set temp 94", "set dose 10", "set shot 120"} {
		if got := r.Console(cmd); got != "ok\n" {
			t.Fatalf("%s: %q", cmd, got)
		}
	}
	evs := r.Brew(2)
	c := r.Cup()
	within(t, "volume (120 % of 2 × 30 ml)", c.ML, 72, 1.5)
	within(t, "coffee (2 × 10 g)", c.Coffee, 20, 0.5)
	if c.MinTemp < 92 || c.MaxTemp > 96 {
		t.Errorf("brewed at %.1f..%.1f °C, want about 94", c.MinTemp, c.MaxTemp)
	}
	if s := steps(evs); s[0] != [2]int{OpHeat, 940} || s[1] != [2]int{OpGrind, 100} || s[3] != [2]int{OpExtract, 360} {
		t.Errorf("steps %v", s)
	}
	r.Run(5 * time.Minute)
	within(t, "idle boiler", r.Boiler(), 94, 1.2)
}

// Out-of-range values are clamped to the limits, and say so.
func TestSettingLimits(t *testing.T) {
	cases := []struct {
		line   string
		reply  string
		field  func(Settings) int
		stored int
	}{
		{"P 0 1500", "K 1", func(s Settings) int { return s.Temp }, 960},
		{"P 0 700", "K 1", func(s Settings) int { return s.Temp }, 850},
		{"P 1 50", "K 1", func(s Settings) int { return s.Dose }, 70},
		{"P 1 200", "K 1", func(s Settings) int { return s.Dose }, 110},
		{"P 2 10", "K 1", func(s Settings) int { return s.Shot }, 70},
		{"P 2 300", "K 1", func(s Settings) int { return s.Shot }, 150},
		{"P 3 999", "K 1", func(s Settings) int { return s.IdleMin }, 240},
		{"P 4 1000", "K 1", func(s Settings) int { return s.Zone }, 840},
		{"P 4 -1000", "K 1", func(s Settings) int { return s.Zone }, -720},
		{"P 4 67", "K 1", func(s Settings) int { return s.Zone }, 60}, // whole quarter hours
		{"P 0 935", "K", func(s Settings) int { return s.Temp }, 935},
		{"P 5 2", "K", func(s Settings) int { return s.DST }, 2},
		{"P 5 3", "X 2", func(s Settings) int { return s.DST }, 0},
		{"P 6 1", "X 2", func(s Settings) int { return s.Temp }, 920},
	}
	for _, c := range cases {
		t.Run(c.line, func(t *testing.T) {
			r := NewRig(t)
			r.Run(100 * time.Millisecond)
			if got := r.Raw(c.line); len(got) != 1 || got[0] != c.reply {
				t.Errorf("reply %q, want %q", got, c.reply)
			}
			if got := c.field(r.Settings()); got != c.stored {
				t.Errorf("stored %d, want %d", got, c.stored)
			}
		})
	}
}

// Settings survive a power cut; "defaults" restores them but keeps the zone.
func TestSettingsPersistAndReset(t *testing.T) {
	r := NewRig(t)
	for _, cmd := range []string{"set temp 93.5", "set dose 9.5", "set shot 110", "set idle 45", "zone +01:00 eu", "sched 2 MTW---- 06:00 07:30"} {
		r.Console(cmd)
	}
	want := Settings{Temp: 935, Dose: 95, Shot: 110, IdleMin: 45, Zone: 60, DST: 1}
	want.Slots[1] = [3]int{0x07, 360, 450}
	r.PowerCycle()
	if got := r.Settings(); got != want {
		t.Errorf("after power cycle %+v, want %+v", got, want)
	}
	r.Console("defaults")
	if got := r.Settings(); got != (Settings{Temp: 920, Dose: 90, Shot: 100, IdleMin: 30, Zone: 60, DST: 1}) {
		t.Errorf("after defaults %+v", got)
	}
}

// Corrupt settings in EEPROM fall back to the factory ones, and the
// machine still makes drinks.
func TestCorruptSettingsFallBack(t *testing.T) {
	r := NewRig(t)
	r.Console("set temp 94")
	r.CorruptEEPROM(EEPROMPrefs, 40)
	r.PowerCycle()
	if got := r.Settings(); got.Temp != 920 || got.Dose != 90 {
		t.Errorf("settings after corruption %+v", got)
	}
	r.Brew(2)
	within(t, "volume", r.Cup().ML, 60, 1.5)
}

// The warm-up schedule has four slots; bad ones are refused.
func TestScheduleSlots(t *testing.T) {
	r := NewRig(t)
	r.Run(100 * time.Millisecond)
	for _, c := range []struct{ line, reply string }{
		{"S 1 31 405 540", "K"},
		{"S 4 127 0 1440", "K"},
		{"S 2 0 0 0", "K"},
		{"S 5 31 405 540", "X 2"},
		{"S 0 31 405 540", "X 2"},
		{"S 1 31 540 405", "X 2"},
		{"S 1 128 405 540", "X 2"},
		{"S 1 31 405 1441", "X 2"},
	} {
		if got := r.Raw(c.line); len(got) != 1 || got[0] != c.reply {
			t.Errorf("%s: %q, want %q", c.line, got, c.reply)
		}
	}
	s := r.Settings().Slots
	if s != [4][3]int{{31, 405, 540}, {0, 0, 0}, {0, 0, 0}, {127, 0, 1440}} {
		t.Errorf("slots %v", s)
	}
	if got := r.Console("sched"); !strings.Contains(got, "sched 1 MTWTF-- 06:45-09:00") || !strings.Contains(got, "sched 4 MTWTFSS 00:00-24:00") {
		t.Errorf("sched listing %q", got)
	}
}
