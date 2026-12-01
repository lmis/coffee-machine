package human

import (
	"github.com/lmis/coffee-machine/controller"
	"strings"
	"testing"
)

func TestEncode(t *testing.T) {
	cases := map[string]string{
		"status":                       "s",
		"STATS":                        "t",
		"log":                          "l",
		"prefs":                        "p",
		"sched":                        "p",
		"set temp 93.5":                "P 0 935",
		"set dose 9":                   "P 1 90",
		"set shot 110%":                "P 2 110",
		"set idle 0":                   "P 3 0",
		"sched 2 weekdays 06:45 09:00": "S 2 31 405 540",
		"sched 3 M-W-F-- 07:00 07:30":  "S 3 21 420 450",
		"sched 1 off":                  "S 1 0 0 0",
		"time wed 10:15":               "c 14158695 1",
		"time 2026-12-02 10:15":        "c 14158695 1",
		"zone +01:00 eu":               "P 4 60\nP 5 1",
		"zone -05:00 us":               "P 4 -300\nP 5 2",
		"time":                         "c",
		"brew hot water":               "b 5",
		"brew lungo":                   "b 3",
		"cancel":                       "x",
		"on":                           "o 1",
		"off":                          "o 0",
		"defaults":                     "D",
		"clear stats":                  "Z 0",
		"clear log":                    "Z 1",
		"stream off":                   "v 0",
		"!P 0 920":                     "P 0 920",
	}
	for in, want := range cases {
		got, _, err := Encode(in)
		if err != nil || got != want {
			t.Errorf("Encode(%q) = %q, %v; want %q", in, got, err, want)
		}
	}
	for _, bad := range []string{"brew mocha", "set temp warm", "sched 5 daily 07:00 08:00", "sched 1 daily 09:00 08:00", "time xyz 07:00", "frobnicate"} {
		if _, _, err := Encode(bad); err == nil {
			t.Errorf("Encode(%q) accepted", bad)
		}
	}
	if wire, local, _ := Encode("help"); wire != "" || !strings.Contains(local, "brew") {
		t.Errorf("help: %q %q", wire, local)
	}
}

func TestDecode(t *testing.T) {
	cases := map[string]string{
		"K":                                      "ok",
		"K 1":                                    "ok, clamped to limits",
		"X 3":                                    "error: no clock fitted",
		"E 173100 6 1 602":                       "[173.1 s] Doppio ready, 60.2 ml",
		"E 0 1 1 0":                              "[0.0 s] boot: watchdog",
		"P 935 95 120 45 60 1":                   "temp 93.5 C | dose 9.5 g | shot 120% | idle 45 min | zone UTC+01:00 EU",
		"PS 1 31 405 540":                        "sched 1 MTWTF-- 06:45-09:00",
		"PS 2 0 0 0":                             "sched 2 off",
		"C 3555 14158695 60 1 0":                 "Wed 2026-12-02 11:15 · UTC+01:00 EU",
		"C 65535 0 0 0 0":                        "no clock",
		"C 0 13911780 60 1 1":                    "Sun 2026-06-14 01:00 (summer time)",
		"L 3 2 420 7 7":                          "#3 boot 2 Mon 07:00 abort: no flow",
		"TD 1 2 0 0 0 0":                         "drinks 3 | Espresso 1 | Doppio 2",
		"TF 0 0 0 1 0 0 0 0 0 0":                 "faults | no cup 1",
		"S 1 0 0 1 4 921 920 90 1 0 0 0 3495 12": "mode brewing Doppio: extract",
		"T 2 1 4 4 1200 360 300 100 240 260 1000 3680": "shots 4 | extraction min/avg/max 24.0/25.0/26.0 s | brew temp avg 92.0 C",
	}
	for in, want := range cases {
		if got := Line(in); !strings.Contains(got, want) {
			t.Errorf("Line(%q) = %q, want it to contain %q", in, got, want)
		}
	}
	// A data block's trailing ok is dropped; a bare ok is kept.
	if got := Decode("C 420 14155620 0 0 0\nK\n"); got != "Mon 2026-11-30 07:00 · UTC+00:00\n" {
		t.Errorf("Decode = %q", got)
	}
	var s Stream
	if got := s.Feed("E 0 1 0 0\nE 10"); got != "[0.0 s] boot: power on\n" {
		t.Errorf("partial feed = %q", got)
	}
	if got := s.Feed("0 9 0 0\n"); !strings.Contains(got, "brewer emptied") {
		t.Errorf("continued feed = %q", got)
	}
}

// Negative numbers must survive the device's number formatting.
func TestNegativeZoneDecodes(t *testing.T) {
	if got := Line("P 920 90 100 30 -300 2"); !strings.Contains(got, "zone UTC-05:00 US") {
		t.Errorf("got %q", got)
	}
}

func TestRecipeCommands(t *testing.T) {
	cases := map[string]string{
		"recipes":                  "r",
		"recipe 3 name Cortado":    "N 2 Cortado",
		"recipe 3 name Flat White": "N 2 Flat White",
		"recipe 3 pucks 2":         "W 2 0 2",
		"recipe 3 shot 40":         "W 2 1 400",
		"recipe 3 water 0":         "W 2 2 0",
		"recipe 3 dose 9.5":        "W 2 3 95",
		"recipe 3 dose default":    "W 2 3 0",
		"recipe 3 temp 93":         "W 2 4 930",
		"recipe 6 reset":           "F 5",
		"brew 2":                   "b 1",
	}
	for in, want := range cases {
		got, _, err := Encode(in)
		if err != nil || got != want {
			t.Errorf("Encode(%q) = %q, %v; want %q", in, got, err, want)
		}
	}
	for _, bad := range []string{"recipe 7 pucks 1", "recipe 1 name Thirteen chars", "recipe 1 foam 3"} {
		if _, _, err := Encode(bad); err == nil {
			t.Errorf("Encode(%q) accepted", bad)
		}
	}
	// Names learnt from the machine are used for brewing and in events.
	if got := Line("R 2 2 400 0 0 0 Cortado"); got != "3 Cortado: 2 pucks × 40 ml · dose default · temp default" {
		t.Errorf("recipe line %q", got)
	}
	if wire, _, _ := Encode("brew cortado"); wire != "b 2" {
		t.Errorf("brew by new name: %q", wire)
	}
	if got := Line("E 1000 2 2 0"); !strings.Contains(got, "order Cortado") {
		t.Errorf("event %q", got)
	}
	names = controller.DefaultNames // leave the package as other tests expect
}
