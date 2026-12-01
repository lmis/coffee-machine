package human

import (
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
		"time wed 10:15":               "c 3495",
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
		"E 173100 6 1 602":                       "[173.1 s] doppio ready, 60.2 ml",
		"E 0 1 1 0":                              "[0.0 s] boot: watchdog",
		"P 935 95 120 45":                        "temp 93.5 C | dose 9.5 g | shot 120% | idle 45 min",
		"PS 1 31 405 540":                        "sched 1 MTWTF-- 06:45-09:00",
		"PS 2 0 0 0":                             "sched 2 off",
		"C 3495":                                 "Wed 10:15",
		"C 65535":                                "--- --:--",
		"L 3 2 420 7 7":                          "#3 boot 2 Mon 07:00 abort: no flow",
		"TD 1 2 0 0 0 0":                         "drinks 3 | espresso 1 | doppio 2",
		"TF 0 0 0 1 0 0 0 0 0 0":                 "faults | no cup 1",
		"S 1 0 0 1 4 921 920 90 1 0 0 0 3495 12": "mode brewing doppio: extract",
		"T 2 1 4 4 1200 360 300 100 240 260 1000 3680": "shots 4 | extraction min/avg/max 24.0/25.0/26.0 s | brew temp avg 92.0 C",
	}
	for in, want := range cases {
		if got := Line(in); !strings.Contains(got, want) {
			t.Errorf("Line(%q) = %q, want it to contain %q", in, got, want)
		}
	}
	// A data block's trailing ok is dropped; a bare ok is kept.
	if got := Decode("C 420\nK\n"); got != "Mon 07:00\n" {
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
