package spec

import (
	"strings"
	"testing"
	"time"
)

// The readable console: what a person typing at a terminal sees. Key
// content is locked; exact wording is in the console golden.
func TestConsole(t *testing.T) {
	r := NewRig(t)
	r.Brew(2)
	cases := []struct {
		cmd  string
		want []string
	}{
		{"help", []string{"status", "stats", "set temp", "sched", "time", "zone", "brew", "recipe", "cancel"}},
		{"status", []string{"mode idle", "boiler", "set 92.0", "brewer 80%", "cup yes", "clock Mon 07:0"}},
		{"stats", []string{"drinks 1", "Doppio 1", "shots 2", "pucks 2", "boots 1", "faults none"}},
		{"log", []string{"#0 boot 1 Mon 07:00 boot: power on"}},
		{"prefs", []string{"temp 92.0 C", "dose 9.0 g", "shot 100%", "idle 30 min", "zone UTC+00:00", "sched 1 off"}},
		{"recipes", []string{"1 Espresso: 1 puck × 30 ml", "2 Doppio: 2 pucks × 30 ml", "5 Americano: 2 pucks × 30 ml · 120 ml hot water", "6 Hot water: 200 ml hot water"}},
		{"time", []string{"Mon 2026-11-30 07:0", "UTC+00:00"}},
		{"set temp 93", []string{"ok"}},
		{"set temp 150", []string{"ok, clamped to limits"}},
		{"set temp hot", []string{"error"}},
		{"brew mocha", []string{"error", "unknown drink"}},
		{"frobnicate", []string{"error", "unknown command"}},
		{"sched 9 daily 07:00 08:00", []string{"error"}},
		{"recipe 7 pucks 1", []string{"error"}},
		{"!q", []string{"error: unknown command"}},
		{"!P 0 abc", []string{"error: bad arguments"}},
		{"off", []string{"ok"}},
		{"on", []string{"ok"}},
	}
	for _, c := range cases {
		got := r.Console(c.cmd)
		for _, w := range c.want {
			if !strings.Contains(got, w) {
				t.Errorf("%q: missing %q in\n%s", c.cmd, w, got)
			}
		}
	}
}

// Events read as sentences in the transcript.
func TestConsoleTranscript(t *testing.T) {
	r := NewRig(t)
	r.Brew(2)
	r.RemoveCup()
	r.Press(1)
	r.MustRunUntil(5*time.Minute, "abort", func() bool { return r.Status().Fault == FaultNoCup })
	r.MustRunUntil(time.Minute, "cleanup", func() bool { return !r.Busy() })
	got := r.Transcript()
	for _, w := range []string{
		"[0.0 s] boot: power on",
		"order Doppio",
		"heat 92.0",
		"grind 9.0",
		"tamp",
		"extract 30.0",
		"shot pulled in 25.",
		"eject",
		"Doppio ready, 60.",
		"order Espresso",
		"abort: no cup",
		"brewer emptied and parked",
	} {
		if !strings.Contains(got, w) {
			t.Errorf("transcript missing %q", w)
		}
	}
}
