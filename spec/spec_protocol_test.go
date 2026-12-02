package spec

import (
	"fmt"
	"reflect"
	"strings"
	"testing"
	"time"
)

// Malformed or unknown lines get an error reply and change nothing.
func TestProtocolErrors(t *testing.T) {
	r := NewRig(t)
	before := r.Settings()
	for _, c := range []struct{ line, reply string }{
		{"q", "X 1"},
		{"?", "X 1"},
		{"b", "X 2"},
		{"b 6", "X 2"},
		{"b -1", "X 2"},
		{"b x", "X 2"},
		{"b 1 2", "X 2"},
		{"P 1", "X 2"},
		{"P 0 abc", "X 2"},
		{"P 0 9 9 9 9", "X 2"},
		{"o", "X 2"},
		{"Z", "X 2"},
		{"F 6", "X 2"},
		{"W 0 1", "X 2"},
		{"c -5", "X 2"},
		{"c 100 2", "X 2"},
	} {
		if got := r.Raw(c.line); !reflect.DeepEqual(got, []string{c.reply}) {
			t.Errorf("%q: %q, want %q", c.line, got, c.reply)
		}
	}
	if r.Settings() != before || r.Busy() {
		t.Error("an erroneous line changed something")
	}
	if got := r.Raw(""); got != nil {
		t.Errorf("empty line answered %q", got)
	}
}

// "b" orders like a button press (slots 0-5); "x" cancels; "x" while idle
// does nothing.
func TestProtocolOrderAndCancel(t *testing.T) {
	r := NewRig(t)
	if got := r.Raw("x"); !reflect.DeepEqual(got, []string{"K"}) || r.Lights().Standby {
		t.Errorf("x while idle: %q, standby %v", got, r.Lights().Standby)
	}
	mark := r.Mark()
	// Protocol slots count from 0: "b 2" is the third button.
	if got := r.Raw("b 2"); !reflect.DeepEqual(got, []string{"K"}) {
		t.Fatalf("b 2: %q", got)
	}
	r.Run(time.Second)
	if o := find(r.EventsSince(mark), EvOrder); len(o) != 1 || o[0].A != 2 {
		t.Fatalf("orders %v", o)
	}
	r.Raw("x")
	r.MustRunUntil(time.Minute, "cleanup", func() bool { return !r.Busy() })
	if a := find(r.EventsSince(mark), EvAbort); len(a) != 1 || a[0].A != FaultCancelled {
		t.Errorf("aborts %v", a)
	}
}

// "o" switches standby, reporting the console as the reason.
func TestProtocolPower(t *testing.T) {
	r := NewRig(t)
	mark := r.Mark()
	r.Raw("o 0")
	r.Run(100 * time.Millisecond)
	if !r.Lights().Standby {
		t.Fatal("o 0 did not switch to standby")
	}
	r.Raw("o 1")
	r.Run(100 * time.Millisecond)
	evs := r.EventsSince(mark)
	if !reflect.DeepEqual(codes(evs), []int{EvStandby, EvWake}) || evs[0].A != ReasonConsole || evs[1].A != ReasonConsole {
		t.Errorf("events %v", evs)
	}
}

// Events stream by default; "v 0" stops them (they are not replayed
// later), "v 1" resumes.
func TestProtocolEventStream(t *testing.T) {
	r := NewRig(t)
	r.Raw("v 0")
	mark := r.Mark()
	r.Press(1)
	r.Run(10 * time.Second)
	if evs := r.EventsSince(mark); len(evs) != 0 {
		t.Errorf("streamed while off: %v", evs)
	}
	r.Raw("v 1")
	r.MustRunUntil(5*time.Minute, "done", func() bool { return len(find(r.EventsSince(mark), EvDone)) > 0 })
	evs := r.EventsSince(mark)
	if len(find(evs, EvOrder)) != 0 || len(find(evs, EvShot)) != 1 {
		t.Errorf("after resuming %v", evs)
	}
}

// The status line during a drink.
func TestProtocolStatusWhileBrewing(t *testing.T) {
	r := NewRig(t)
	r.Press(2)
	r.MustRunUntil(5*time.Minute, "pouring", func() bool { return r.Cup().ML > 5 })
	s := r.Status()
	if s.Mode != ModeBrewing || s.Recipe != 1 || s.Op != OpExtract || !s.Cup || s.Setpoint != 920 || s.BrewerPos < 88 {
		t.Errorf("status %+v", s)
	}
	if s.Temp < 900 || s.Temp > 940 {
		t.Errorf("temp %d", s.Temp)
	}
	if s.UptimeS < 100 || s.UptimeS > 130 {
		t.Errorf("uptime %d s", s.UptimeS)
	}
}

// "c" reads the clock; "c utc" and "c local 1" set it.
func TestProtocolClock(t *testing.T) {
	r := NewRig(t)
	utc := minutesSince2000(Epoch)
	if got := r.Raw("c"); !reflect.DeepEqual(got, []string{fmt.Sprintf("C 420 %d 0 0 0", utc), "K"}) {
		t.Errorf("c: %q", got)
	}
	r.Raw("P 4 60")
	r.Raw("P 5 1")
	r.Run(2 * time.Second)
	if got := r.Raw("c"); !reflect.DeepEqual(got, []string{fmt.Sprintf("C 480 %d 60 1 0", utc), "K"}) {
		t.Errorf("c in CET: %q", got)
	}
	summer := minutesSince2000(time.Date(2026, 7, 1, 10, 0, 0, 0, time.UTC))
	if got := r.Raw(fmt.Sprintf("c %d", summer)); !reflect.DeepEqual(got, []string{fmt.Sprintf("C %d %d 60 1 1", 2*1440+12*60, summer), "K"}) {
		t.Errorf("c summer: %q", got)
	}
	local := minutesSince2000(time.Date(2026, 7, 1, 8, 30, 0, 0, time.UTC)) // 08:30 local
	r.Raw(fmt.Sprintf("c %d 1", local))
	if want := time.Date(2026, 7, 1, 6, 30, 0, 0, time.UTC); !r.Clock().Equal(want) {
		t.Errorf("local 08:30 CEST stored as %v, want %v", r.Clock(), want)
	}
}

// Negative numbers are printed without a gap ("-300").
func TestProtocolNegativeNumbers(t *testing.T) {
	r := NewRig(t)
	r.Raw("P 4 -300")
	d := expectOK(t, r.Raw("p"))
	if !strings.HasSuffix(d[0], " -300 0") {
		t.Errorf("settings line %q", d[0])
	}
}

// Each reply's shape: data lines, then "K".
func TestProtocolReplyShapes(t *testing.T) {
	r := NewRig(t)
	for _, c := range []struct {
		line string
		tags []string
	}{
		{"s", []string{"S", "K"}},
		{"t", []string{"T", "TD", "TF", "K"}},
		{"p", []string{"P", "PS", "PS", "PS", "PS", "K"}},
		{"r", []string{"R", "R", "R", "R", "R", "R", "K"}},
		{"l", []string{"L", "K"}},
		{"c", []string{"C", "K"}},
		{"v 1", []string{"K"}},
		{"Z 1", []string{"K"}},
	} {
		got := r.Raw(c.line)
		var tags []string
		for _, l := range got {
			tags = append(tags, strings.Fields(l)[0])
		}
		if !reflect.DeepEqual(tags, c.tags) {
			t.Errorf("%q answered %q", c.line, got)
		}
	}
}
