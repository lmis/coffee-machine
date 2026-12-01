// Package human translates between readable console commands and the
// machine's compact serial protocol (see board.Console). It runs wherever
// there is memory to spare: the desktop, the simulator, the web page, the
// touchscreen board. Never on the Uno itself.
package human

import (
	"errors"
	"fmt"
	"strconv"
	"strings"
	"time"

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/controller"
)

// Help lists the readable commands.
const Help = `status | stats | log | prefs | sched
set temp 93.5 | set dose 9.5 | set shot 110 | set idle 30
sched 1 weekdays 06:45 09:00 | sched 1 MTWTF-- 07:00 08:00 | sched 1 off
time | time sync | time 2026-12-01 07:30 | time mon 07:30 (this week)
zone +01:00 eu | zone -05:00 us | zone +09:00 none
brew NAME | brew 1-6
recipes | recipe 3 name Cortado | recipe 3 pucks 2 | recipe 3 shot 40 | recipe 3 water 0
recipe 3 dose 9.5|default | recipe 3 temp 93|default | recipe 3 reset
cancel | on | off | defaults | clear stats | clear log | stream on|off
!<raw protocol line>`

// Encode turns a readable command into a protocol line. If the command is
// answered locally (help), wire is empty and local holds the answer.
func Encode(cmd string) (wire, local string, err error) {
	f := strings.Fields(strings.ToLower(strings.TrimSpace(cmd)))
	if len(f) == 0 {
		return "", "", nil
	}
	if strings.HasPrefix(cmd, "!") {
		return strings.TrimSpace(cmd[1:]), "", nil
	}
	bad := func(usage string) (string, string, error) { return "", "", errors.New("usage: " + usage) }
	switch f[0] {
	case "help", "?":
		return "", Help, nil
	case "status":
		return "s", "", nil
	case "stats":
		return "t", "", nil
	case "log":
		return "l", "", nil
	case "prefs", "settings":
		return "p", "", nil
	case "cancel":
		return "x", "", nil
	case "on":
		return "o 1", "", nil
	case "off":
		return "o 0", "", nil
	case "defaults":
		return "D", "", nil
	case "clear":
		if len(f) == 2 && f[1] == "stats" {
			return "Z 0", "", nil
		}
		if len(f) == 2 && f[1] == "log" {
			return "Z 1", "", nil
		}
		return bad("clear stats | clear log")
	case "stream":
		if len(f) == 2 && (f[1] == "on" || f[1] == "off") {
			return "v " + map[bool]string{true: "1", false: "0"}[f[1] == "on"], "", nil
		}
		return bad("stream on|off")
	case "set":
		if len(f) != 3 {
			return bad("set temp|dose|shot|idle VALUE")
		}
		switch f[1] {
		case "temp", "dose":
			v, err := parseDeci(f[2])
			if err != nil {
				return "", "", err
			}
			field := 0
			if f[1] == "dose" {
				field = 1
			}
			return fmt.Sprintf("P %d %d", field, v), "", nil
		case "shot", "idle":
			v, err := strconv.ParseUint(strings.TrimSuffix(f[2], "%"), 10, 16)
			if err != nil {
				return "", "", fmt.Errorf("bad number %q", f[2])
			}
			field := 2
			if f[1] == "idle" {
				field = 3
			}
			return fmt.Sprintf("P %d %d", field, v), "", nil
		}
		return bad("set temp|dose|shot|idle VALUE")
	case "sched", "schedule":
		if len(f) == 1 {
			return "p", "", nil
		}
		n, err := strconv.Atoi(f[1])
		if err != nil || n < 1 || n > controller.NumSlots {
			return "", "", errors.New("slot must be 1-4")
		}
		if len(f) == 3 && f[2] == "off" {
			return fmt.Sprintf("S %d 0 0 0", n), "", nil
		}
		if len(f) != 5 {
			return bad("sched 1 weekdays 06:45 09:00")
		}
		days, ok := parseDays(f[2])
		from, err1 := parseHHMM(f[3])
		to, err2 := parseHHMM(f[4])
		if !ok || err1 != nil || err2 != nil || from >= to {
			return bad("sched 1 weekdays 06:45 09:00")
		}
		return fmt.Sprintf("S %d %d %d %d", n, days, from, to), "", nil
	case "time", "clock":
		switch {
		case len(f) == 1:
			return "c", "", nil
		case len(f) == 2 && f[1] == "sync":
			return fmt.Sprintf("c %d", UTCNow()), "", nil
		case len(f) != 3:
			return bad("time 2026-12-01 07:30")
		}
		t, err := parseHHMM(f[2])
		if err != nil || t >= controller.MinutesPerDay {
			return bad("time 2026-12-01 07:30")
		}
		var day int32
		if d, ok := parseDay(f[1]); ok {
			// A weekday means that day in the reference week of 2026-11-30.
			day = board.DaysFromCivil(2026, 11, 30) + int32(d)
		} else {
			dt, err := time.Parse("2006-01-02", f[1])
			if err != nil || dt.Year() < 2000 || dt.Year() > 2099 {
				return bad("time 2026-12-01 07:30")
			}
			day = board.DaysFromCivil(int32(dt.Year()), int32(dt.Month()), int32(dt.Day()))
		}
		return fmt.Sprintf("c %d 1", day*controller.MinutesPerDay+int32(t)), "", nil
	case "zone", "timezone":
		if len(f) != 3 {
			return bad("zone +01:00 eu|us|none")
		}
		off, err := parseOffset(f[1])
		rule := map[string]int{"none": board.DSTNone, "eu": board.DSTEU, "us": board.DSTUS}[f[2]]
		if _, known := map[string]bool{"none": true, "eu": true, "us": true}[f[2]]; err != nil || !known {
			return bad("zone +01:00 eu|us|none")
		}
		return fmt.Sprintf("P 4 %d\nP 5 %d", off, rule), "", nil
	case "brew", "make":
		name := strings.Join(f[1:], " ")
		if name == "water" || name == "hotwater" {
			name = "hot water"
		}
		id, ok := findRecipe(name)
		if !ok {
			return "", "", fmt.Errorf("unknown drink %q", name)
		}
		return fmt.Sprintf("b %d", id), "", nil
	case "recipes", "menu":
		return "r", "", nil
	case "recipe":
		return encodeRecipe(cmd, f)
	}
	return "", "", fmt.Errorf("unknown command %q, try help", f[0])
}

// names are the recipe names as last reported by the machine ("R" lines),
// so that events and "brew NAME" use the names the user gave the drinks.
var names = controller.DefaultNames

// SetRecipeName tells the translator a slot's current name.
func SetRecipeName(id int, name string) {
	if id >= 0 && id < len(names) && name != "" {
		names[id] = name
	}
}

// RecipeName is a slot's current name as far as this translator knows.
func RecipeName(id int) string {
	if id < 0 || id >= len(names) {
		return "?"
	}
	return names[id]
}

func findRecipe(name string) (int, bool) {
	if n, err := strconv.Atoi(name); err == nil && n >= 1 && n <= len(names) {
		return n - 1, true
	}
	for i, n := range names {
		if strings.EqualFold(n, name) {
			return i, true
		}
	}
	if id, ok := controller.LookupRecipe(name); ok {
		return int(id), true
	}
	return 0, false
}

func encodeRecipe(cmd string, f []string) (string, string, error) {
	usage := func() (string, string, error) {
		return "", "", errors.New("usage: recipe 1-6 name TEXT | pucks N | shot ML | water ML | dose G|default | temp C|default | reset")
	}
	if len(f) < 3 {
		return usage()
	}
	n, err := strconv.Atoi(f[1])
	if err != nil || n < 1 || n > int(controller.NumRecipes) {
		return usage()
	}
	id := n - 1
	switch f[2] {
	case "reset":
		return fmt.Sprintf("F %d", id), "", nil
	case "name":
		// Keep the user's capitalisation: take the name from the raw text.
		raw := strings.Fields(strings.TrimSpace(cmd))
		if len(raw) < 4 {
			return usage()
		}
		name := strings.Join(raw[3:], " ")
		if len(name) > controller.MaxNameLen {
			return "", "", fmt.Errorf("names are at most %d characters", controller.MaxNameLen)
		}
		for _, r := range name {
			if r < ' ' || r > '~' {
				return "", "", errors.New("names use plain ASCII letters, digits and punctuation")
			}
		}
		return fmt.Sprintf("N %d %s", id, name), "", nil
	}
	if len(f) != 4 {
		return usage()
	}
	field := map[string]int{"pucks": 0, "shot": 1, "water": 2, "dose": 3, "temp": 4}
	fi, ok := field[f[2]]
	if !ok {
		return usage()
	}
	var v int
	switch {
	case f[3] == "default" && (fi == 3 || fi == 4):
		v = 0
	case fi == 0:
		v, err = strconv.Atoi(f[3])
	case fi == 1 || fi == 2:
		v, err = parseDeci(strings.TrimSuffix(f[3], "ml"))
	default:
		v, err = parseDeci(f[3])
	}
	if err != nil || v < 0 {
		return usage()
	}
	return fmt.Sprintf("W %d %d %d", id, fi, v), "", nil
}

// UTCNow is the host's clock in protocol form: UTC minutes since 2000.
func UTCNow() uint32 {
	return uint32(time.Since(time.Date(2000, 1, 1, 0, 0, 0, 0, time.UTC)).Minutes())
}

func parseOffset(s string) (int, error) {
	sign := 1
	switch {
	case strings.HasPrefix(s, "+"):
		s = s[1:]
	case strings.HasPrefix(s, "-"):
		sign, s = -1, s[1:]
	}
	if len(s) == 2 {
		s += ":00"
	}
	m, err := parseHHMM(s)
	if err != nil || m%15 != 0 || m > 14*60 {
		return 0, fmt.Errorf("bad offset %q, use +01:00", s)
	}
	return sign * m, nil
}

// Zone formats a zone offset and DST rule, e.g. "UTC+01:00 EU".
func Zone(off, rule int) string {
	sign := "+"
	if off < 0 {
		sign, off = "-", -off
	}
	r := ""
	switch rule {
	case board.DSTEU:
		r = " EU"
	case board.DSTUS:
		r = " US"
	}
	return fmt.Sprintf("UTC%s%02d:%02d%s", sign, off/60, off%60, r)
}

// ZoneKey formats a zone the way the zone command takes it: "+01:00 eu".
func ZoneKey(off, rule int) string {
	sign := "+"
	if off < 0 {
		sign, off = "-", -off
	}
	r := map[int]string{board.DSTNone: "none", board.DSTEU: "eu", board.DSTUS: "us"}[rule]
	return fmt.Sprintf("%s%02d:%02d %s", sign, off/60, off%60, r)
}

// LocalTime formats UTC minutes as local date and time in a zone.
func LocalTime(utc uint32, off, rule int) string {
	p := controller.Prefs{ZoneOffset: int16(off), DST: uint8(rule)}
	local, dst := board.LocalMinutes(utc, &p)
	days := int32(local / controller.MinutesPerDay)
	y, m, d := board.CivilFromDays(days)
	mins := local % controller.MinutesPerDay
	s := fmt.Sprintf("%s %04d-%02d-%02d %02d:%02d", dayNames[board.Weekday(days)], y, m, d, mins/60, mins%60)
	if dst {
		s += " (summer time)"
	}
	return s
}

func parseDeci(s string) (int, error) {
	v, err := strconv.ParseFloat(s, 64)
	if err != nil || v < 0 || v > 1000 {
		return 0, fmt.Errorf("bad number %q", s)
	}
	return int(v*10 + 0.5), nil
}

func parseHHMM(s string) (int, error) {
	var h, m int
	if len(s) != 5 || s[2] != ':' {
		return 0, fmt.Errorf("bad time %q, use HH:MM", s)
	}
	if _, err := fmt.Sscanf(s, "%d:%d", &h, &m); err != nil || h > 24 || m > 59 || h == 24 && m != 0 {
		return 0, fmt.Errorf("bad time %q", s)
	}
	return h*60 + m, nil
}

var dayNames = []string{"Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"}

func parseDay(s string) (int, bool) {
	for i, d := range dayNames {
		if strings.HasPrefix(s, strings.ToLower(d)) {
			return i, true
		}
	}
	return 0, false
}

func parseDays(s string) (int, bool) {
	switch s {
	case "weekdays":
		return 0x1f, true
	case "weekend":
		return 0x60, true
	case "daily":
		return 0x7f, true
	}
	if len(s) != 7 {
		return 0, false
	}
	m := 0
	for i, c := range s {
		if c != '-' && c != '.' {
			m |= 1 << i
		}
	}
	return m, true
}

// ---- decoding ----

// Clock formats a minute-of-week.
func Clock(m int) string {
	if m < 0 || m >= controller.MinutesPerWeek {
		return "--- --:--"
	}
	return fmt.Sprintf("%s %02d:%02d", dayNames[m/controller.MinutesPerDay], m%controller.MinutesPerDay/60, m%60)
}

// Days formats a weekday bitmask as MTWTFSS with dashes.
func Days(mask int) string {
	const letters = "MTWTFSS"
	var b strings.Builder
	for i := 0; i < 7; i++ {
		if mask&(1<<i) != 0 {
			b.WriteByte(letters[i])
		} else {
			b.WriteByte('-')
		}
	}
	return b.String()
}

func deci(v int) string {
	sign := ""
	if v < 0 {
		sign, v = "-", -v
	}
	return fmt.Sprintf("%s%d.%d", sign, v/10, v%10)
}

func yes(v int) string {
	if v != 0 {
		return "yes"
	}
	return "no"
}

// EventText describes one log event.
func EventText(code controller.EventCode, a uint8, b int16) string {
	switch code {
	case controller.EvBoot:
		return "boot: " + controller.BootReason(a).String()
	case controller.EvOrder:
		return "order " + RecipeName(int(a))
	case controller.EvRefused:
		return "refused: " + controller.Fault(a).String()
	case controller.EvStep:
		if b != 0 {
			return controller.Op(a).String() + " " + deci(int(b))
		}
		return controller.Op(a).String()
	case controller.EvShot:
		return "shot pulled in " + deci(int(b)) + " s"
	case controller.EvDone:
		return RecipeName(int(a)) + " ready, " + deci(int(b)) + " ml"
	case controller.EvAbort:
		return "abort: " + controller.Fault(a).String()
	case controller.EvHalt:
		return "HALT: " + controller.Fault(a).String()
	case controller.EvCleaned:
		return "brewer emptied and parked"
	case controller.EvStandby:
		return "standby (" + controller.Reason(a).String() + ")"
	case controller.EvWake:
		return "wake (" + controller.Reason(a).String() + ")"
	case controller.EvPrefs:
		return "settings changed"
	case controller.EvRecipe:
		return fmt.Sprintf("recipe %d changed", a+1)
	}
	return fmt.Sprintf("event %d", code)
}

// Line translates one protocol line into readable text.
func Line(line string) string {
	if strings.HasPrefix(line, "R ") {
		return recipeLine(line)
	}
	f := strings.Fields(line)
	if len(f) == 0 {
		return ""
	}
	n := make([]int, len(f)-1)
	for i, s := range f[1:] {
		v, err := strconv.Atoi(s)
		if err != nil {
			return line
		}
		n[i] = v
	}
	has := func(k int) bool { return len(n) >= k }
	switch f[0] {
	case "K":
		if has(1) && n[0] == 1 {
			return "ok, clamped to limits"
		}
		return "ok"
	case "X":
		if has(1) {
			switch n[0] {
			case board.ErrUnknown:
				return "error: unknown command"
			case board.ErrArgs:
				return "error: bad arguments"
			case board.ErrNoClock:
				return "error: no clock fitted"
			}
		}
		return "error"
	case "E":
		if has(4) {
			return fmt.Sprintf("[%s s] %s", deci(n[0]/100), EventText(controller.EventCode(n[1]), uint8(n[2]), int16(n[3])))
		}
	case "S":
		if has(14) {
			var b strings.Builder
			fmt.Fprintf(&b, "mode %s", controller.Mode(n[0]))
			if n[1] != 0 {
				b.WriteString(" (standby)")
			}
			if n[3] != 255 {
				fmt.Fprintf(&b, " %s: %s", controller.RecipeID(n[3]), controller.Op(n[4]))
			}
			if n[2] != 0 {
				fmt.Fprintf(&b, ", last fault: %s", controller.Fault(n[2]))
			}
			fmt.Fprintf(&b, "\nboiler %s C, set %s | brewer %d%% | cup %s | water low %s | beans low %s | bin full %s",
				deci(n[5]), deci(n[6]), n[7], yes(n[8]), yes(n[9]), yes(n[10]), yes(n[11]))
			fmt.Fprintf(&b, "\nclock %s | uptime %d s", Clock(n[12]), n[13])
			return b.String()
		}
	case "T":
		if has(12) {
			shots := n[2]
			avg, tavg := 0, 0
			if shots > 0 {
				avg, tavg = n[10]/shots, n[11]/shots
			}
			return fmt.Sprintf("shots %d | extraction min/avg/max %s/%s/%s s | brew temp avg %s C\n"+
				"water %d ml | ground %s g | pucks %d\nheater %d s | pump %d s | boots %d | watchdog resets %d",
				shots, deci(n[8]), deci(avg), deci(n[9]), deci(tavg), n[4]/10, deci(n[5]), n[3], n[6], n[7], n[0], n[1])
		}
	case "TD":
		total := 0
		parts := []string{}
		for id, v := range n {
			total += v
			parts = append(parts, fmt.Sprintf("%s %d", controller.RecipeID(id), v))
		}
		return fmt.Sprintf("drinks %d | %s", total, strings.Join(parts, " | "))
	case "TF":
		parts := []string{}
		for i, v := range n {
			if v > 0 {
				parts = append(parts, fmt.Sprintf("%s %d", controller.Fault(i+1), v))
			}
		}
		if len(parts) == 0 {
			return "faults none"
		}
		return "faults | " + strings.Join(parts, " | ")
	case "L":
		if has(5) {
			return fmt.Sprintf("#%d boot %d %s %s", n[0], n[1], Clock(n[2]), EventText(controller.EventCode(n[3]), uint8(n[4]), 0))
		}
	case "P":
		if has(6) {
			return fmt.Sprintf("temp %s C | dose %s g | shot %d%% | idle %d min | zone %s", deci(n[0]), deci(n[1]), n[2], n[3], Zone(n[4], n[5]))
		}
	case "PS":
		if has(4) {
			if n[1] == 0 {
				return fmt.Sprintf("sched %d off", n[0])
			}
			return fmt.Sprintf("sched %d %s %02d:%02d-%02d:%02d", n[0], Days(n[1]), n[2]/60, n[2]%60, n[3]/60, n[3]%60)
		}
	case "C":
		if has(5) {
			if n[0] == board.NoClock {
				return "no clock"
			}
			return LocalTime(uint32(n[1]), n[2], n[3]) + " · " + Zone(n[2], n[3])
		}
	}
	return line
}

func recipeLine(line string) string {
	f := strings.SplitN(line, " ", 8)
	if len(f) < 8 {
		return line
	}
	var n [6]int
	for i := range n {
		v, err := strconv.Atoi(f[i+1])
		if err != nil {
			return line
		}
		n[i] = v
	}
	id, pucks, shot, water, dose, temp := n[0], n[1], n[2], n[3], n[4], n[5]
	if id < 0 || id >= len(names) {
		return line
	}
	names[id] = f[7]
	var parts []string
	if pucks > 0 {
		p := "puck"
		if pucks > 1 {
			p = "pucks"
		}
		parts = append(parts, fmt.Sprintf("%d %s × %d ml", pucks, p, shot/10))
	}
	if water > 0 {
		parts = append(parts, fmt.Sprintf("%d ml hot water", water/10))
	}
	if pucks > 0 {
		d, t := "default", "default"
		if dose > 0 {
			d = deci(dose) + " g"
		}
		if temp > 0 {
			t = deci(temp) + "°"
		}
		parts = append(parts, "dose "+d, "temp "+t)
	}
	return fmt.Sprintf("%d %s: %s", id+1, f[7], strings.Join(parts, " · "))
}

// Decode translates complete protocol lines. The trailing "ok" of a data
// reply is dropped to keep output readable.
func Decode(raw string) string {
	var out []string
	lines := strings.Split(strings.TrimRight(raw, "\n"), "\n")
	for i, l := range lines {
		if l == "" {
			continue
		}
		if l == "K" && i > 0 && lines[i-1] != "" && !strings.HasPrefix(lines[i-1], "E ") {
			continue // "ok" after a data block
		}
		out = append(out, Line(l))
	}
	if len(out) == 0 {
		return ""
	}
	return strings.Join(out, "\n") + "\n"
}

// Stream decodes a byte stream that may end mid-line.
type Stream struct{ partial string }

// Feed returns the readable text for all complete lines in raw.
func (s *Stream) Feed(raw string) string {
	s.partial += raw
	i := strings.LastIndexByte(s.partial, '\n')
	if i < 0 {
		return ""
	}
	done := s.partial[:i+1]
	s.partial = s.partial[i+1:]
	return Decode(done)
}
