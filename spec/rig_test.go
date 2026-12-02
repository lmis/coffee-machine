// Package spec is the behaviour specification of the coffee machine: an
// integration suite that pins down what the machine does, observed only at
// its edges, so the implementation behind it can be refactored, rewritten
// or replaced while the suite keeps passing.
//
// The tests speak one small vocabulary (press a button, pull the cup, tap
// "Settings", read the cup, read the pins, send a protocol line) defined by
// Rig in this file. This is the ONLY file that knows how the current
// implementation is put together. To test a rewrite, reimplement Rig on top
// of it; leave the *_test.go files beside it alone.
//
// What is locked in:
//   - physics-level outcomes: what ends up in the cup, temperatures, spills,
//     supplies, the grounds bin, safety interlocks seen on the output pins
//   - the front-panel lights and buttons (resistor ladder, 74HC595)
//   - the serial protocol between the Uno and the touchscreen (exact)
//   - the readable console (key content)
//   - touchscreen navigation by button label (layout and pixels are free)
//   - persistence across power cuts, the watchdog, the clock and DST
//
// Two layers: semantic tests with tolerances (spec_*_test.go), and golden
// transcripts of canonical sessions (golden_test.go) that fail on any
// change. Regenerate goldens after an intended change with
//
//	go test ./spec -run Golden -update
package spec

import (
	"bytes"
	"fmt"
	"image"
	"image/png"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"testing"
	"time"

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/controller"
	"github.com/lmis/coffee-machine/sim"
)

// Epoch is the machine's power-on time in every test unless set otherwise:
// Monday 2026-11-30 07:00 UTC, zone UTC.
var Epoch = time.Date(2026, 11, 30, 7, 0, 0, 0, time.UTC)

// Rig is one coffee machine on a test bench: the Uno firmware, the
// touchscreen board wired to its serial port, and the simulated physical
// machine around them.
type Rig struct {
	t *testing.T
	b *sim.Bench
	p *sim.Panel

	serialPos int     // bytes of serial output already parsed
	events    []Event // every event streamed since the bench started
	boots     int     // boots seen in the event stream
	lastSync  uint32
}

// NewRig powers on a cold machine with full supplies, a cup in place and
// factory settings, at Epoch, and lets it settle.
func NewRig(t *testing.T) *Rig {
	t.Helper()
	b := sim.NewBenchAt(7 * 60)
	r := &Rig{t: t, b: b, p: sim.NewPanel(b)}
	r.collect()
	r.Run(settle)
	return r
}

// settle is how long the rig lets a freshly powered machine run before a
// test acts: what the firmware reports in its very first tick (zero
// readings, a boot not yet logged) is deliberately not part of the spec.
const settle = 100 * time.Millisecond

// ---- time ----

// Run advances time by d, in 1 ms steps. The touchscreen exchanges serial
// traffic every 10 ms, as on the real board.
func (r *Rig) Run(d time.Duration) {
	for end := r.b.Now + uint32(d.Milliseconds()); r.b.Now < end; {
		r.step()
	}
}

// RunUntil advances time until cond holds or max passes; it reports
// whether cond became true. cond is checked every 10 ms.
func (r *Rig) RunUntil(max time.Duration, cond func() bool) bool {
	for end := r.b.Now + uint32(max.Milliseconds()); r.b.Now < end; {
		r.step()
		if r.b.Now%10 == 0 && cond() {
			return true
		}
	}
	return false
}

// MustRunUntil is RunUntil that fails the test with what when it times out.
func (r *Rig) MustRunUntil(max time.Duration, what string, cond func() bool) {
	r.t.Helper()
	if !r.RunUntil(max, cond) {
		r.t.Fatalf("timed out after %v waiting for %s", max, what)
	}
}

func (r *Rig) step() {
	r.b.Step()
	if r.b.Now-r.lastSync >= 10 {
		r.lastSync = r.b.Now
		r.p.Sync()
		r.collect()
	}
}

// Elapsed is the time since the bench was switched on.
func (r *Rig) Elapsed() time.Duration { return time.Duration(r.b.Now) * time.Millisecond }

// ---- the front panel ----

// Press pushes hard button slot (1-6) for 100 ms.
func (r *Rig) Press(slot int) {
	r.t.Helper()
	if slot < 1 || slot > 6 {
		r.t.Fatalf("no button %d", slot)
	}
	r.b.M.Press(controller.RecipeButton(controller.RecipeID(slot - 1)))
	r.Run(150 * time.Millisecond)
}

// PressCancel pushes the cancel/power button.
func (r *Rig) PressCancel() {
	r.b.M.Press(controller.BtnCancel)
	r.Run(150 * time.Millisecond)
}

// Lights are the front-panel LEDs.
type Lights struct {
	Ready, Busy, Error, WaterLow, BeansLow, BinFull, NeedCup, Standby bool
}

func (r *Rig) Lights() Lights {
	l := r.b.W.LEDs
	on := func(bit uint8) bool { return l&bit != 0 }
	return Lights{on(board.LedReady), on(board.LedBusy), on(board.LedError), on(board.LedWaterLow),
		on(board.LedBeansLow), on(board.LedBinFull), on(board.LedNeedCup), on(board.LedStandby)}
}

// Busy is the busy light: making a drink or cleaning up.
func (r *Rig) Busy() bool { return r.Lights().Busy }

// ---- the physical world ----

// Cup is what is under the spout.
type Cup struct {
	Present          bool
	ML, Coffee       float64 // ml of liquid, g of coffee brewed into it
	Pucks            int
	MinTemp, MaxTemp float64 // water temperature range that went in
}

func (r *Rig) Cup() Cup {
	m := r.b.M
	return Cup{m.CupPresent, m.Cup.Volume, m.Cup.Coffee, m.Cup.Pucks, m.Cup.MinTemp, m.Cup.MaxTemp}
}

func (r *Rig) RemoveCup()      { r.b.M.CupPresent = false }
func (r *Rig) ReturnCup()      { r.b.M.CupPresent = true }
func (r *Rig) FreshCup()       { r.b.M.PlaceCup() }
func (r *Rig) Boiler() float64 { return r.b.M.BoilerTemp }

// MaxBoiler is the hottest the boiler water has been.
func (r *Rig) MaxBoiler() float64 { return r.b.M.MaxBoilerTemp }

// Spilled is water and grounds that ended up anywhere but cup and bin.
func (r *Rig) Spilled() (waterML, groundsG float64) { return r.b.M.SpilledWater, r.b.M.SpilledGrounds }

func (r *Rig) Tank() float64      { return r.b.M.Tank }
func (r *Rig) Beans() float64     { return r.b.M.Hopper }
func (r *Rig) BinPucks() int      { return r.b.M.BinPucks }
func (r *Rig) SetTank(ml float64) { r.b.M.Tank = ml }
func (r *Rig) SetBeans(g float64) { r.b.M.Hopper = g }
func (r *Rig) SetBin(pucks int)   { r.b.M.BinPucks = pucks }

// Brewer is the brewer piston position, % of travel.
func (r *Rig) Brewer() float64 { return r.b.M.BrewerPos }

// Supply limits of the physical machine.
const (
	TankLowBelowML = sim.TankLowAt
	BeansLowBelowG = sim.BeansLowAt
	BinCapacity    = sim.BinCapacity
)

// Break injects a hardware fault: "pump", "heater", "heater relay",
// "brewer", "thermistor". Fix undoes it.
func (r *Rig) Break(part string) { r.fault(part, true) }
func (r *Rig) Fix(part string)   { r.fault(part, false) }

func (r *Rig) fault(part string, on bool) {
	f := &r.b.M.Faults
	switch part {
	case "pump":
		f.PumpDead = on
	case "heater":
		f.HeaterDead = on
	case "heater relay":
		f.HeaterWelded = on
	case "brewer":
		f.BrewerStuck = on
	case "thermistor":
		f.SensorOpen = on
	default:
		r.t.Fatalf("no part %q", part)
	}
}

// Outputs are the actuator pins.
type Outputs struct {
	Heater, Pump, Valve, Grinder, MotorUp, MotorDown bool
}

func (r *Rig) Outputs() Outputs {
	c := r.b.W.Commands()
	return Outputs{c.Heater, c.Pump, c.BrewValve, c.Grinder, c.BrewerMotor > 0, c.BrewerMotor < 0}
}

// ShootThrough counts moments both H-bridge inputs were driven at once.
func (r *Rig) ShootThrough() int { return r.b.W.ShootThru }

// ---- power, crashes, storage ----

// PowerCycle cuts and restores power: RAM is lost, EEPROM and the
// physical machine (including boiler heat) are kept.
func (r *Rig) PowerCycle() {
	r.b.PowerCycle()
	r.collect()
	r.Run(settle)
}

// Crash freezes the firmware as a panic would: outputs stay as they are.
func (r *Rig) Crash() { r.b.Hung = true }

// RemoveWatchdog takes the hardware watchdog away (to show its purpose).
func (r *Rig) RemoveWatchdog() { r.b.NoWatchdog = true }

// Reboots counts reboots (power cycles and watchdog resets).
func (r *Rig) Reboots() int { return r.b.Reboots }

// EEPROMWrites counts byte writes to EEPROM since power-on.
func (r *Rig) EEPROMWrites() int { return r.b.E.Writes }

// CorruptEEPROM flips every bit of n bytes from addr.
func (r *Rig) CorruptEEPROM(addr, n int) {
	for i := addr; i < addr+n; i++ {
		r.b.E.B[i] ^= 0xff
	}
}

// EEPROM layout regions, for corrupting one kind of record.
const (
	EEPROMPrefs   = 0
	EEPROMRecipes = 448
)

// ---- the clock ----

// SetClock sets the real-time clock (which keeps UTC).
func (r *Rig) SetClock(utc time.Time) { r.b.M.SetUTC(minutesSince2000(utc)) }

// Clock reads the real-time clock.
func (r *Rig) Clock() time.Time {
	return time.Date(2000, 1, 1, 0, 0, 0, 0, time.UTC).Add(time.Duration(r.b.M.UTC()) * time.Minute)
}

// RemoveClock unplugs the clock module and restarts the machine.
func (r *Rig) RemoveClock() {
	r.b.M.NoRTC = true
	r.PowerCycle()
}

func minutesSince2000(t time.Time) uint32 {
	return uint32(t.Sub(time.Date(2000, 1, 1, 0, 0, 0, 0, time.UTC)).Minutes())
}

// ---- serial: protocol and console ----

// Raw sends one protocol line and returns the machine's reply lines.
func (r *Rig) Raw(line string) []string {
	out := strings.TrimRight(r.b.Raw(line), "\n")
	r.collect()
	if out == "" {
		return nil
	}
	return strings.Split(out, "\n")
}

// Console sends a readable command, as typed at a terminal, and returns
// the readable reply.
func (r *Rig) Console(cmd string) string {
	out := r.b.Type(cmd)
	r.collect()
	return out
}

// Transcript is everything the machine has printed, translated to text.
func (r *Rig) Transcript() string { return r.b.Text() }

// Event is one streamed event (protocol "E t code a b").
type Event struct {
	Boot int // 1 for the first power-on, 2 after the next reboot, ...
	T    time.Duration
	Code int
	A, B int
}

func (e Event) String() string {
	return fmt.Sprintf("boot%d %8.1fs %-8s a=%d b=%d", e.Boot, e.T.Seconds(), EventName(e.Code), e.A, e.B)
}

// Events returns every event since the bench was switched on.
func (r *Rig) Events() []Event { return r.events }

// Mark remembers where the event stream is; EventsSince returns what came after.
func (r *Rig) Mark() int                    { return len(r.events) }
func (r *Rig) EventsSince(mark int) []Event { return r.events[mark:] }

func (r *Rig) collect() {
	all := r.b.Serial.Bytes()
	for {
		i := bytes.IndexByte(all[r.serialPos:], '\n')
		if i < 0 {
			return
		}
		line := string(all[r.serialPos : r.serialPos+i])
		r.serialPos += i + 1
		f := strings.Fields(line)
		if len(f) != 5 || f[0] != "E" {
			continue
		}
		n := make([]int, 4)
		for k := range n {
			n[k], _ = strconv.Atoi(f[k+1])
		}
		if n[1] == EvBoot {
			r.boots++
		}
		r.events = append(r.events, Event{r.boots, time.Duration(n[0]) * time.Millisecond, n[1], n[2], n[3]})
	}
}

// ---- the touchscreen ----

// Screen names the touchscreen's current screen: "home", "brewing",
// "settings", "stats", "recipes", "edit", "keyboard".
func (r *Rig) Screen() string { return r.p.U.Screen() }

// Buttons lists the labels of the buttons on the touchscreen now.
func (r *Rig) Buttons() []string { return r.p.U.Labels() }

// Tap taps the touchscreen button labelled label and lets 200 ms pass.
func (r *Rig) Tap(label string) {
	r.t.Helper()
	x, y, ok := r.p.U.Find(label)
	if !ok {
		r.t.Fatalf("no %q button on the %s screen; there is %q", label, r.Screen(), r.Buttons())
	}
	r.p.Tap(x, y)
	r.Run(200 * time.Millisecond)
}

// HasButton reports whether the touchscreen shows a button labelled label.
func (r *Rig) HasButton(label string) bool {
	_, _, ok := r.p.U.Find(label)
	return ok
}

// TypeText types on the touchscreen keyboard, using shift for capitals.
func (r *Rig) TypeText(s string) {
	r.t.Helper()
	for _, c := range s {
		label := string(c)
		if c == ' ' {
			label = "space"
		}
		if !r.HasButton(label) {
			// Toggle shift and look again.
			for _, shift := range []string{"ABC", "abc"} {
				if r.HasButton(shift) {
					r.Tap(shift)
					break
				}
			}
		}
		r.Tap(label)
	}
}

// Snapshot saves the touchscreen as docs/screens/<name>.png (at 2× size)
// when the SCREENSHOTS environment variable names a directory. It only
// produces documentation; it checks nothing.
func (r *Rig) Snapshot(name string) {
	dir := os.Getenv("SCREENSHOTS")
	if dir == "" {
		return
	}
	r.p.Sync()
	src := image.NewRGBA(image.Rect(0, 0, 320, 240))
	r.p.FB.RGBA(src.Pix)
	dst := image.NewRGBA(image.Rect(0, 0, 640, 480))
	for y := 0; y < 480; y++ {
		for x := 0; x < 640; x++ {
			dst.Set(x, y, src.At(x/2, y/2))
		}
	}
	f, err := os.Create(filepath.Join(dir, name+".png"))
	if err != nil {
		r.t.Fatal(err)
	}
	defer f.Close()
	png.Encode(f, dst)
}
