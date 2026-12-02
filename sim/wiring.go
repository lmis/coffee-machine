package sim

import (
	"bytes"
	"math"

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/board/human"
	"github.com/lmis/coffee-machine/controller"
)

// Wiring presents the simulated machine as raw electrical signals, the
// way an Arduino Uno would see them: 10-bit ADC readings scaled to 16 bits,
// resistor ladders, active-low switches, flow meter pulses, a DS3231
// real-time clock and a watchdog. It lets the complete firmware
// (board.Firmware) run against the simulation.
type Wiring struct {
	M *Machine

	outs      [board.NumOutputs]bool
	LEDs      uint8
	ShootThru int    // times both H-bridge inputs were high together
	LastKick  uint32 // bench time of the last watchdog kick
	now       *uint32
}

func adc10(v float64) uint16 {
	v = math.Max(0, math.Min(1, v))
	return uint16(math.Round(v*1023)) << 6
}

func ntcFraction(c float64) float64 {
	r := 100000 * math.Exp(3950*(1/(c+273.15)-1/298.15))
	return r / (r + 4700)
}

func ladder(r float64) float64 {
	if r < 0 {
		return 1
	}
	return r / (r + 10000)
}

func parallel(a, b float64) float64 { return a * b / (a + b) }

func (w *Wiring) Analog(ch board.Analog) uint16 {
	m := w.M
	switch ch {
	case board.AnalogBoilerTemp:
		if m.Faults.SensorOpen {
			return 65535
		}
		return adc10(ntcFraction(m.SensorTemp))
	case board.AnalogBrewerPos:
		return adc10(m.BrewerPos / 100)
	case board.AnalogButtons:
		return adc10(ladder(board.ButtonResistor(m.Held())))
	case board.AnalogSupplies:
		beans, full := m.Hopper < BeansLowAt, m.BinPucks >= BinCapacity
		switch {
		case beans && full:
			return adc10(ladder(parallel(board.SupplyBeansOhms, board.SupplyBinOhms)))
		case beans:
			return adc10(ladder(board.SupplyBeansOhms))
		case full:
			return adc10(ladder(board.SupplyBinOhms))
		}
		return adc10(1)
	}
	return 0
}

func (w *Wiring) Read(p board.Input) bool {
	m := w.M
	switch p {
	case board.InFlowMeter:
		half := int64(m.FlowMeterMl * board.FlowPulsesPerLitre / 1000 * 2)
		return half%2 == 1
	case board.InCup:
		return !m.CupPresent
	case board.InWaterLow:
		return !(m.Tank < TankLowAt)
	}
	return true
}

func (w *Wiring) Write(p board.Output, high bool) {
	w.outs[p] = high
	if w.outs[board.OutMotorUp] && w.outs[board.OutMotorDown] {
		w.ShootThru++
	}
}

func (w *Wiring) ShiftOut(b uint8) { w.LEDs = b }

func (w *Wiring) Clock() (uint32, bool) {
	if w.M.NoRTC {
		return 0, false
	}
	return w.M.UTC(), true
}

func (w *Wiring) SetClock(utc uint32) bool {
	if w.M.NoRTC {
		return false
	}
	w.M.SetUTC(utc)
	return true
}

func (w *Wiring) Kick() { w.LastKick = *w.now }

// Commands reconstructs what the output pins are driving.
func (w *Wiring) Commands() controller.Commands {
	c := controller.Commands{
		Heater:    w.outs[board.OutHeater],
		Grinder:   w.outs[board.OutGrinder],
		Pump:      w.outs[board.OutPump],
		BrewValve: w.outs[board.OutValve],
	}
	switch {
	case w.outs[board.OutMotorUp] && !w.outs[board.OutMotorDown]:
		c.BrewerMotor = 1
	case w.outs[board.OutMotorDown] && !w.outs[board.OutMotorUp]:
		c.BrewerMotor = -1
	}
	return c
}

// EEPROM simulates the ATmega328P's 1 KB EEPROM, counting writes.
type EEPROM struct {
	B      [1024]byte
	Writes int
}

// NewEEPROM returns an erased EEPROM (all 0xff).
func NewEEPROM() *EEPROM {
	e := &EEPROM{}
	for i := range e.B {
		e.B[i] = 0xff
	}
	return e
}

func (e *EEPROM) Load(a uint16) byte     { return e.B[a] }
func (e *EEPROM) Store(a uint16, b byte) { e.B[a] = b; e.Writes++ }

// Bench runs the real firmware against the simulated machine at 1 ms
// resolution, like an Arduino sitting on a test bench. Its EEPROM and
// physical machine survive reboots; the firmware's RAM does not.
type Bench struct {
	M      *Machine
	W      *Wiring
	E      *EEPROM
	FW     *board.Firmware
	Serial bytes.Buffer // everything the firmware printed
	Now    uint32       // ms since the bench started

	// Hung simulates a crashed firmware (a panic on AVR disables interrupts
	// and sleeps forever): Poll is no longer called, outputs stay frozen,
	// and only the watchdog can recover.
	Hung bool
	// NoWatchdog removes the watchdog, to show what would happen without it.
	NoWatchdog bool

	Reboots int
	bootAt  uint32

	// Observer is called after every step, e.g. to check invariants.
	Observer func(b *Bench)
}

// NewBench builds a cold machine wired to freshly booted firmware.
func NewBench() *Bench { return NewBenchAt(0) }

// NewBenchAt is NewBench with the real-time clock reading minute-of-week
// clock of the reference week (UTC) at power-on.
func NewBenchAt(clock uint16) *Bench {
	b := &Bench{M: New(), E: NewEEPROM()}
	b.M.UTCStart = RefMonday + uint32(clock)
	b.W = &Wiring{M: b.M, now: &b.Now}
	b.boot(controller.BootPowerOn)
	return b
}

func (b *Bench) boot(r controller.BootReason) {
	b.Hung = false
	b.bootAt = b.Now
	b.W.LastKick = b.Now
	b.FW = &board.Firmware{}
	b.FW.Init(b.W, b.E, &b.Serial, r)
}

// PowerCycle switches the machine off and on again. The boiler keeps its
// heat; RAM is lost; EEPROM is kept.
func (b *Bench) PowerCycle() {
	b.Reboots++
	b.boot(controller.BootPowerOn)
}

// Raw sends a protocol line to the serial port and returns the raw reply.
func (b *Bench) Raw(line string) string {
	start := b.Serial.Len()
	for i := 0; i < len(line); i++ {
		b.FW.Input(line[i])
	}
	b.FW.Input('\n')
	return string(b.Serial.Bytes()[start:])
}

// Type sends a readable command, translated by package human, and returns
// the readable reply, as a person at a terminal would see it.
func (b *Bench) Type(cmd string) string {
	wire, local, err := human.Encode(cmd)
	if err != nil {
		return "error: " + err.Error() + "\n"
	}
	if wire == "" {
		return local + "\n"
	}
	return human.Decode(b.Raw(wire))
}

// Text is everything the firmware printed, translated to readable text.
func (b *Bench) Text() string { return human.Decode(b.Serial.String()) }

// Step advances 1 ms.
func (b *Bench) Step() {
	if !b.Hung {
		b.FW.Poll(b.Now - b.bootAt)
	}
	if !b.NoWatchdog && b.Now-b.W.LastKick > board.WatchdogMs {
		b.Reboots++
		b.boot(controller.BootWatchdog)
	}
	cmd := b.W.Commands()
	b.M.Step(0.001, &cmd)
	b.Now++
	if b.Observer != nil {
		b.Observer(b)
	}
}

// Run advances ms milliseconds.
func (b *Bench) Run(ms uint32) {
	for end := b.Now + ms; b.Now < end; {
		b.Step()
	}
}

// RunUntil steps until cond holds or maxMs passes.
func (b *Bench) RunUntil(maxMs uint32, cond func(b *Bench) bool) bool {
	for end := b.Now + maxMs; b.Now < end; {
		b.Step()
		if cond(b) {
			return true
		}
	}
	return false
}

// Idle reports whether the controller is waiting for an order.
func Idle(b *Bench) bool { return b.FW.Ctrl.Mode() == controller.ModeIdle }

// Busy reports whether the controller is making a drink or cleaning up.
func Busy(b *Bench) bool { return !Idle(b) }
