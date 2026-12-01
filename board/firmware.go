package board

import "github.com/lmis/coffee-machine/controller"

// Pins is the raw electrical interface of the board. On the Arduino it is
// implemented with TinyGo's machine package; in tests, by the simulator.
type Pins interface {
	Analog(ch Analog) uint16 // 16-bit ADC reading
	Read(p Input) bool       // raw pin level
	Write(p Output, high bool)
	ShiftOut(b uint8) // panel LEDs via 74HC595

	// Clock reads the real-time clock: UTC minutes since 2000-01-01. ok is
	// false if there is no working clock.
	Clock() (utc uint32, ok bool)
	SetClock(utc uint32) bool

	// Kick resets the hardware watchdog timer. If it is not called for
	// WatchdogMs the chip reboots.
	Kick()
}

// Writer receives console output (the serial port).
type Writer interface {
	WriteByte(c byte) error
}

// Analog channels.
type Analog uint8

const (
	AnalogBoilerTemp Analog = iota // NTC divider
	AnalogBrewerPos                // potentiometer on the brewer
	AnalogButtons                  // resistor ladder
	AnalogSupplies                 // bean-hopper and grounds-bin switches
)

// Digital inputs. Switches use pull-ups and close to ground, so a closed
// switch reads low.
type Input uint8

const (
	InFlowMeter Input = iota // hall sensor pulses
	InCup                    // IR sensor, low = cup present
	InWaterLow               // float switch, low = tank low
)

// Digital outputs, high = on.
type Output uint8

const (
	OutHeater Output = iota
	OutGrinder
	OutPump
	OutValve
	OutMotorUp
	OutMotorDown
	NumOutputs
)

// Timing.
const (
	FlowPulsesPerLitre = 5880
	TickMs             = 10      // controller period
	WatchdogMs         = 500     // hardware watchdog timeout
	ClockEveryMs       = 1000    // how often to read the real-time clock
	StatsEveryMs       = 3600000 // save running-time stats at least hourly
)

// Firmware is the complete main loop of the machine.
type Firmware struct {
	Pins Pins
	Ctrl *controller.Controller
	In   controller.Readings
	Out  controller.Commands

	ctrl    controller.Controller
	store   EEPROM
	stats   StatsStore
	faults  FaultLog
	console Console

	flow      FlowMeter
	last      uint32
	lastClock uint32
	utc       uint32 // last real-time clock reading
	lastSave  uint32
	leds      uint8
	booted    bool
	logSeq    uint32
}

// NewFirmware allocates and boots firmware (for the desktop; the Arduino
// uses Init on a static variable).
func NewFirmware(p Pins, e EEPROM, out Writer, reason controller.BootReason) *Firmware {
	f := &Firmware{}
	f.Init(p, e, out, reason)
	return f
}

// Init boots the firmware in place: every output off, settings and
// counters loaded from EEPROM, boot reason recorded.
func (f *Firmware) Init(p Pins, e EEPROM, out Writer, reason controller.BootReason) {
	*f = Firmware{Pins: p, store: e, flow: FlowMeter{PulsesPerLitre: FlowPulsesPerLitre}}
	f.allOff()
	f.Ctrl = &f.ctrl
	var prefs controller.Prefs
	LoadPrefs(e, &prefs)
	f.ctrl.Init(&controller.DefaultConfig, &prefs)
	LoadRecipes(e, f.ctrl.Recipes())
	f.stats.e = e
	f.stats.Load(f.ctrl.Stats())
	f.faults.Open(e)
	f.console = Console{fw: f, out: out, Stream: true}
	f.ctrl.Boot(reason)
	f.readClock()
}

// readClock reads the real-time clock (UTC) and gives the controller
// local time, with daylight saving applied.
func (f *Firmware) readClock() {
	utc, ok := f.Pins.Clock()
	f.utc, f.In.ClockOK = utc, ok
	if ok {
		local, _ := LocalMinutes(utc, f.ctrl.Prefs())
		f.In.Clock = WeekMinute(local)
	}
}

func (f *Firmware) allOff() {
	for o := OutHeater; o < NumOutputs; o++ {
		f.Pins.Write(o, false)
	}
	f.Pins.ShiftOut(0)
}

// Input feeds one byte received on the serial port to the console.
func (f *Firmware) Input(b byte) { f.console.Input(b) }

// FaultLog gives access to the persisted fault log.
func (f *Firmware) FaultLog() *FaultLog { return &f.faults }

// Poll must be called as often as possible (at least every millisecond)
// with a free-running millisecond clock. It reports whether the
// controller ticked.
func (f *Firmware) Poll(now uint32) bool {
	f.Pins.Kick()
	f.flow.Sample(f.Pins.Read(InFlowMeter))
	if f.booted && now-f.last < TickMs {
		return false
	}
	f.booted = true
	f.last = now

	p := f.Pins
	in := &f.In
	if now-f.lastClock >= ClockEveryMs {
		f.lastClock = now
		f.readClock()
	}
	in.BoilerTemp = ThermistorDeciC(p.Analog(AnalogBoilerTemp))
	in.BrewerPos = PotPercent(p.Analog(AnalogBrewerPos))
	in.FlowTotal = f.flow.Total()
	in.CupPresent = !p.Read(InCup)
	in.WaterLow = !p.Read(InWaterLow)
	in.BeansLow, in.GroundsBinFull = DecodeSupplies(p.Analog(AnalogSupplies))
	in.Button = DecodeButtons(p.Analog(AnalogButtons))

	f.Ctrl.Tick(now, in, &f.Out)

	o := &f.Out
	p.Write(OutHeater, o.Heater)
	p.Write(OutGrinder, o.Grinder)
	p.Write(OutPump, o.Pump)
	p.Write(OutValve, o.BrewValve)
	// Never drive both H-bridge inputs high: clear first, then set.
	p.Write(OutMotorUp, false)
	p.Write(OutMotorDown, false)
	p.Write(OutMotorUp, o.BrewerMotor > 0)
	p.Write(OutMotorDown, o.BrewerMotor < 0)

	if leds := ShiftLEDs(o); leds != f.leds {
		f.leds = leds
		p.ShiftOut(leds)
	}

	f.events(now)
	return true
}

// events streams new log events to the console and persists the ones that
// matter: boots, aborts and halts go to the EEPROM fault log, and the
// counters are saved whenever a drink ends or something goes wrong.
func (f *Firmware) events(now uint32) {
	l := f.Ctrl.Log()
	if f.logSeq < l.Oldest() {
		f.logSeq = l.Oldest() // fell behind; skip what was overwritten
	}
	save := false
	for ; f.logSeq < l.Next(); f.logSeq++ {
		e, _ := l.At(f.logSeq)
		if f.console.Stream {
			f.console.event(&e)
		}
		switch e.Code {
		case controller.EvBoot, controller.EvHalt:
			f.persistFault(&e)
			save = true
		case controller.EvAbort:
			if controller.Fault(e.A) != controller.FaultCancelled {
				f.persistFault(&e)
			}
			save = true
		case controller.EvDone, controller.EvCleaned:
			save = true
		}
	}
	if save || now-f.lastSave >= StatsEveryMs {
		f.lastSave = now
		f.stats.Save(f.Ctrl.Stats())
	}
}

func (f *Firmware) persistFault(e *controller.Event) {
	clock := uint16(0xffff)
	if f.In.ClockOK {
		clock = f.In.Clock
	}
	f.faults.Append(f.Ctrl.Stats().Boots, clock, e.Code, e.A)
}
