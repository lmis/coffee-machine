package board

import "github.com/lmis/coffee-machine/controller"

// Pins is the raw electrical interface of the board. On the Arduino it is
// implemented with TinyGo's machine package; in tests, by the simulator.
type Pins interface {
	Analog(ch Analog) uint16 // 16-bit ADC reading
	Read(p Input) bool       // raw pin level
	Write(p Output, high bool)
	ShiftOut(b uint8) // panel LEDs via 74HC595
}

// Analog channels.
type Analog uint8

const (
	AnalogBoilerTemp Analog = iota // NTC divider
	AnalogBrewerPos                // potentiometer on the brewer
	AnalogButtons                  // resistor ladder
)

// Digital inputs. All switches use pull-ups and close to ground, so a
// closed switch reads low.
type Input uint8

const (
	InFlowMeter Input = iota // hall sensor pulses
	InCup                    // IR sensor, low = cup present
	InWaterLow               // float switch, low = tank low
	InBeansLow               // hopper switch, low = beans low
	InBinFull                // microswitch, low = bin full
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
)

// FlowPulsesPerLitre is the calibration of the flow meter.
const FlowPulsesPerLitre = 5880

// TickMs is the controller period. Inputs that need faster sampling (the
// flow meter) are sampled on every Poll.
const TickMs = 10

// Firmware is the complete main loop of the machine.
type Firmware struct {
	Pins Pins
	Ctrl *controller.Controller
	In   controller.Readings
	Out  controller.Commands

	flow   FlowMeter
	last   uint32
	leds   uint8
	booted bool
}

// NewFirmware returns firmware with the default calibration.
func NewFirmware(p Pins) *Firmware {
	f := &Firmware{
		Pins: p,
		Ctrl: controller.New(controller.DefaultConfig),
		flow: FlowMeter{PulsesPerLitre: FlowPulsesPerLitre},
	}
	f.allOff()
	return f
}

func (f *Firmware) allOff() {
	for o := OutHeater; o <= OutMotorDown; o++ {
		f.Pins.Write(o, false)
	}
}

// Poll must be called as often as possible (at least every millisecond)
// with a free-running millisecond clock. It reports whether the
// controller ticked.
func (f *Firmware) Poll(now uint32) bool {
	f.flow.Sample(f.Pins.Read(InFlowMeter))
	if f.booted && now-f.last < TickMs {
		return false
	}
	f.booted = true
	f.last = now

	p := f.Pins
	in := &f.In
	in.BoilerTemp = ThermistorDeciC(p.Analog(AnalogBoilerTemp))
	in.BrewerPos = PotPercent(p.Analog(AnalogBrewerPos))
	in.FlowTotal = f.flow.Total()
	in.CupPresent = !p.Read(InCup)
	in.WaterLow = !p.Read(InWaterLow)
	in.BeansLow = !p.Read(InBeansLow)
	in.GroundsBinFull = !p.Read(InBinFull)
	b := DecodeButtons(p.Analog(AnalogButtons))
	in.ButtonEspresso = b == ButtonEspresso
	in.ButtonDoppio = b == ButtonDoppio
	in.ButtonCancel = b == ButtonCancel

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

	leds := ShiftLEDs(o.LedReady, o.LedBusy, o.LedError, o.LedWaterLow, o.LedBeansLow, o.LedBinFull, o.LedNeedCup)
	if leds != f.leds {
		f.leds = leds
		p.ShiftOut(leds)
	}
	return true
}
