package sim

import (
	"math"

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/controller"
)

// Wiring presents the simulated machine as raw electrical signals, the
// way an Arduino Uno would see them: 10-bit ADC readings scaled to 16 bits,
// active-low switches, flow meter pulses. It lets the complete firmware
// (board.Firmware) run against the simulation.
type Wiring struct {
	M *Machine

	outs        [board.OutMotorDown + 1]bool
	LEDs        uint8
	ShootThru   int // times both H-bridge inputs were high together
	ButtonPress int // which sim button is held (-1 none), derived from M
}

func adc10(v float64) uint16 {
	v = math.Max(0, math.Min(1, v))
	return uint16(math.Round(v*1023)) << 6
}

func ntcFraction(c float64) float64 {
	r := 100000 * math.Exp(3950*(1/(c+273.15)-1/298.15))
	return r / (r + 4700)
}

func ladder(r float64) float64 { return r / (r + 10000) }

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
		switch {
		case m.buttons[ButtonEspresso] > 0:
			return adc10(0)
		case m.buttons[ButtonDoppio] > 0:
			return adc10(ladder(2200))
		case m.buttons[ButtonCancel] > 0:
			return adc10(ladder(4700))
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
	case board.InBeansLow:
		return !(m.Hopper < BeansLowAt)
	case board.InBinFull:
		return !(m.BinPucks >= BinCapacity)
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

// Commands reconstructs what the pins are driving.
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

// Bench runs the real firmware against the simulated machine at 1 ms
// resolution, like an Arduino sitting on a test bench.
type Bench struct {
	M   *Machine
	W   *Wiring
	FW  *board.Firmware
	Now uint32
}

// NewBench builds a cold machine wired to fresh firmware.
func NewBench() *Bench {
	m := New()
	w := &Wiring{M: m}
	return &Bench{M: m, W: w, FW: board.NewFirmware(w)}
}

// Step advances 1 ms.
func (b *Bench) Step() {
	b.FW.Poll(b.Now)
	cmd := b.W.Commands()
	b.M.Step(0.001, &cmd)
	b.Now++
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
