//go:build tinygo

// Firmware for an Arduino Uno (ATmega328P, 2 KB RAM, 32 KB flash).
//
//	tinygo flash -target=arduino ./firmware/arduino
//
// Everything interesting lives in board.Firmware and controller, which
// are tested on the desktop against the simulator. This file only maps
// pins. See README.md for the wiring.
package main

import (
	"machine"
	"time"

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/controller"
)

var (
	adcs = [...]machine.ADC{
		board.AnalogBoilerTemp: {Pin: machine.ADC0},
		board.AnalogBrewerPos:  {Pin: machine.ADC1},
		board.AnalogButtons:    {Pin: machine.ADC2},
	}
	inputs = [...]machine.Pin{
		board.InFlowMeter: machine.D2,
		board.InCup:       machine.D9,
		board.InWaterLow:  machine.ADC3, // A3 used as digital input
		board.InBeansLow:  machine.ADC4, // A4
		board.InBinFull:   machine.ADC5, // A5
	}
	outputs = [...]machine.Pin{
		board.OutHeater:    machine.D3,
		board.OutGrinder:   machine.D4,
		board.OutPump:      machine.D5,
		board.OutValve:     machine.D6,
		board.OutMotorUp:   machine.D7,
		board.OutMotorDown: machine.D8,
	}
	ledLatch = machine.D10
	ledData  = machine.D11
	ledClock = machine.D12
	alive    = machine.D13 // on-board LED, blinks while the loop runs
)

type pins struct{}

func (pins) Analog(ch board.Analog) uint16   { return adcs[ch].Get() }
func (pins) Read(p board.Input) bool         { return inputs[p].Get() }
func (pins) Write(p board.Output, high bool) { outputs[p].Set(high) }
func (pins) ShiftOut(b uint8) {
	ledLatch.Low()
	for i := 7; i >= 0; i-- {
		ledData.Set(b&(1<<uint(i)) != 0)
		ledClock.High()
		ledClock.Low()
	}
	ledLatch.High()
}

func main() {
	// Outputs first, and low, so nothing switches on during boot.
	for _, p := range outputs {
		p.Configure(machine.PinConfig{Mode: machine.PinOutput})
		p.Low()
	}
	for _, p := range [...]machine.Pin{ledLatch, ledData, ledClock, alive} {
		p.Configure(machine.PinConfig{Mode: machine.PinOutput})
		p.Low()
	}
	for _, p := range inputs {
		p.Configure(machine.PinConfig{Mode: machine.PinInputPullup})
	}
	machine.InitADC()
	for i := range adcs {
		adcs[i].Configure(machine.ADCConfig{})
	}

	fw := board.NewFirmware(pins{})
	start := time.Now()
	var lastReport uint32
	var lastMode controller.Mode = 255
	var lastStep controller.Op = 255

	for {
		now := uint32(time.Since(start).Milliseconds())
		if !fw.Poll(now) {
			continue
		}
		c := fw.Ctrl
		st := c.CurrentStep().Op
		if c.Mode() != lastMode || st != lastStep || now-lastReport >= 5000 {
			lastMode, lastStep, lastReport = c.Mode(), st, now
			alive.Set(!alive.Get())
			// println needs no fmt and fits on an Uno.
			println(now/1000, "s", c.Mode().String(), st.String(),
				"T=", fw.In.BoilerTemp, "pos=", fw.In.BrewerPos,
				"flow=", fw.In.FlowTotal, "fault:", c.Fault().String())
		}
	}
}
