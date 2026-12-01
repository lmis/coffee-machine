//go:build tinygo

// Firmware for an Arduino Uno (ATmega328P, 2 KB RAM, 32 KB flash).
//
//	tinygo flash -target=arduino ./firmware/arduino
//
// Everything interesting lives in board.Firmware and controller, which
// are tested on the desktop against the simulator. This file maps pins and
// talks to the chip's watchdog, EEPROM and I²C real-time clock. See
// README.md for the wiring.
package main

import (
	"device/avr"
	"machine"
	_ "unsafe" // for go:linkname

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/controller"
)

var (
	adcs = [...]machine.ADC{
		board.AnalogBoilerTemp: {Pin: machine.ADC0},
		board.AnalogBrewerPos:  {Pin: machine.ADC1},
		board.AnalogButtons:    {Pin: machine.ADC2},
		board.AnalogSupplies:   {Pin: machine.ADC3},
	}
	inputs = [...]machine.Pin{
		board.InFlowMeter: machine.D2,
		board.InCup:       machine.D9,
		board.InWaterLow:  machine.D12,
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
	ledClock = machine.D13 // also the on-board LED: it flickers when the panel changes
)

// ---- watchdog (ATmega328P datasheet §10.9) ----

const (
	wdtWDCE = 1 << 4
	wdtWDE  = 1 << 3
	wdt500  = 0x05 // WDP2|WDP0: ~0.5 s
	mcuWDRF = 1 << 3
	mcuBORF = 1 << 2
	mcuEXTF = 1 << 1
)

// bootReason reads and clears the reset flags, and disables the watchdog
// left running by a watchdog reset (it would otherwise fire again in 16 ms).
func bootReason() controller.BootReason {
	flags := avr.MCUSR.Get()
	avr.MCUSR.Set(0)
	avr.Asm("cli")
	avr.Asm("wdr")
	avr.WDTCSR.Set(wdtWDCE | wdtWDE)
	avr.WDTCSR.Set(0)
	avr.Asm("sei")
	switch {
	case flags&mcuWDRF != 0:
		return controller.BootWatchdog
	case flags&mcuBORF != 0:
		return controller.BootBrownOut
	case flags&mcuEXTF != 0:
		return controller.BootReset
	}
	return controller.BootPowerOn
}

func startWatchdog() {
	avr.Asm("cli")
	avr.Asm("wdr")
	avr.WDTCSR.Set(wdtWDCE | wdtWDE)
	avr.WDTCSR.Set(wdtWDE | wdt500) // reset mode, no interrupt
	avr.Asm("sei")
}

// ---- EEPROM (datasheet §8.6) ----

const (
	eeRE  = 1 << 0
	eePE  = 1 << 1
	eeMPE = 1 << 2
)

type eeprom struct{}

func (eeprom) wait() {
	for avr.EECR.Get()&eePE != 0 {
		avr.Asm("wdr") // a write takes ~3.4 ms; keep the watchdog happy
	}
}

func (e eeprom) Load(addr uint16) byte {
	e.wait()
	avr.EEARH.Set(uint8(addr >> 8))
	avr.EEARL.Set(uint8(addr))
	avr.EECR.Set(eeRE)
	return avr.EEDR.Get()
}

func (e eeprom) Store(addr uint16, b byte) {
	e.wait()
	avr.EEARH.Set(uint8(addr >> 8))
	avr.EEARL.Set(uint8(addr))
	avr.EEDR.Set(b)
	avr.Asm("cli")
	avr.EECR.Set(eeMPE)
	avr.EECR.Set(eeMPE | eePE)
	avr.Asm("sei")
}

// ---- I²C with timeouts, for the DS3231 clock (datasheet §21) ----
//
// TinyGo's driver waits forever on a stuck bus and ignores NACKs; a missing
// clock module must not hang the coffee machine, so this one gives up.

const (
	twINT = 1 << 7
	twEA  = 1 << 6
	twSTA = 1 << 5
	twSTO = 1 << 4
	twEN  = 1 << 2
	rtc   = 0x68
)

func twWait() bool {
	for i := 0; i < 2000; i++ {
		if avr.TWCR.Get()&twINT != 0 {
			return true
		}
	}
	return false
}

func twStatus() uint8 { return avr.TWSR.Get() & 0xf8 }

func twStart(addr uint8) bool {
	avr.TWCR.Set(twINT | twSTA | twEN)
	if !twWait() || (twStatus() != 0x08 && twStatus() != 0x10) {
		return false
	}
	avr.TWDR.Set(addr)
	avr.TWCR.Set(twINT | twEN)
	return twWait() && (twStatus() == 0x18 || twStatus() == 0x40)
}

func twWrite(b uint8) bool {
	avr.TWDR.Set(b)
	avr.TWCR.Set(twINT | twEN)
	return twWait() && twStatus() == 0x28
}

func twRead(ack bool) (uint8, bool) {
	cr := uint8(twINT | twEN)
	if ack {
		cr |= twEA
	}
	avr.TWCR.Set(cr)
	ok := twWait()
	return avr.TWDR.Get(), ok
}

func twStop() { avr.TWCR.Set(twINT | twEN | twSTO) }

func bcd(b uint8) uint16   { return uint16(b>>4)*10 + uint16(b&0x0f) }
func tobcd(v uint16) uint8 { return uint8(v/10)<<4 | uint8(v%10) }

// ---- pins ----

type pins struct{}

func (pins) Analog(ch board.Analog) uint16   { return adcs[ch].Get() }
func (pins) Read(p board.Input) bool         { return inputs[p].Get() }
func (pins) Write(p board.Output, high bool) { outputs[p].Set(high) }
func (pins) Kick()                           { avr.Asm("wdr") }

func (pins) ShiftOut(b uint8) {
	ledLatch.Low()
	for i := 7; i >= 0; i-- {
		ledData.Set(b&(1<<uint(i)) != 0)
		ledClock.High()
		ledClock.Low()
	}
	ledLatch.High()
}

// Clock reads the DS3231, which holds UTC, as minutes since 2000-01-01.
// Daylight saving is applied in software (board.LocalMinutes), so the
// clock module never needs adjusting.
func (pins) Clock() (uint32, bool) {
	var r [7]uint8
	ok := twStart(rtc<<1) && twWrite(0) && twStart(rtc<<1|1)
	for i := 0; ok && i < 7; i++ {
		r[i], ok = twRead(i < 6)
	}
	twStop()
	min, hour := bcd(r[1]&0x7f), bcd(r[2]&0x3f)
	day, month, year := bcd(r[4]&0x3f), bcd(r[5]&0x1f), bcd(r[6])
	if !ok || r[2]&0x40 != 0 || min > 59 || hour > 23 || day < 1 || day > 31 || month < 1 || month > 12 || year > 99 {
		return 0, false // missing module, 12-hour mode or garbage
	}
	return board.MinutesAt(int32(2000+year), int32(month), int32(day), int32(hour), int32(min)), true
}

// SetClock writes UTC to the DS3231.
func (pins) SetClock(utc uint32) bool {
	days := int32(utc / controller.MinutesPerDay)
	t := uint16(utc % controller.MinutesPerDay)
	y, mo, d := board.CivilFromDays(days)
	ok := twStart(rtc<<1) && twWrite(0) &&
		twWrite(0) && twWrite(tobcd(t%60)) && twWrite(tobcd(t/60)) &&
		twWrite(uint8(board.Weekday(days)+1)) && twWrite(tobcd(uint16(d))) &&
		twWrite(tobcd(uint16(mo))) && twWrite(tobcd(uint16(y-2000)))
	twStop()
	return ok
}

// nanotime is the runtime's monotonic clock, driven by timer 0.
//
//go:linkname nanotime runtime.nanotime
func nanotime() int64

// fw lives in static memory: the firmware never allocates.
var fw board.Firmware

// serial adapts the UART for console output.
type serial struct{}

func (serial) WriteByte(c byte) error { return machine.Serial.WriteByte(c) }

func main() {
	reason := bootReason()

	// Outputs first, and low, so nothing switches on during boot.
	for _, p := range outputs {
		p.Configure(machine.PinConfig{Mode: machine.PinOutput})
		p.Low()
	}
	for _, p := range [...]machine.Pin{ledLatch, ledData, ledClock} {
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
	// I²C at 100 kHz: TWBR = (16 MHz / 100 kHz - 16) / 2.
	avr.TWSR.Set(0)
	avr.TWBR.Set(72)
	avr.TWCR.Set(twEN)

	fw.Init(pins{}, eeprom{}, serial{}, reason)
	startWatchdog()

	// A millisecond clock built from nanosecond deltas. The time package
	// (and dividing a 64-bit time by 1e6) would cost ~6 KB of flash.
	prev := nanotime()
	var ms, ns uint32
	for {
		for machine.Serial.Buffered() > 0 {
			b, _ := machine.Serial.ReadByte()
			fw.Input(b)
		}
		t := nanotime()
		ns += uint32(t - prev)
		prev = t
		for ns >= 1000000 {
			ns -= 1000000
			ms++
		}
		fw.Poll(ms)
	}
}
