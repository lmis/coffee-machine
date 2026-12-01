//go:build tinygo

// Touchscreen front panel: a Raspberry Pi Pico with a 2.8" 320×240 ILI9341
// display and XPT2046 resistive touch, talking to the coffee machine's
// Uno over its serial protocol.
//
//	tinygo flash -target=pico ./firmware/touch-pico
//
// Wiring (see README): SPI0 to the display, five GPIOs to the touch
// controller, UART1 to the Uno at 9600 baud. The Uno's TX is 5 V: put a
// 1 kΩ / 2 kΩ divider in front of GP9.
package main

import (
	"machine"
	"time"

	"github.com/lmis/coffee-machine/ui"
	"github.com/lmis/coffee-machine/ui/gfx"
	"tinygo.org/x/drivers"
	"tinygo.org/x/drivers/ili9341"
	"tinygo.org/x/drivers/xpt2046"
)

// Touch calibration: raw XPT2046 readings at the screen edges, and how
// the panel's axes map to the rotated display. Tap around the edges with
// the USB serial monitor open to see raw values, then adjust.
const (
	rawXMin, rawXMax = 4000, 61000
	rawYMin, rawYMax = 5000, 60000
	swapXY           = true
	invertX          = false
	invertY          = true
)

func scale(v, lo, hi, size int) int {
	p := (v - lo) * size / (hi - lo)
	if p < 0 {
		return 0
	}
	if p >= size {
		return size - 1
	}
	return p
}

// fb is the 150 KB frame buffer, in static RAM.
var fb gfx.Frame

func main() {
	machine.SPI0.Configure(machine.SPIConfig{
		Frequency: 40000000,
		SCK:       machine.GP18,
		SDO:       machine.GP19,
		SDI:       machine.GP16,
	})
	backlight := machine.GP22
	backlight.Configure(machine.PinConfig{Mode: machine.PinOutput})
	backlight.High()

	display := ili9341.NewSPI(machine.SPI0, machine.GP20, machine.GP17, machine.GP21)
	display.Configure(ili9341.Config{})
	display.SetRotation(drivers.Rotation90)

	touch := xpt2046.New(machine.GP10, machine.GP11, machine.GP12, machine.GP13, machine.GP14)
	touch.Configure(&xpt2046.Config{Precision: 10})

	uart := machine.UART1
	uart.Configure(machine.UARTConfig{BaudRate: 9600, TX: machine.GP8, RX: machine.GP9})

	u := ui.New()
	frame := &fb
	start := time.Now()
	var buf [64]byte
	wasTouched := false

	for {
		now := uint32(time.Since(start).Milliseconds())

		// Machine -> UI.
		n := 0
		for uart.Buffered() > 0 && n < len(buf) {
			b, _ := uart.ReadByte()
			buf[n] = b
			n++
		}
		if n > 0 {
			u.Feed(buf[:n])
		}

		// UI -> machine.
		for _, cmd := range u.Tick(now) {
			uart.Write([]byte(cmd))
			uart.WriteByte('\n')
		}

		// Touch, on press only.
		touched := touch.Touched()
		if touched && !wasTouched {
			p := touch.ReadTouchPoint()
			if p.Z > 0 {
				rx, ry := p.X, p.Y
				if swapXY {
					rx, ry = ry, rx
				}
				x := scale(rx, rawXMin, rawXMax, ui.W)
				y := scale(ry, rawYMin, rawYMax, ui.H)
				if invertX {
					x = ui.W - 1 - x
				}
				if invertY {
					y = ui.H - 1 - y
				}
				println("touch raw", p.X, p.Y, "->", x, y)
				u.Touch(x, y)
			}
		}
		wasTouched = touched

		// Render into RAM, then send only the rows that changed.
		if u.Draw(frame) {
			frame.Changed(func(y0, y1 int) {
				display.DrawRGBBitmap(0, int16(y0), frame.Pix[y0*ui.W:y1*ui.W], ui.W, int16(y1-y0))
			})
		}
		time.Sleep(5 * time.Millisecond)
	}
}
