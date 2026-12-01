// Package board turns raw electrical values into controller units and runs
// the firmware main loop, console and persistence. It is pure integer Go
// with no hardware imports, so it runs on the Arduino and can be tested on
// the desktop against the simulator.
package board

import "github.com/lmis/coffee-machine/controller"

// thermistorTable maps a 16-bit ADC reading to deci-°C for a 100 kΩ
// B3950 NTC on the low side of a 4.7 kΩ pull-up to Vref. ADC readings fall
// as temperature rises. Generated with the beta equation.
var thermistorTable = [...]struct {
	adc  uint16
	temp int16
}{
	{65244, -200},
	{65010, -100},
	{64631, 0},
	{64043, 100},
	{63167, 200},
	{61914, 300},
	{60198, 400},
	{57945, 500},
	{55116, 600},
	{51722, 700},
	{47836, 800},
	{43590, 900},
	{39153, 1000},
	{34707, 1100},
	{30417, 1200},
	{26412, 1300},
	{22773, 1400},
	{19541, 1500},
	{16719, 1600},
}

// Out-of-range readings deliberately land outside the controller's valid
// window so that it halts: an open thermistor reads as SensorOpen (too
// cold), a shorted one as SensorShort (too hot).
const (
	SensorOpen  int32 = -400
	SensorShort int32 = 2000
)

// ThermistorDeciC converts a 16-bit ADC reading to deci-°C by linear
// interpolation in the table.
func ThermistorDeciC(adc uint16) int32 {
	t := &thermistorTable
	if adc > t[0].adc {
		return SensorOpen
	}
	if adc < t[len(t)-1].adc {
		return SensorShort
	}
	for i := 1; i < len(t); i++ {
		hi, lo := t[i-1], t[i] // hi.adc >= adc >= lo.adc
		if adc >= lo.adc {
			span := int32(hi.adc) - int32(lo.adc)
			frac := int32(hi.adc) - int32(adc)
			return int32(hi.temp) + (int32(lo.temp)-int32(hi.temp))*frac/span
		}
	}
	return SensorShort
}

// PotPercent converts the brewer position potentiometer (16-bit ADC,
// 0 V = fully down) to percent of travel.
func PotPercent(adc uint16) int32 {
	return int32((uint32(adc)*100 + 32767) / 65535)
}

// Buttons share one analog pin: a 10 kΩ pull-up to Vref, and each button
// pulls the pin to ground through its own resistor. The resistor values
// are spaced so that ±5 % parts still decode correctly.
//
//	Espresso   0 Ω     0.00 Vref
//	Doppio     1 kΩ    0.09
//	Ristretto  2.2 kΩ  0.18
//	Lungo      3.9 kΩ  0.28
//	Americano  6.8 kΩ  0.40
//	Hot water  12 kΩ   0.55
//	Cancel     22 kΩ   0.69
//	(none)             1.00
var buttonLadder = [...]struct {
	below uint16 // reading is below this threshold (midpoint to the next)
	b     controller.Button
}{
	{2949, controller.BtnEspresso},
	{8847, controller.BtnDoppio},
	{15073, controller.BtnRistretto},
	{22479, controller.BtnLungo},
	{31129, controller.BtnAmericano},
	{40370, controller.BtnHotWater},
	{55050, controller.BtnCancel},
}

// ButtonResistor is the ladder resistor for each button, in ohms (for the
// README, the simulator and tests). -1 means no button.
func ButtonResistor(b controller.Button) float64 {
	switch b {
	case controller.BtnEspresso:
		return 0
	case controller.BtnDoppio:
		return 1000
	case controller.BtnRistretto:
		return 2200
	case controller.BtnLungo:
		return 3900
	case controller.BtnAmericano:
		return 6800
	case controller.BtnHotWater:
		return 12000
	case controller.BtnCancel:
		return 22000
	}
	return -1
}

// DecodeButtons classifies a 16-bit ADC reading of the button ladder.
func DecodeButtons(adc uint16) controller.Button {
	for _, e := range buttonLadder {
		if adc < e.below {
			return e.b
		}
	}
	return controller.BtnNone
}

// The bean-hopper and grounds-bin switches share another analog pin:
// 10 kΩ pull-up, beans-low switch to ground via 4.7 kΩ, bin-full switch via
// 10 kΩ. Every combination gives a distinct voltage:
//
//	both closed  0.24 Vref
//	beans low    0.32
//	bin full     0.50
//	neither      1.00
const (
	SupplyBeansOhms = 4700
	SupplyBinOhms   = 10000
)

// DecodeSupplies classifies a 16-bit ADC reading of the supply switches.
func DecodeSupplies(adc uint16) (beansLow, binFull bool) {
	switch {
	case adc < 18415: // < 0.28
		return true, true
	case adc < 26870: // < 0.41
		return true, false
	case adc < 49151: // < 0.75
		return false, true
	}
	return false, false
}

// FlowMeter counts pulses from a hall-effect flow meter and reports the
// total volume in deci-ml. It never overflows its accumulator.
type FlowMeter struct {
	PulsesPerLitre uint32
	last           bool
	acc            uint32
	total          uint32
}

// Sample feeds the current pin level; call it at least twice as fast as
// the fastest pulse rate. Rising edges are counted.
func (f *FlowMeter) Sample(level bool) {
	if level && !f.last {
		f.acc += 10000 // deci-ml per litre
		for f.acc >= f.PulsesPerLitre {
			f.acc -= f.PulsesPerLitre
			f.total++
		}
	}
	f.last = level
}

// Total is the cumulative volume in deci-ml.
func (f *FlowMeter) Total() uint32 { return f.total }

// LED bit positions on the 74HC595.
const (
	LedReady = 1 << iota
	LedBusy
	LedError
	LedWaterLow
	LedBeansLow
	LedBinFull
	LedNeedCup
	LedStandby
)

// ShiftLEDs packs the panel LEDs into one byte for the 74HC595.
func ShiftLEDs(c *controller.Commands) uint8 {
	var b uint8
	set := func(on bool, bit uint8) {
		if on {
			b |= bit
		}
	}
	set(c.LedReady, LedReady)
	set(c.LedBusy, LedBusy)
	set(c.LedError, LedError)
	set(c.LedWaterLow, LedWaterLow)
	set(c.LedBeansLow, LedBeansLow)
	set(c.LedBinFull, LedBinFull)
	set(c.LedNeedCup, LedNeedCup)
	set(c.LedStandby, LedStandby)
	return b
}
