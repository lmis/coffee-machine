// Package board turns raw electrical values into controller units. It is
// pure integer Go with no hardware imports, so it runs on the Arduino and
// can be unit-tested on the desktop.
package board

// thermistorTable maps a 16-bit ADC reading to deci-°C for a 100 kΩ
// B3950 NTC on the low side of a 4.7 kΩ pull-up to Vref. ADC readings fall
// as temperature rises. Generated with the Steinhart–Hart beta equation.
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

// Buttons on one analog pin: a 10 kΩ pull-up to Vref, and each button
// pulls the pin to ground through its own resistor:
//
//	Espresso  0 Ω     -> 0.00 Vref
//	Doppio    2.2 kΩ  -> 0.18 Vref
//	Cancel    4.7 kΩ  -> 0.32 Vref
//	(none)            -> 1.00 Vref
type Button uint8

const (
	ButtonNone Button = iota
	ButtonEspresso
	ButtonDoppio
	ButtonCancel
)

// DecodeButtons classifies a 16-bit ADC reading of the button ladder.
func DecodeButtons(adc uint16) Button {
	switch {
	case adc < 5900: // < 0.09 Vref
		return ButtonEspresso
	case adc < 16400: // < 0.25 Vref
		return ButtonDoppio
	case adc < 43000: // < 0.66 Vref
		return ButtonCancel
	}
	return ButtonNone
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

// ShiftLEDs packs the panel LEDs into one byte for a 74HC595, bit 0 first.
func ShiftLEDs(ready, busy, err, waterLow, beansLow, binFull, needCup bool) uint8 {
	var b uint8
	for i, on := range [...]bool{ready, busy, err, waterLow, beansLow, binFull, needCup} {
		if on {
			b |= 1 << uint(i)
		}
	}
	return b
}
