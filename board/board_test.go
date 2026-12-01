package board

import (
	"math"
	"testing"
)

// adcFor is the ideal reading for a temperature in °C (beta model).
func adcFor(c float64) uint16 {
	r := 100000 * math.Exp(3950*(1/(c+273.15)-1/298.15))
	return uint16(math.Round(r / (r + 4700) * 65535))
}

func TestThermistorAccuracy(t *testing.T) {
	for c := -15.0; c <= 155; c += 0.5 {
		got := float64(ThermistorDeciC(adcFor(c))) / 10
		tol := 0.6
		if c < 10 {
			tol = 1.0 // a coffee machine never cares about freezing temperatures
		}
		if c >= 80 && c <= 100 {
			tol = 0.3 // the brewing range must be tight
		}
		if math.Abs(got-c) > tol {
			t.Errorf("%.1f °C read as %.1f °C", c, got)
		}
	}
}

func TestThermistorFailsSafe(t *testing.T) {
	if got := ThermistorDeciC(65535); got != SensorOpen {
		t.Errorf("open circuit read as %d", got)
	}
	if got := ThermistorDeciC(0); got != SensorShort {
		t.Errorf("short circuit read as %d", got)
	}
}

func TestPot(t *testing.T) {
	for _, c := range []struct {
		adc  uint16
		want int32
	}{{0, 0}, {65535, 100}, {52428, 80}, {58982, 90}, {62258, 95}} {
		if got := PotPercent(c.adc); got != c.want {
			t.Errorf("PotPercent(%d) = %d, want %d", c.adc, got, c.want)
		}
	}
}

func TestButtonLadder(t *testing.T) {
	v := func(r float64) uint16 { return uint16(r / (r + 10000) * 65535) }
	cases := map[uint16]Button{
		0:       ButtonEspresso,
		v(2200): ButtonDoppio,
		v(4700): ButtonCancel,
		65535:   ButtonNone,
	}
	for adc, want := range cases {
		// ±5% resistor tolerance must still decode.
		for _, k := range []float64{0.95, 1, 1.05} {
			a := uint16(math.Min(65535, float64(adc)*k))
			if got := DecodeButtons(a); got != want {
				t.Errorf("adc %d: got %d want %d", a, got, want)
			}
		}
	}
}

func TestFlowMeter(t *testing.T) {
	f := FlowMeter{PulsesPerLitre: 5880}
	for i := 0; i < 5880*3; i++ {
		f.Sample(true)
		f.Sample(true) // held high: no double count
		f.Sample(false)
	}
	if f.Total() != 30000 {
		t.Errorf("3 litres measured as %d deci-ml", f.Total())
	}
}

func TestShiftLEDs(t *testing.T) {
	if got := ShiftLEDs(true, false, true, false, false, false, true); got != 0b1000101 {
		t.Errorf("got %08b", got)
	}
}
