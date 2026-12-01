//go:build js && wasm

// Command websim exposes the real controller and the physics simulation
// to a web page as a global `coffee` object. Build with web/build.sh.
package main

import (
	"syscall/js"

	"github.com/lmis/coffee-machine/controller"
	"github.com/lmis/coffee-machine/sim"
)

var h *sim.Harness

func reset() {
	h = sim.NewHarness()
}

func state() map[string]any {
	m, c, out := h.M, h.C, h.Out
	steps := []any{}
	if r := c.Recipe(); r != nil {
		for _, st := range r.Steps {
			if st.Op == controller.OpEnd {
				break
			}
			steps = append(steps, map[string]any{"op": st.Op.String(), "arg": int(st.Arg)})
		}
	}
	recipe := ""
	if r := c.Recipe(); r != nil {
		recipe = r.Name
	}
	return map[string]any{
		"t":          m.Time,
		"mode":       c.Mode().String(),
		"fault":      c.Fault().String(),
		"critical":   c.Fault().Critical(),
		"recipe":     recipe,
		"steps":      steps,
		"step":       c.StepIndex(),
		"setpoint":   float64(c.Setpoint()) / 10,
		"drinks":     int(c.DrinksMade()),
		"boilerTemp": m.BoilerTemp,
		"sensorTemp": m.SensorTemp,
		"tank":       m.Tank,
		"hopper":     m.Hopper,
		"bin":        m.BinPucks,
		"binCap":     sim.BinCapacity,
		"chamber":    m.Chamber,
		"brewerPos":  m.BrewerPos,
		"flow":       m.FlowMeterMl,
		"cupPresent": m.CupPresent,
		"cupVolume":  m.Cup.Volume,
		"cupCoffee":  m.Cup.Coffee,
		"cupPucks":   m.Cup.Pucks,
		"cupMin":     m.Cup.MinTemp,
		"cupMax":     m.Cup.MaxTemp,
		"cupAvg":     m.Cup.AvgTemp(),
		"spillWater": m.SpilledWater,
		"spillGrnd":  m.SpilledGrounds,
		"maxTemp":    m.MaxBoilerTemp,
		"out": map[string]any{
			"heater":   out.Heater,
			"grinder":  out.Grinder,
			"pump":     out.Pump,
			"valve":    out.BrewValve,
			"motor":    int(out.BrewerMotor),
			"ready":    out.LedReady,
			"busy":     out.LedBusy,
			"error":    out.LedError,
			"waterLow": out.LedWaterLow,
			"beansLow": out.LedBeansLow,
			"binFull":  out.LedBinFull,
			"needCup":  out.LedNeedCup,
		},
		"faults": map[string]any{
			"brewerStuck":  m.Faults.BrewerStuck,
			"heaterWelded": m.Faults.HeaterWelded,
			"heaterDead":   m.Faults.HeaterDead,
			"sensorOpen":   m.Faults.SensorOpen,
			"pumpDead":     m.Faults.PumpDead,
		},
	}
}

func fn(f func(args []js.Value) any) js.Func {
	return js.FuncOf(func(this js.Value, args []js.Value) any { return f(args) })
}

func main() {
	reset()
	api := map[string]any{
		"reset": fn(func([]js.Value) any { reset(); return nil }),
		"run": fn(func(a []js.Value) any {
			h.Run(uint32(a[0].Int()))
			return nil
		}),
		"state": fn(func([]js.Value) any { return js.ValueOf(state()) }),
		"press": fn(func(a []js.Value) any {
			switch a[0].String() {
			case "espresso":
				h.M.Press(sim.ButtonEspresso)
			case "doppio":
				h.M.Press(sim.ButtonDoppio)
			case "cancel":
				h.M.Press(sim.ButtonCancel)
			}
			return nil
		}),
		"setCup": fn(func(a []js.Value) any {
			if a[0].Bool() && !h.M.CupPresent && h.M.Cup.Volume > 0 {
				h.M.PlaceCup() // a fresh cup
			}
			h.M.CupPresent = a[0].Bool()
			return nil
		}),
		"newCup":      fn(func([]js.Value) any { h.M.PlaceCup(); return nil }),
		"refillWater": fn(func([]js.Value) any { h.M.Tank = 1500; return nil }),
		"drainTank":   fn(func([]js.Value) any { h.M.Tank = 0; return nil }),
		"refillBeans": fn(func([]js.Value) any { h.M.Hopper = 250; return nil }),
		"emptyBin":    fn(func([]js.Value) any { h.M.BinPucks = 0; return nil }),
		"setFault": fn(func(a []js.Value) any {
			on := a[1].Bool()
			f := &h.M.Faults
			switch a[0].String() {
			case "brewerStuck":
				f.BrewerStuck = on
			case "heaterWelded":
				f.HeaterWelded = on
			case "heaterDead":
				f.HeaterDead = on
			case "sensorOpen":
				f.SensorOpen = on
			case "pumpDead":
				f.PumpDead = on
			}
			return nil
		}),
	}
	js.Global().Set("coffee", js.ValueOf(api))
	if cb := js.Global().Get("onCoffeeReady"); cb.Type() == js.TypeFunction {
		cb.Invoke()
	}
	select {}
}
