//go:build js && wasm

// Command websim runs the complete firmware (board + controller) against
// the physics simulation on a virtual bench, and exposes it to a web page
// as a global `coffee` object. Build with web/build.sh.
package main

import (
	"syscall/js"

	"github.com/lmis/coffee-machine/board"
	"github.com/lmis/coffee-machine/board/human"
	"github.com/lmis/coffee-machine/controller"
	"github.com/lmis/coffee-machine/sim"
)

var (
	b       *sim.Bench
	panel   *sim.Panel
	serialN int          // bytes of serial output already handed to the page
	text    human.Stream // translates the machine's compact protocol
	rgba    = make([]byte, 320*240*4)
)

func reset() {
	b = sim.NewBenchAt(7 * 60) // Monday 07:00
	panel = sim.NewPanel(b)
	serialN = 0
	text = human.Stream{}
}

func state() map[string]any {
	m, fw := b.M, b.FW
	c := fw.Ctrl
	out := fw.Out
	steps := []any{}
	recipe, recipeID := "", -1
	if r := c.Recipe(); r != nil {
		recipe, recipeID = board.RecipeName(b.E, int(r.ID)), int(r.ID)
		for _, st := range r.Steps {
			if st.Op == controller.OpEnd {
				break
			}
			steps = append(steps, map[string]any{"op": st.Op.String(), "arg": int(st.Arg)})
		}
	}
	s := c.Stats()
	drinks := []any{}
	for id := controller.RecipeID(0); id < controller.NumRecipes; id++ {
		drinks = append(drinks, map[string]any{"name": id.String(), "n": int(s.Drinks[id])})
	}
	faults := []any{}
	for f := controller.Fault(1); f < controller.NumFaults; f++ {
		if s.Faults[f] > 0 {
			faults = append(faults, map[string]any{"name": f.String(), "n": int(s.Faults[f])})
		}
	}
	p := c.Prefs()
	slots := []any{}
	for _, sl := range p.Slots {
		slots = append(slots, map[string]any{"days": int(sl.Days), "from": int(sl.From), "to": int(sl.To)})
	}
	recipes := []any{}
	for id, d := range fw.Ctrl.Recipes() {
		name := board.RecipeName(b.E, id)
		human.SetRecipeName(id, name)
		recipes = append(recipes, map[string]any{"name": name, "pucks": int(d.Pucks), "shot": int(d.Shot),
			"water": int(d.Water), "dose": int(d.Dose), "temp": int(d.Temp)})
	}
	date := "no clock"
	if !m.NoRTC {
		date = human.LocalTime(m.UTC(), int(p.ZoneOffset), int(p.DST)) + " · " + human.Zone(int(p.ZoneOffset), int(p.DST))
	}
	return map[string]any{
		"recipes":      recipes,
		"recipeId":     recipeID,
		"zoneKey":      human.ZoneKey(int(p.ZoneOffset), int(p.DST)),
		"date":         date,
		"t":            m.Time,
		"mode":         c.Mode().String(),
		"standby":      c.Standby(),
		"fault":        c.Fault().String(),
		"recipe":       recipe,
		"steps":        steps,
		"step":         c.StepIndex(),
		"setpoint":     float64(c.Setpoint()) / 10,
		"drinks":       int(c.DrinksMade()),
		"boilerTemp":   m.BoilerTemp,
		"sensorTemp":   m.SensorTemp,
		"tank":         m.Tank,
		"hopper":       m.Hopper,
		"bin":          m.BinPucks,
		"binCap":       sim.BinCapacity,
		"chamber":      m.Chamber,
		"brewerPos":    m.BrewerPos,
		"cupPresent":   m.CupPresent,
		"cupVolume":    m.Cup.Volume,
		"cupCoffee":    m.Cup.Coffee,
		"cupMin":       m.Cup.MinTemp,
		"cupMax":       m.Cup.MaxTemp,
		"cupAvg":       m.Cup.AvgTemp(),
		"spillWater":   m.SpilledWater,
		"clock":        int(fw.In.Clock), // local time, as the machine sees it
		"clockOK":      !m.NoRTC,
		"hung":         b.Hung,
		"reboots":      b.Reboots,
		"noWatchdog":   b.NoWatchdog,
		"eepromWrites": b.E.Writes,
		"out": map[string]any{
			"heater":   b.W.Commands().Heater,
			"grinder":  b.W.Commands().Grinder,
			"pump":     b.W.Commands().Pump,
			"valve":    b.W.Commands().BrewValve,
			"motor":    int(b.W.Commands().BrewerMotor),
			"ready":    out.LedReady,
			"busy":     out.LedBusy,
			"error":    out.LedError,
			"waterLow": out.LedWaterLow,
			"beansLow": out.LedBeansLow,
			"binFull":  out.LedBinFull,
			"needCup":  out.LedNeedCup,
			"standby":  out.LedStandby,
		},
		"faults": map[string]any{
			"brewerStuck":  m.Faults.BrewerStuck,
			"heaterWelded": m.Faults.HeaterWelded,
			"heaterDead":   m.Faults.HeaterDead,
			"sensorOpen":   m.Faults.SensorOpen,
			"pumpDead":     m.Faults.PumpDead,
		},
		"stats": map[string]any{
			"drinks":    drinks,
			"total":     int(s.TotalDrinks()),
			"shots":     int(s.Shots),
			"pucks":     int(s.Pucks),
			"waterMl":   float64(s.WaterDeciMl) / 10,
			"groundG":   float64(s.GroundDeciG) / 10,
			"heaterSec": int(s.HeaterSec),
			"pumpSec":   int(s.PumpSec),
			"shotMin":   float64(s.ShotTimeMin) / 10,
			"shotAvg":   float64(s.ShotTimeAvg()) / 10,
			"shotMax":   float64(s.ShotTimeMax) / 10,
			"tempAvg":   float64(s.ShotTempAvg()) / 10,
			"boots":     int(s.Boots),
			"watchdog":  int(s.WatchdogResets),
			"faults":    faults,
		},
		"prefs": map[string]any{
			"temp":  float64(p.BrewTemp) / 10,
			"dose":  float64(p.Dose) / 10,
			"shot":  int(p.ShotScale),
			"idle":  int(p.IdleOffMin),
			"slots": slots,
		},
	}
}

func fn(f func(args []js.Value) any) js.Func {
	return js.FuncOf(func(this js.Value, args []js.Value) any { return f(args) })
}

func main() {
	reset()
	api := map[string]any{
		"reset":      fn(func([]js.Value) any { reset(); return nil }),
		"powerCycle": fn(func([]js.Value) any { b.PowerCycle(); return nil }),
		"run":        fn(func(a []js.Value) any { panel.Run(uint32(a[0].Int())); return nil }),
		// screen copies the touchscreen into a Uint8Array (RGBA 320×240)
		// and reports which screen is showing.
		"screen": fn(func(a []js.Value) any {
			panel.FB.RGBA(rgba)
			js.CopyBytesToJS(a[0], rgba)
			return panel.U.Screen()
		}),
		"touch": fn(func(a []js.Value) any {
			panel.Tap(a[0].Int(), a[1].Int())
			return nil
		}),
		"state": fn(func([]js.Value) any { return js.ValueOf(state()) }),
		"sample": fn(func([]js.Value) any {
			cmd := b.W.Commands()
			return js.ValueOf([]any{b.M.Time, b.M.BoilerTemp, b.M.SensorTemp,
				float64(b.FW.Ctrl.Setpoint()) / 10, cmd.Pump && cmd.BrewValve, b.FW.Ctrl.Standby()})
		}),
		// serialRead returns new output as readable text and as raw protocol.
		"serialRead": fn(func([]js.Value) any {
			all := b.Serial.String()
			if serialN > len(all) {
				serialN = 0
			}
			// Leave out replies to the touchscreen's own polling.
			var raw string
			pos := serialN
			for _, r := range panel.Replies {
				if r[1] <= pos {
					continue
				}
				if r[0] > pos {
					raw += all[pos:r[0]]
				}
				pos = r[1]
			}
			if pos < len(all) {
				raw += all[pos:]
			}
			panel.Replies = panel.Replies[:0]
			serialN = len(all)
			return js.ValueOf([]any{text.Feed(raw), raw})
		}),
		// serial sends a readable command; the reply is already on the
		// serial stream, so the page picks it up with serialRead.
		"serial": fn(func(a []js.Value) any {
			wire, local, err := human.Encode(a[0].String())
			switch {
			case err != nil:
				return "error: " + err.Error()
			case wire == "":
				return local
			}
			b.Raw(wire)
			return ""
		}),
		"press": fn(func(a []js.Value) any {
			// "cancel", or a recipe slot number 0-5.
			if a[0].Type() == js.TypeString {
				if name := a[0].String(); name == "cancel" {
					b.M.Press(controller.BtnCancel)
				} else if id, ok := controller.LookupRecipe(name); ok {
					b.M.Press(controller.RecipeButton(id))
				}
			} else if id := a[0].Int(); id >= 0 && id < int(controller.NumRecipes) {
				b.M.Press(controller.RecipeButton(controller.RecipeID(id)))
			}
			return nil
		}),
		"setCup": fn(func(a []js.Value) any {
			if a[0].Bool() && !b.M.CupPresent && b.M.Cup.Volume > 0 {
				b.M.PlaceCup()
			}
			b.M.CupPresent = a[0].Bool()
			return nil
		}),
		"newCup":      fn(func([]js.Value) any { b.M.PlaceCup(); return nil }),
		"refillWater": fn(func([]js.Value) any { b.M.Tank = 1500; return nil }),
		"drainTank":   fn(func([]js.Value) any { b.M.Tank = 0; return nil }),
		"refillBeans": fn(func([]js.Value) any { b.M.Hopper = 250; return nil }),
		"emptyBin":    fn(func([]js.Value) any { b.M.BinPucks = 0; return nil }),
		"hang":        fn(func([]js.Value) any { b.Hung = true; return nil }),
		"setWatchdog": fn(func(a []js.Value) any { b.NoWatchdog = !a[0].Bool(); return nil }),
		"setFault": fn(func(a []js.Value) any {
			on := a[1].Bool()
			f := &b.M.Faults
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
