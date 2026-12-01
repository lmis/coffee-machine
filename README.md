# coffee-machine

Bean-to-cup espresso machine firmware in Go, small enough for an Arduino Uno
(TinyGo), with a physics simulator to test it on your desktop.

It makes a **doppio**: 18 g of coffee, 60 ml, brewed at 91–93 °C, as two
9 g pucks into the same cup.

![Simulator making a doppio from a cold start](docs/doppio-sim.png)

```
$ go run ./cmd/coffeesim
   0.0s  press doppio
   0.0s  doppio: heat to 92.0 °C            boiler  20.0 °C  brewer  80%  cup   0.0 ml
  92.9s  doppio: grind 9.0 g                boiler  92.1 °C  brewer  80%  cup   0.0 ml
  98.9s  doppio: tamp                       boiler  92.9 °C  brewer  80%  cup   0.0 ml
 100.1s  doppio: extract 30 ml              boiler  92.8 °C  brewer  91%  cup   0.0 ml
 126.2s  doppio: eject                      boiler  92.3 °C  brewer  90%  cup  30.0 ml
 ...
 173.1s  idle                               boiler  92.5 °C  brewer  80%  cup  60.0 ml

Result:   enjoy your coffee ☕
Cup:      60.0 ml from 18.0 g coffee (2 pucks)
Water:    91.0–92.8 °C, avg 91.8 °C
Spilled:  0.0 ml water, 0.0 g grounds
```

## Visual simulator

`web/` is a browser test bench: an animated cutaway of the machine (tank,
pump, boiler, valve, grinder, brewer piston, cup, grounds bin), the front
panel with its LEDs, a boiler temperature trace, and switches to remove the
cup, drain the tank or break parts. It runs the real `controller` and `sim`
packages compiled to WebAssembly, so what you see is what the firmware does.

```sh
web/build.sh                       # builds web/coffee.wasm
python3 -m http.server -d web 8000 # open http://localhost:8000
```

## Layout

| Package | Runs on | What |
|---|---|---|
| `controller` | Arduino + desktop | The brain: tick-driven state machine, recipes, thermostat, interlocks, fault handling. Integers only, no allocation, no goroutines, no `fmt`. |
| `board` | Arduino + desktop | Electrical layer: NTC thermistor table, pot, button ladder, flow meter, LED shift register, and `Firmware` — the whole main loop behind a 4-method `Pins` interface. |
| `firmware/arduino` | Arduino | ~100 lines mapping `Pins` to TinyGo's `machine` package. |
| `sim` | desktop | Physics of boiler, pump, grinder, brewer piston, cup; fault injection; harnesses that run the controller (or the complete firmware via simulated pins) against it. |
| `cmd/coffeesim` | desktop | Watch a drink being made in the terminal. |
| `cmd/websim`, `web/` | browser | The visual simulator: `controller` + `sim` compiled to WebAssembly, drawn live. |

## Run it

```sh
go test ./...                              # 30+ scenarios, takes well under a second
go run ./cmd/coffeesim                     # cold start → doppio
go run ./cmd/coffeesim -drink espresso -warm
tinygo flash -target=arduino ./firmware/arduino
```

CI builds `coffee-machine.hex` for the Uno with TinyGo on every push.

## How a doppio is made

`controller.Doppio` is a fixed array of steps, run twice:

1. **heat** — wait for the boiler to reach 92 °C (bang-bang thermostat with hysteresis runs at all times)
2. **grind** — park the brewer under the chute, grind 9 g (time-dosed, calibrated at 1.5 g/s)
3. **tamp** — drive the piston to press, hold 0.5 s, back off to sealed
4. **extract** — wait for a cup, pump 30 ml measured by the flow meter
5. **eject** — drop the puck into the bin, return under the chute

## Safety

Checked on every tick, independent of the recipe:

- pump and brew valve are cut unless the chamber is sealed **and** a cup is present
- grinder is cut unless the chamber is under the chute
- boiler above 120 °C (welded relay) or an open/shorted thermistor **halts** the machine with everything off until power-cycled
- the H-bridge never sees both inputs high

Faults that abort a drink and clean up (eject the puck, park the brewer):
no water, no beans, no cup within 60 s, no flow (dead pump / empty tank),
heat timeout, brewer stuck, cancel button. Low water, low beans and a full
grounds bin refuse an order up front.

The tests in `sim/` exercise each of these, plus a randomized chaos test
(cups yanked, buttons mashed, supplies emptied) that asserts nothing is
ever spilled.

## Wiring (Arduino Uno)

| Pin | Direction | Connection |
|---|---|---|
| A0 | analog in | Boiler NTC 100 kΩ B3950 to GND, 4.7 kΩ pull-up to AREF/5 V |
| A1 | analog in | Brewer position potentiometer (0 V = fully down) |
| A2 | analog in | Button ladder: 10 kΩ pull-up; Espresso → GND, Doppio → 2.2 kΩ → GND, Cancel → 4.7 kΩ → GND |
| A3 | in, pull-up | Tank float switch, closed (low) = water low |
| A4 | in, pull-up | Bean hopper switch, closed (low) = beans low |
| A5 | in, pull-up | Grounds bin switch, closed (low) = bin full |
| D2 | in, pull-up | Flow meter pulses (5880 pulses/L, e.g. YF-S401) |
| D3 | out | Heater SSR |
| D4 | out | Grinder relay |
| D5 | out | Pump relay |
| D6 | out | Brew solenoid valve |
| D7 / D8 | out | Brewer motor H-bridge IN1 (up) / IN2 (down) |
| D9 | in, pull-up | Cup IR sensor, low = cup present |
| D10 / D11 / D12 | out | 74HC595 latch / data / clock for the panel LEDs |
| D13 | out | On-board LED, toggles with each status report |

Panel LEDs on the 74HC595 outputs Q0–Q6: ready, busy, error, water low,
beans low, bin full, need cup. Status is also printed on the serial port.

**Mains safety is not optional.** The heater must also have a hardware
thermal fuse/thermostat in series; firmware protection is a second line of
defence, not the first.

## Calibration

`controller.DefaultConfig` holds grind rate, temperature bands and
timeouts; `board.FlowPulsesPerLitre` the flow meter. Calibrate the grinder
by timing a known dose on a scale.
