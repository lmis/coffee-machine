# coffee-machine

A bean-to-cup espresso machine that lives entirely in software, written in
Go. It has the firmware a real one would run, a touchscreen, and a physics
model of the boiler, pump, grinder and brewer to run them against. You can
use it in the browser or in a terminal.

It makes a **doppio** (18 g, 60 ml, brewed at 91–93 °C) and five other
drinks, all renamable and editable. It has a weekly warm-up schedule with
proper time zones and daylight saving, standby, an event log, lifetime
stats, and a watchdog that recovers from firmware crashes. You can break
the pump, the heater, the brewer or the thermistor and watch it cope.

![The touchscreen](docs/screens/touch-1-home-heating.png)
![The browser test bench making a doppio](docs/screens/01-doppio-brewing.png)

The code is real firmware, not a mock-up. The controller is written for an
8-bit Arduino Uno and builds with TinyGo to 29.0 KB of the Uno's 32 KB
flash and 1.2 KB of its 2 KB RAM, with no heap. The touchscreen code builds
for a Raspberry Pi Pico. The simulator runs exactly that code against
simulated pins, EEPROM, clock and serial port.

## Run it

```sh
web/build.sh && python3 -m http.server -d web 8000   # the browser bench: open http://localhost:8000
go run ./cmd/coffeesim -drink americano              # watch a drink in the terminal
go test ./...                                        # unit tests and the behaviour spec, about 30 s
```

In the browser bench:
- tap the touchscreen or the hard buttons to order
- edit settings, recipes and the schedule
- type console commands (`help` lists them)
- skip ahead in time, pull the cup away, drain the tank, or crash the firmware

CI runs the tests, builds both firmwares with TinyGo on every push, and
checks that the generated touchscreen assets are up to date.

## Behaviour spec

`spec/` pins down what the machine does, so the implementation behind it can
be refactored, rewritten or replaced:

```sh
go test ./spec                       # the whole spec, about 30 s
go test ./spec -run Golden -update   # accept an intended change, then review git diff spec/testdata
```

- **Observed only at the edges.** The tests check:
  - what ends up in the cup, temperatures, spills, supplies and the output pins
  - the front-panel lights
  - the serial protocol between the two boards (exact)
  - the console
  - the touchscreen, by button label
  - persistence through power cuts, the watchdog, the clock and DST
- **One adapter.** `spec/rig_test.go` is the only file that knows how the
  current code is built. To test a rewrite, reimplement `Rig` on top of it
  and leave the other files alone.
- **Two layers:**
  - semantic tests with tolerances (`spec_*_test.go`, about 120 cases)
  - golden transcripts of canonical sessions (`spec/testdata/`) that fail on
    any change
- **Not locked, on purpose:**
  - what the firmware reports before its first 10 ms tick after power-on
  - sub-tick timing
  - how often the touchscreen polls
  - the touchscreen's layout, colours and on-screen text other than button labels
  - protocol lines longer than 40 characters
  - the simulator's own physics constants, which are the test world rather
    than the machine

## Layout

| Package | Runs on | What |
|---|---|---|
| `controller` | Arduino + desktop | The brain: tick-driven state machine, recipes, thermostat, standby and schedules, interlocks, faults, event log, stats. Integers only, no allocation. |
| `board` | Arduino + desktop | Electrical layer and main loop: sensor decoding, resistor-ladder buttons, EEPROM persistence, compact serial protocol, watchdog kicks. All behind a small `Pins` interface. |
| `board/human` | desktop, browser | Translates readable commands (`set temp 93.5`) to the compact protocol and the replies back to text. |
| `firmware/arduino` | Arduino | Pin map, watchdog, EEPROM and DS3231 clock drivers. |
| `sim` | desktop | Physics of boiler, pump, grinder, brewer, cup; fault injection; `Bench` runs the whole firmware on simulated pins, EEPROM, clock and watchdog. Every test and both front ends use it. |
| `spec` | desktop | The behaviour spec: integration tests at the machine's edges, plus golden transcripts. |
| `cmd/coffeesim` | desktop | Terminal simulator. |
| `cmd/coffeeterm` | desktop | Serial terminal for a real machine. |
| `ui` | Pico, browser | The touchscreen app: parses the protocol, lays out screens, turns taps into commands. |
| `ui/gfx` | Pico, browser | Anti-aliased renderer into a 320×240 RGB565 frame: hairline outlines, rounded shapes, rings, 4-bit alpha text and icons. |
| `firmware/touch-pico` | Pico | Display (ILI9341 over SPI), touch (XPT2046) and UART wiring; sends only changed rows to the panel. |
| `cmd/fontgen` | desktop | Pre-renders the Go fonts and the line icons (signed distance functions) into `ui/gfx/assets.bin`. |
| `cmd/websim`, `web/` | browser | The test bench page: firmware, touchscreen and physics compiled to WebAssembly. |

## Touchscreen

A second board keeps the safety-critical Uno small and unchanged. A
Raspberry Pi Pico drives a 2.8″ 320×240 ILI9341 display with an XPT2046
resistive touch panel (about $15 together). It talks to the Uno over the
same serial protocol as the console: it polls status twice a second, reads
the streamed events, and sends a command for each tap.

The design is meant to read like an instrument panel, not a kiosk:
near-black neutral surfaces, 1 px hairline borders, thin line icons, a
regular-weight display face, and a single brass accent for the selected
drink, the progress ring and switches. Status colours appear only on small
dots and outlines.

Rendering happens in RAM on the Pico. Text is anti-aliased from glyphs
pre-rendered out of the Go fonts, and icons are drawn at build time from
signed distance functions. Only rows that changed are sent over SPI.

| | |
|---|---|
| ![Home](docs/screens/touch-1-home-heating.png) | ![Brewing](docs/screens/touch-2-brewing.png) |
| ![Done](docs/screens/touch-3-doppio-ready.png) | ![Needs a cup](docs/screens/touch-4-place-cup.png) |
| ![Settings](docs/screens/touch-5-settings.png) | ![Standby](docs/screens/touch-6-standby.png) |
| ![Stats](docs/screens/touch-7-stats.png) | ![Recipes](docs/screens/touch-10-recipes.png) |
| ![Editing a recipe](docs/screens/touch-8-recipe-edit.png) | ![Typing a name](docs/screens/touch-9-keyboard.png) |
| ![Renamed drink on the home screen](docs/screens/touch-11-home-cortado.png) | ![Type and icons](docs/screens/touch-specimen.png) |

`sim.Panel` connects the same UI code to the simulated Uno's serial port.
The tests tap real screen coordinates and check what the machine does, and
the web bench shows the screen live and clickable.

Wiring (Pico):

| Pico | Connection |
|---|---|
| GP18 / GP19 / GP16 | SPI0 SCK / MOSI / MISO to the display |
| GP17 / GP20 / GP21 / GP22 | display CS / DC / RESET / backlight |
| GP10 – GP14 | touch CLK / CS / DIN / DOUT / IRQ |
| GP8 (TX) | Uno D0 (RX) |
| GP9 (RX) | Uno D1 (TX) through a 1 kΩ / 2 kΩ divider (5 V to 3.3 V) |
| VSYS / GND | Uno 5 V / GND |

Touch calibration constants are at the top of
`firmware/touch-pico/main.go`; the Pico prints raw touch readings on its USB
serial port to help adjust them.

## Recipes

There are six recipe slots, one per hard button and touchscreen tile. Each
slot has a name and its own settings, all editable:

| Field | Range |
|---|---|
| name | 1–12 characters |
| pucks | 0–2 (0 = hot water only) |
| shot | 10–150 ml per puck (scaled by the global shot size) |
| hot water | none or 10–300 ml, added after the coffee |
| dose | 7–11 g per puck, or "default" to use the global setting |
| temperature | 85–96 °C, or "default" |

```
recipes
recipe 3 name Cortado
recipe 3 pucks 2
recipe 3 shot 40
recipe 3 temp 94
recipe 3 dose default
recipe 3 reset            # back to the factory recipe and name
brew cortado              # or brew 3
```

The touchscreen edits them under Settings › Recipes, with − and + controls
and an on-screen keyboard for names. The web bench has a table that sends
the same commands. On the Uno, only the numbers are held in RAM (54 bytes);
names stay in EEPROM and are streamed out on request. Every value is
range-checked by the controller, whoever sent it. Stats are counted per
slot.

![Recipe editor](docs/screens/touch-8-recipe-edit.png)
![Keyboard](docs/screens/touch-9-keyboard.png)

## Factory drinks

| Drink | Pucks | Coffee | Volume |
|---|---|---|---|
| espresso | 1 | 9 g | 30 ml |
| doppio | 2 | 18 g | 60 ml |
| ristretto | 1 | 9 g | 18 ml |
| lungo | 1 | 9 g | 80 ml |
| americano | 2 | 18 g | 60 ml + 120 ml hot water |
| hot water | 0 | none | 200 ml |

The chamber holds one 9 g puck, so double drinks are two brew cycles into
the same cup. Brew temperature, dose per puck and shot size (70–150 %) are
settings; every recipe is built from them when ordered.

## Settings and schedules

Stored in EEPROM with a checksum. Out-of-range values are clamped, and a
corrupt store falls back to defaults.

```
set temp 93.5        85.0 – 96.0 °C
set dose 9.5         7.0 – 11.0 g per puck
set shot 110         70 – 150 % of each recipe's volume
set idle 30          minutes idle before standby, 0 = never
sched 1 weekdays 06:45 09:00     up to 4 slots; days as weekdays|weekend|daily|MTWTF--
time mon 07:30       set the real-time clock
```

The machine heats 5 minutes before a scheduled slot, stays on through it,
then goes to standby after the idle timeout. Cancel while idle toggles
standby; any drink button wakes it. Without a clock module, schedules are
off and everything else still works.

### Time zones and daylight saving

The DS3231 clock keeps **UTC**, which never jumps. The Uno works out local
time from a zone setting: a standard offset plus a DST rule.

```
zone +01:00 eu      # Berlin, Paris: last Sunday of March to last Sunday of October
zone -05:00 us      # New York: second Sunday of March to first Sunday of November
zone +09:00 none    # Tokyo
time sync           # set the clock from the computer or browser you're using
time 2026-12-01 07:30   # or set it by local date and time
```

Schedules use local time, so the 06:45 warm-up stays at 06:45 across the
change without anyone touching the clock. The rules are integer
arithmetic, a few hundred bytes on the Uno. Tests check them against Go's
time-zone database every half hour for four years in five zones, and run
the full firmware through a real spring-forward. Southern-hemisphere rules
are not built in. Use a fixed offset there and adjust it twice a year.

![Settings](docs/screens/04-settings.png)
![Overnight standby, then the schedule wakes it](docs/screens/10-schedule-wakes-dark.png)

## Logging and stats

The controller records small binary events (8 bytes each) in a 16-entry
ring: boot, order, step, shot, done, abort, halt, standby, wake, settings
changed. They stream out of the serial port as they happen. Boots, aborts
and halts are also written to a 16-entry fault log in EEPROM, so they survive
power cuts.

Lifetime stats live in EEPROM, saved after every drink and every fault, in
two alternating slots so a power cut mid-save loses at most one update.
They count drinks per recipe, shots, extraction time (min/avg/max), average
brew temperature, water, coffee ground, pucks, heater and pump time, boots,
watchdog resets and faults by type. Only changed bytes are written: about
20 EEPROM writes per drink.

![Stats](docs/screens/07-stats.png)
![Console: stats and the persistent fault log](docs/screens/08-console-stats-log.png)

## Crashes and the watchdog

A panic under TinyGo on AVR disables interrupts and sleeps forever, with the
pins frozen. If the heater was on, it stays on. So:

- the ATmega's hardware watchdog reboots the chip if the main loop stops
  checking in for 0.5 s; boot switches every output off first
- the reset cause (power-on, watchdog, brown-out, reset button) is read and
  logged, and watchdog resets are counted
- the firmware never allocates (it builds with `-gc=none`), and configuration
  is sanitised so nothing can divide by zero
- I²C to the clock has timeouts, so a missing or stuck module can't hang the
  loop

`sim.Bench` can freeze the firmware mid-brew. The tests check that the
outputs drop within 0.5 s, that the reboot is logged and that the next drink
works. With the watchdog removed, the boiler runs away past 140 °C, which is
why it's there.

![Firmware crashed with the heater on](docs/screens/11-crashed-heater-frozen.png)
![Watchdog reboot in the log](docs/screens/12-watchdog-reboot-console.png)
![Without a watchdog](docs/screens/14-no-watchdog-runaway.png)

## Serial protocol

String literals cost RAM on AVR, and a readable console alone needed more
than the Uno has. So the machine speaks a compact protocol at 9600 baud,
and `board/human` translates on whatever is on the other end: the
simulator, `coffeeterm`, or a touchscreen board. Commands are one letter
and decimal numbers, for example `P 0 935` (set temp 93.5), `b 1` (brew
doppio) or `s` (status). Replies are data lines and `K` or `X code`, and
events stream as `E t code a b`. The full list is in `board/console.go`.
Prefix a line with `!` in any terminal to send it raw.

Highlights: `s` status, `t` stats, `l` fault log, `p` settings, `r`
recipes, `P field value` settings, `W id field value` recipe, `N id name`
rename, `F id` factory recipe, `S n days from to` schedule, `c [utc]` clock,
`b id` brew, `x` cancel, `o 0|1` standby.

## Hardware

Nothing here has been built. The sections below describe the machine the
firmware is written for, in case anyone does. A realistic route is a
second-hand bean-to-cup machine whose control board is replaced: it
supplies the brew unit, grinder, pump and thermoblock. Expect firmware
changes for the donor's brew-unit switches, a PID loop for a fast
thermoblock, and sensor calibration. Mains, water and 15 bar together
deserve respect.

```sh
tinygo flash -target=arduino -gc=none ./firmware/arduino
tinygo flash -target=pico ./firmware/touch-pico
go run ./cmd/coffeeterm -port /dev/ttyACM0  # talk to a machine over USB serial
go run ./cmd/fontgen                        # regenerate touchscreen fonts and icons
```

### Safety

Checked on every tick, independent of the recipe:

- pump and brew valve are cut unless the chamber is sealed **and** a cup is present
- grinder is cut unless the chamber is under the chute
- boiler above 120 °C (welded relay) or an open/shorted thermistor **halts** the machine with everything off until power-cycled
- the H-bridge never sees both inputs high

A drink aborts and cleans up (ejects the puck, parks the brewer) on: no
water, no beans, no cup within 60 s, no flow, heat timeout, stuck brewer,
or cancel. Low water, low beans or a full bin refuse an order up front
(hot water needs neither beans nor bin).

**Mains safety is not optional.** The heater must also have a hardware
thermal fuse or thermostat in series; firmware protection is a second line of
defence, not the first.

### Wiring (Arduino Uno)

| Pin | Direction | Connection |
|---|---|---|
| A0 | analog in | Boiler NTC 100 kΩ B3950 to GND, 4.7 kΩ pull-up |
| A1 | analog in | Brewer position potentiometer (0 V = fully down) |
| A2 | analog in | Button ladder, 10 kΩ pull-up; to GND via Espresso 0 Ω, Doppio 1 k, Ristretto 2.2 k, Lungo 3.9 k, Americano 6.8 k, Hot water 12 k, Cancel/Power 22 k |
| A3 | analog in | Supply switches, 10 kΩ pull-up; beans-low switch via 4.7 k, bin-full switch via 10 k |
| A4 / A5 | I²C | DS3231 real-time clock (SDA / SCL), holding UTC |
| D2 | in, pull-up | Flow meter pulses (5880 pulses/L, e.g. YF-S401) |
| D3 | out | Heater SSR |
| D4 | out | Grinder relay |
| D5 | out | Pump relay |
| D6 | out | Brew solenoid valve |
| D7 / D8 | out | Brewer motor H-bridge IN1 (up) / IN2 (down) |
| D9 | in, pull-up | Cup IR sensor, low = cup present |
| D10 / D11 / D13 | out | 74HC595 latch / data / clock for the 8 panel LEDs |
| D12 | in, pull-up | Tank float switch, low = water low |
| D0 / D1 | UART | Serial console, 9600 baud (USB) |

Panel LEDs on the 74HC595 Q0–Q7: ready, busy, error, water low, beans low,
bin full, need cup, standby.

### Calibration

`controller.DefaultConfig` holds grind rate, temperature bands and
timeouts; `board.FlowPulsesPerLitre` the flow meter. Calibrate the grinder
by timing a known dose on a scale.

## Screenshots

All in `docs/screens/`. The touchscreen ones regenerate with
`SCREENSHOTS=$PWD/docs/screens go test ./spec ./ui/gfx`.
