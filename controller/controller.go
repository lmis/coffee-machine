package controller

// Fault describes why the machine refused or aborted a drink.
type Fault uint8

const (
	FaultNone Fault = iota
	FaultNoWater
	FaultNoBeans
	FaultBinFull
	FaultNoCup
	FaultBrewerStuck
	FaultHeatTimeout
	FaultNoFlow
	FaultOverheat
	FaultSensor
	FaultCancelled
	NumFaults
)

func (f Fault) String() string {
	switch f {
	case FaultNone:
		return "none"
	case FaultNoWater:
		return "no water"
	case FaultNoBeans:
		return "no beans"
	case FaultBinFull:
		return "grounds bin full"
	case FaultNoCup:
		return "no cup"
	case FaultBrewerStuck:
		return "brewer stuck"
	case FaultHeatTimeout:
		return "heat timeout"
	case FaultNoFlow:
		return "no flow"
	case FaultOverheat:
		return "overheat"
	case FaultSensor:
		return "temperature sensor"
	case FaultCancelled:
		return "cancelled"
	}
	return "?"
}

// Critical faults latch the machine off until it is power cycled.
func (f Fault) Critical() bool { return f == FaultOverheat || f == FaultSensor }

// Mode is the coarse state of the machine.
type Mode uint8

const (
	ModeIdle    Mode = iota // waiting for an order
	ModeBrewing             // running a recipe
	ModeCleanup             // recovering after an abort
	ModeHalted              // critical fault, everything off
)

func (m Mode) String() string {
	switch m {
	case ModeIdle:
		return "idle"
	case ModeBrewing:
		return "brewing"
	case ModeCleanup:
		return "cleanup"
	case ModeHalted:
		return "halted"
	}
	return "?"
}

// Config holds calibration and safety limits. These are fixed per
// machine; user-adjustable settings live in Prefs.
type Config struct {
	GrindRate       int32  // deci-g per second the grinder delivers
	HeatBand        int32  // deci-°C: heater switches on below setpoint-HeatBand
	ReadyBand       int32  // deci-°C: "hot enough" is setpoint-ReadyBand
	ExtractMinTemp  int32  // deci-°C below setpoint at which the pump pauses
	MaxTemp         int32  // deci-°C: above this the heater is cut and the machine halts
	MinValidTemp    int32  // deci-°C: below this the sensor is considered broken
	PosTolerance    int32  // percent
	TampHoldMs      uint32 // how long to hold tamping pressure
	MoveTimeoutMs   uint32 // max time for one brewer movement
	HeatTimeoutMs   uint32 // max time to reach brew temperature
	CupTimeoutMs    uint32 // max time to wait for a cup
	NoFlowMs        uint32 // abort if the flow meter is silent this long while pumping
	ExtractMaxMs    uint32 // max time for one extraction
	SettleMs        uint32 // pause after extraction to let the puck drip
	MinFlowProgress uint32 // deci-ml that must flow within NoFlowMs
}

// DefaultConfig is calibrated for the reference machine (and the simulator).
var DefaultConfig = Config{
	GrindRate:       15, // 1.5 g/s
	HeatBand:        5,
	ReadyBand:       10,
	ExtractMinTemp:  30,
	MaxTemp:         1200,
	MinValidTemp:    -100,
	PosTolerance:    1,
	TampHoldMs:      500,
	MoveTimeoutMs:   10000,
	HeatTimeoutMs:   300000,
	CupTimeoutMs:    60000,
	NoFlowMs:        4000,
	ExtractMaxMs:    240000,
	SettleMs:        1000,
	MinFlowProgress: 10,
}

// sanitize replaces values that would make the controller divide by zero
// or never make progress.
func (c *Config) sanitize() {
	if c.GrindRate <= 0 {
		c.GrindRate = DefaultConfig.GrindRate
	}
	if c.PosTolerance < 1 {
		c.PosTolerance = 1
	}
	if c.MinFlowProgress == 0 {
		c.MinFlowProgress = 1
	}
}

// Controller is a tick-driven state machine. Call Tick as often as you
// like (every 1-10 ms is good); it never blocks.
type Controller struct {
	cfg     Config
	prefs   Prefs
	recipes [NumRecipes]RecipeDef
	stats   Stats
	log     Log

	mode     Mode
	fault    Fault
	setpoint int32
	standby  bool

	active    Recipe
	brewing   bool // active holds the recipe being made
	step      int
	phase     uint8
	t0        uint32 // when the current phase started
	tAux      uint32 // auxiliary timer (cup wait, flow progress)
	flow0     uint32 // flow meter reading at start of a pour
	flowCk    uint32 // flow meter reading at last progress check
	drinkFlow uint32 // flow meter reading when the drink started

	loaded      bool // brewer chamber contains grounds
	stepStarted bool
	heaterWasOn bool
	moveT0      uint32
	moveDir     int8
	moving      bool
	prevBtn     Button
	pending     Button // virtual button press from the console

	lastActivity uint32
	schedWas     bool

	// Stats bookkeeping.
	lastTick  uint32
	ticked    bool
	lastFlow  uint32
	heaterMs  uint32
	pumpMs    uint32
	shotPump  uint32 // ms of pumping in the current shot
	shotTemp  int32  // sum of boiler temperatures while pumping
	shotTicks int32

	drinksMade uint32
}

// New returns a controller with the given calibration and preferences.
func New(cfg Config, p Prefs) *Controller {
	c := &Controller{}
	c.Init(&cfg, &p)
	return c
}

// Init prepares a controller in place, without allocating; the firmware
// keeps it in static memory.
func (c *Controller) Init(cfg *Config, p *Prefs) {
	*c = Controller{}
	c.cfg = *cfg
	c.cfg.sanitize()
	c.prefs = *p
	c.prefs.Validate()
	c.setpoint = c.prefs.BrewTemp
	c.recipes = DefaultRecipes
}

// Recipes returns the recipe slots for editing in place; call
// RecipeChanged afterwards.
func (c *Controller) Recipes() *[NumRecipes]RecipeDef { return &c.recipes }

// RecipeChanged validates slot id after an edit and logs it. It reports
// whether any value had to be clamped.
//
//go:noinline
func (c *Controller) RecipeChanged(now uint32, id RecipeID) bool {
	if id >= NumRecipes {
		return false
	}
	clamped := c.recipes[id].Validate()
	c.event(now, EvRecipe, uint8(id), 0)
	return clamped
}

// Mode reports the current mode.
func (c *Controller) Mode() Mode { return c.mode }

// Fault reports the last fault (FaultNone after a successful drink).
func (c *Controller) Fault() Fault { return c.fault }

// Standby reports whether the machine is in standby (heater off).
func (c *Controller) Standby() bool { return c.standby }

// Recipe reports the recipe being made, or nil.
func (c *Controller) Recipe() *Recipe {
	if !c.brewing {
		return nil
	}
	return &c.active
}

// CurrentStep reports the step being executed.
func (c *Controller) CurrentStep() Step {
	if !c.brewing || c.step >= MaxSteps {
		return Step{}
	}
	return c.active.Steps[c.step]
}

// StepIndex reports the index of the step being executed.
func (c *Controller) StepIndex() int { return c.step }

// Setpoint reports the boiler target temperature in deci-°C.
func (c *Controller) Setpoint() int32 { return c.setpoint }

// DrinksMade counts drinks completed since power-up.
func (c *Controller) DrinksMade() uint32 { return c.drinksMade }

// Prefs returns the current preferences. Copy them before changing.
func (c *Controller) Prefs() *Prefs { return &c.prefs }

// SetPrefs validates and applies new preferences. It reports whether any
// value had to be clamped.
//
//go:noinline
func (c *Controller) SetPrefs(now uint32, p *Prefs) (clamped bool) {
	c.prefs = *p
	return c.PrefsChanged(now)
}

// PrefsChanged validates preferences edited in place through Prefs() and
// applies them; it reports whether any value had to be clamped. Editing in
// place avoids copying the struct, which is costly on an 8-bit CPU.
//
//go:noinline
func (c *Controller) PrefsChanged(now uint32) (clamped bool) {
	clamped = c.prefs.Validate()
	if !c.brewing {
		c.setpoint = c.prefs.BrewTemp
	}
	c.event(now, EvPrefs, 0, 0)
	return clamped
}

// Stats returns the lifetime counters.
func (c *Controller) Stats() *Stats { return &c.stats }

// SetStats restores counters loaded from storage.
func (c *Controller) SetStats(s *Stats) { c.stats = *s }

// Log returns the event log.
func (c *Controller) Log() *Log { return &c.log }

// Boot records why the controller started. Call it once, before the
// first Tick.
func (c *Controller) Boot(reason BootReason) {
	inc16(&c.stats.Boots)
	if reason == BootWatchdog {
		inc16(&c.stats.WatchdogResets)
	}
	c.event(0, EvBoot, uint8(reason), 0)
}

// Press acts as if a front-panel button had been pressed; the console
// uses it. It takes effect on the next Tick.
func (c *Controller) Press(b Button) { c.pending = b }

// SetStandby puts the machine into or out of standby, as the console asks.
func (c *Controller) SetStandby(now uint32, on bool) {
	if on {
		c.toStandby(now, ReasonConsole)
	} else {
		c.wake(now, ReasonConsole)
	}
}

func (c *Controller) event(now uint32, code EventCode, a uint8, b int16) {
	c.log.Add(Event{T: now, Code: code, A: a, B: b})
}

func (c *Controller) countFault(f Fault) {
	if f < NumFaults {
		inc16(&c.stats.Faults[f])
	}
}

// Order starts a recipe. It returns false (and sets Fault) if the machine
// cannot make it right now.
func (c *Controller) Order(now uint32, id RecipeID, in *Readings) bool {
	if c.mode != ModeIdle || id >= NumRecipes {
		return false
	}
	c.wake(now, ReasonButton)
	grinds := c.recipes[id].Pucks > 0
	f := FaultNone
	switch {
	case in.WaterLow:
		f = FaultNoWater
	case grinds && in.BeansLow:
		f = FaultNoBeans
	case grinds && in.GroundsBinFull:
		f = FaultBinFull
	}
	if f != FaultNone {
		c.fault = f
		c.countFault(f)
		c.event(now, EvRefused, uint8(f), int16(id))
		return false
	}
	c.fault = FaultNone
	Build(id, &c.recipes[id], &c.prefs, &c.active)
	c.brewing = true
	c.step = 0
	c.mode = ModeBrewing
	c.stepStarted = false
	c.drinkFlow = in.FlowTotal
	c.event(now, EvOrder, uint8(id), 0)
	return true
}

// Tick advances the state machine. now is a free-running millisecond
// clock (wrap-around is fine). in is read, out is fully overwritten.
func (c *Controller) Tick(now uint32, in *Readings, out *Commands) {
	*out = Commands{}

	// --- Safety first: these checks run no matter what. ---
	if in.BoilerTemp > c.cfg.MaxTemp {
		c.halt(now, FaultOverheat)
	} else if in.BoilerTemp < c.cfg.MinValidTemp {
		c.halt(now, FaultSensor)
	}
	if c.mode == ModeHalted {
		out.LedError = true
		c.account(now, in, out)
		return
	}

	c.buttons(now, in)
	c.power(now, in)

	switch c.mode {
	case ModeBrewing:
		c.brew(now, in, out)
	case ModeCleanup:
		c.cleanup(now, in, out)
	}
	if c.mode != ModeIdle {
		c.lastActivity = now
	}

	// Boiler thermostat (bang-bang with hysteresis); off in standby.
	if !c.standby {
		if in.BoilerTemp < c.setpoint-c.cfg.HeatBand {
			out.Heater = true
		} else if in.BoilerTemp < c.setpoint && c.heaterWasOn {
			out.Heater = true
		}
	}
	c.heaterWasOn = out.Heater

	// Interlocks: never let water out unless the chamber is sealed and a
	// cup is waiting, never grind unless the chamber is under the chute.
	sealed := in.BrewerPos >= PosClose-c.cfg.PosTolerance
	if !sealed || !in.CupPresent {
		out.Pump = false
		out.BrewValve = false
	}
	if abs(in.BrewerPos-PosReceive) > c.cfg.PosTolerance {
		out.Grinder = false
	}

	// Panel.
	hot := in.BoilerTemp >= c.setpoint-c.cfg.ReadyBand
	out.LedReady = c.mode == ModeIdle && !c.standby && hot && !in.WaterLow && !in.BeansLow && !in.GroundsBinFull
	out.LedBusy = c.mode == ModeBrewing || c.mode == ModeCleanup
	out.LedError = c.fault != FaultNone && c.fault != FaultCancelled
	out.LedWaterLow = in.WaterLow
	out.LedBeansLow = in.BeansLow
	out.LedBinFull = in.GroundsBinFull
	out.LedNeedCup = c.mode == ModeBrewing && !in.CupPresent
	out.LedStandby = c.standby

	c.account(now, in, out)
}

// account updates the running-time and water statistics.
func (c *Controller) account(now uint32, in *Readings, out *Commands) {
	if c.ticked {
		dt := now - c.lastTick
		if out.Heater {
			c.heaterMs += dt
		}
		if out.Pump {
			c.pumpMs += dt
		}
		add32(&c.stats.WaterDeciMl, in.FlowTotal-c.lastFlow)
	}
	for c.heaterMs >= 1000 {
		c.heaterMs -= 1000
		add32(&c.stats.HeaterSec, 1)
	}
	for c.pumpMs >= 1000 {
		c.pumpMs -= 1000
		add32(&c.stats.PumpSec, 1)
	}
	c.lastTick, c.lastFlow, c.ticked = now, in.FlowTotal, true
}

func (c *Controller) buttons(now uint32, in *Readings) {
	b := in.Button
	pressed := BtnNone
	if b != c.prevBtn {
		pressed = b
	}
	c.prevBtn = b
	if c.pending != BtnNone {
		pressed, c.pending = c.pending, BtnNone
	}
	if pressed == BtnNone {
		return
	}
	c.lastActivity = now
	switch {
	case pressed == BtnCancel:
		switch {
		case c.mode == ModeBrewing:
			c.abort(now, FaultCancelled)
		case c.mode == ModeIdle && c.standby:
			c.wake(now, ReasonButton)
		case c.mode == ModeIdle:
			c.toStandby(now, ReasonButton)
		}
	case pressed >= BtnEspresso && pressed < BtnEspresso+Button(NumRecipes):
		c.Order(now, RecipeID(pressed-BtnEspresso), in)
	}
}

// power handles the warm-up schedule and the idle timeout.
func (c *Controller) power(now uint32, in *Readings) {
	want := in.ClockOK && c.prefs.WantHot(in.Clock)
	if want && !c.schedWas {
		c.wake(now, ReasonSchedule)
	}
	c.schedWas = want
	if want {
		c.lastActivity = now
	}
	idle := c.prefs.IdleOffMin
	if !c.standby && c.mode == ModeIdle && idle > 0 && now-c.lastActivity > uint32(idle)*60000 {
		c.toStandby(now, ReasonIdle)
	}
}

func (c *Controller) toStandby(now uint32, r Reason) {
	if c.standby || c.mode != ModeIdle {
		return
	}
	c.standby = true
	c.event(now, EvStandby, uint8(r), 0)
}

func (c *Controller) wake(now uint32, r Reason) {
	c.lastActivity = now
	if !c.standby {
		return
	}
	c.standby = false
	c.event(now, EvWake, uint8(r), 0)
}

func (c *Controller) halt(now uint32, f Fault) {
	if c.mode == ModeHalted {
		return
	}
	c.mode = ModeHalted
	c.fault = f
	c.brewing = false
	c.countFault(f)
	c.event(now, EvHalt, uint8(f), 0)
}

func (c *Controller) abort(now uint32, f Fault) {
	c.fault = f
	c.countFault(f)
	c.event(now, EvAbort, uint8(f), 0)
	c.mode = ModeCleanup
	c.brewing = false
	c.enterPhase(now, 0)
	c.moving = false
}

func (c *Controller) enterPhase(now uint32, p uint8) {
	c.phase = p
	c.t0 = now
}

func (c *Controller) nextStep(now uint32) {
	c.step++
	c.enterPhase(now, 0)
	c.stepStarted = false
}

// moveTo drives the brewer motor towards target. It returns true once
// the brewer is there. Stuck motors abort the recipe.
func (c *Controller) moveTo(now uint32, target int32, in *Readings, out *Commands) bool {
	d := target - in.BrewerPos
	var dir int8
	if d > 0 {
		dir = 1
	} else if d < 0 {
		dir = -1
	}
	// Drive until we hit the target exactly (or just overshoot it), then
	// accept anything within tolerance. This parks the piston dead-center
	// without hunting back and forth.
	if c.moving && (dir == 0 || dir != c.moveDir) {
		c.moving = false
	}
	if !c.moving && abs(d) <= c.cfg.PosTolerance {
		out.BrewerMotor = 0
		return true
	}
	if !c.moving {
		c.moving = true
		c.moveDir = dir
		c.moveT0 = now
	}
	if now-c.moveT0 > c.cfg.MoveTimeoutMs {
		c.moving = false
		if c.mode == ModeCleanup {
			c.halt(now, FaultBrewerStuck)
		} else {
			c.abort(now, FaultBrewerStuck)
		}
		return false
	}
	out.BrewerMotor = c.moveDir
	return false
}

// pour runs the pump until arg deci-ml have flowed, with all the checks
// for flow, temperature and the cup. It returns true when done.
func (c *Controller) pour(now uint32, arg int32, in *Readings, out *Commands) bool {
	switch c.phase {
	case 0: // wait for a cup
		if in.CupPresent {
			c.flow0 = in.FlowTotal
			c.flowCk = in.FlowTotal
			c.tAux = now
			c.shotPump, c.shotTemp, c.shotTicks = 0, 0, 0
			c.enterPhase(now, 1)
		} else if now-c.t0 > c.cfg.CupTimeoutMs {
			c.abort(now, FaultNoCup)
		}
		return false
	case 1:
		if in.FlowTotal-c.flow0 >= uint32(arg) {
			c.enterPhase(now, 2)
			return false
		}
		if now-c.t0 > c.cfg.ExtractMaxMs {
			c.abort(now, FaultNoFlow)
			return false
		}
		// Cup pulled away mid-pour: pause and wait for it to return.
		if !in.CupPresent {
			c.tAux = now
			c.flowCk = in.FlowTotal
			return false
		}
		// Let the boiler catch up if cold water dragged it down.
		if in.BoilerTemp < c.setpoint-c.cfg.ExtractMinTemp {
			c.tAux = now
			c.flowCk = in.FlowTotal
			return false
		}
		if in.FlowTotal-c.flowCk >= c.cfg.MinFlowProgress {
			c.flowCk = in.FlowTotal
			c.tAux = now
		} else if now-c.tAux > c.cfg.NoFlowMs {
			if in.WaterLow {
				c.abort(now, FaultNoWater)
			} else {
				c.abort(now, FaultNoFlow)
			}
			return false
		}
		out.Pump = true
		out.BrewValve = true
		c.shotPump += now - c.lastTick
		c.shotTemp += in.BoilerTemp
		c.shotTicks++
		return false
	case 2: // let it drip
		return now-c.t0 >= c.cfg.SettleMs
	}
	return false
}

func (c *Controller) brew(now uint32, in *Readings, out *Commands) {
	if c.step >= MaxSteps || c.active.Steps[c.step].Op == OpEnd {
		id := c.active.ID
		c.mode = ModeIdle
		c.brewing = false
		c.drinksMade++
		inc16(&c.stats.Drinks[id])
		poured := in.FlowTotal - c.drinkFlow
		if poured > 32767 {
			poured = 32767
		}
		c.event(now, EvDone, uint8(id), int16(poured))
		return
	}
	st := c.active.Steps[c.step]
	if !c.stepStarted {
		c.stepStarted = true
		c.enterPhase(now, 0)
		c.event(now, EvStep, uint8(st.Op), int16(st.Arg))
	}
	elapsed := now - c.t0

	switch st.Op {
	case OpHeat:
		c.setpoint = st.Arg
		if in.BoilerTemp >= st.Arg-c.cfg.ReadyBand {
			c.nextStep(now)
		} else if elapsed > c.cfg.HeatTimeoutMs {
			c.abort(now, FaultHeatTimeout)
		}

	case OpGrind:
		switch c.phase {
		case 0: // bring the chamber under the chute
			if c.moveTo(now, PosReceive, in, out) {
				c.enterPhase(now, 1)
			}
		case 1:
			c.loaded = true
			if in.BeansLow {
				c.abort(now, FaultNoBeans)
				return
			}
			grindMs := uint32(st.Arg) * 1000 / uint32(c.cfg.GrindRate)
			if elapsed >= grindMs {
				add32(&c.stats.GroundDeciG, uint32(st.Arg))
				c.nextStep(now)
				return
			}
			out.Grinder = true
		}

	case OpTamp:
		switch c.phase {
		case 0:
			if c.moveTo(now, PosPress, in, out) {
				c.enterPhase(now, 1)
			}
		case 1:
			if elapsed >= c.cfg.TampHoldMs {
				c.enterPhase(now, 2)
			}
		case 2:
			if c.moveTo(now, PosClose, in, out) {
				c.nextStep(now)
			}
		}

	case OpExtract:
		if c.pour(now, st.Arg, in, out) {
			ds := c.shotPump / 100
			if ds > 0xffff {
				ds = 0xffff
			}
			var avg int32
			if c.shotTicks > 0 {
				avg = c.shotTemp / c.shotTicks
			}
			c.stats.addShot(uint16(ds), avg)
			c.event(now, EvShot, uint8(c.active.ID), int16(ds))
			c.nextStep(now)
		}

	case OpHotWater:
		// Phases 0-2 pour (after sealing the empty chamber), 10 seals,
		// 11 returns the brewer under the chute.
		switch {
		case c.phase == 0 && !c.moving && abs(in.BrewerPos-PosClose) > c.cfg.PosTolerance:
			c.phase = 10
		case c.phase == 10:
			if c.moveTo(now, PosClose, in, out) {
				c.enterPhase(now, 0)
			}
		case c.phase == 11:
			if c.moveTo(now, PosReceive, in, out) {
				c.nextStep(now)
			}
		default:
			if c.pour(now, st.Arg, in, out) {
				c.enterPhase(now, 11)
			}
		}

	case OpEject:
		switch c.phase {
		case 0:
			if c.moveTo(now, PosRelease, in, out) {
				if c.loaded {
					add32(&c.stats.Pucks, 1)
				}
				c.loaded = false
				c.enterPhase(now, 1)
			}
		case 1:
			if c.moveTo(now, PosReceive, in, out) {
				c.nextStep(now)
			}
		}

	default:
		c.nextStep(now)
	}
}

// cleanup leaves the brewer empty and parked under the chute.
func (c *Controller) cleanup(now uint32, in *Readings, out *Commands) {
	switch c.phase {
	case 0:
		if !c.loaded {
			c.enterPhase(now, 1)
			return
		}
		if c.moveTo(now, PosRelease, in, out) {
			add32(&c.stats.Pucks, 1)
			c.loaded = false
			c.enterPhase(now, 1)
		}
	case 1:
		if c.moveTo(now, PosReceive, in, out) {
			c.mode = ModeIdle
			c.setpoint = c.prefs.BrewTemp
			c.event(now, EvCleaned, 0, 0)
		}
	}
}

func abs(x int32) int32 {
	if x < 0 {
		return -x
	}
	return x
}
