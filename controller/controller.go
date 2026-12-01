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

// Config holds calibration and safety limits.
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
	ExtractMaxMs:    90000,
	SettleMs:        1000,
	MinFlowProgress: 10,
}

// Controller is a tick-driven state machine. Call Tick as often as you
// like (every 1-10 ms is good); it never blocks.
type Controller struct {
	cfg Config

	mode     Mode
	fault    Fault
	setpoint int32

	recipe *Recipe
	step   int
	phase  uint8
	t0     uint32 // when the current phase started
	tAux   uint32 // auxiliary timer (cup wait, flow progress)
	flow0  uint32 // flow meter reading at start of extraction
	flowCk uint32 // flow meter reading at last progress check

	loaded      bool // brewer chamber contains grounds
	stepStarted bool
	heaterWasOn bool
	moveT0      uint32
	moveDir     int8
	moving      bool
	prevBtn     uint8

	drinksMade uint32
}

// New returns a controller with the boiler setpoint at brew temperature.
func New(cfg Config) *Controller {
	return &Controller{cfg: cfg, setpoint: BrewTemp}
}

// Mode reports the current mode.
func (c *Controller) Mode() Mode { return c.mode }

// Fault reports the last fault (FaultNone after a successful drink).
func (c *Controller) Fault() Fault { return c.fault }

// Recipe reports the recipe being made, or nil.
func (c *Controller) Recipe() *Recipe { return c.recipe }

// CurrentStep reports the step being executed.
func (c *Controller) CurrentStep() Step {
	if c.recipe == nil || c.step >= MaxSteps {
		return Step{}
	}
	return c.recipe.Steps[c.step]
}

// StepIndex reports the index of the step being executed.
func (c *Controller) StepIndex() int { return c.step }

// Setpoint reports the boiler target temperature in deci-°C.
func (c *Controller) Setpoint() int32 { return c.setpoint }

// DrinksMade counts drinks completed since power-up.
func (c *Controller) DrinksMade() uint32 { return c.drinksMade }

// Order starts a recipe, as if its button had been pressed. It returns
// false (and sets Fault) if the machine cannot make it right now.
func (c *Controller) Order(r *Recipe, in *Readings) bool {
	if c.mode != ModeIdle {
		return false
	}
	switch {
	case in.WaterLow:
		c.fault = FaultNoWater
	case in.BeansLow:
		c.fault = FaultNoBeans
	case in.GroundsBinFull:
		c.fault = FaultBinFull
	default:
		c.fault = FaultNone
		c.recipe = r
		c.step = 0
		c.mode = ModeBrewing
		c.enterPhase(0, 0)
		c.stepStarted = false
		return true
	}
	return false
}

// Tick advances the state machine. now is a free-running millisecond
// clock (wrap-around is fine). in is read, out is fully overwritten.
func (c *Controller) Tick(now uint32, in *Readings, out *Commands) {
	*out = Commands{}

	// --- Safety first: these checks run no matter what. ---
	if in.BoilerTemp > c.cfg.MaxTemp {
		c.halt(FaultOverheat)
	} else if in.BoilerTemp < c.cfg.MinValidTemp {
		c.halt(FaultSensor)
	}
	if c.mode == ModeHalted {
		out.LedError = true
		return
	}

	c.buttons(now, in)

	switch c.mode {
	case ModeBrewing:
		c.brew(now, in, out)
	case ModeCleanup:
		c.cleanup(now, in, out)
	}

	// Boiler thermostat (bang-bang with hysteresis) runs in every mode.
	if in.BoilerTemp < c.setpoint-c.cfg.HeatBand {
		out.Heater = true
	} else if in.BoilerTemp < c.setpoint && c.heaterWasOn {
		out.Heater = true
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
	out.LedReady = c.mode == ModeIdle && hot && !in.WaterLow && !in.BeansLow && !in.GroundsBinFull
	out.LedBusy = c.mode == ModeBrewing || c.mode == ModeCleanup
	out.LedError = c.fault != FaultNone
	out.LedWaterLow = in.WaterLow
	out.LedBeansLow = in.BeansLow
	out.LedBinFull = in.GroundsBinFull
	if c.mode == ModeBrewing && !in.CupPresent {
		out.LedNeedCup = true
	}
}

func (c *Controller) buttons(now uint32, in *Readings) {
	var b uint8
	if in.ButtonEspresso {
		b |= 1
	}
	if in.ButtonDoppio {
		b |= 2
	}
	if in.ButtonCancel {
		b |= 4
	}
	pressed := b &^ c.prevBtn
	c.prevBtn = b
	switch {
	case pressed&4 != 0:
		if c.mode == ModeBrewing {
			c.abort(now, FaultCancelled)
		}
	case pressed&2 != 0:
		c.Order(&Doppio, in)
	case pressed&1 != 0:
		c.Order(&Espresso, in)
	}
}

func (c *Controller) halt(f Fault) {
	c.mode = ModeHalted
	c.fault = f
	c.recipe = nil
}

func (c *Controller) abort(now uint32, f Fault) {
	c.fault = f
	c.mode = ModeCleanup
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
			c.halt(FaultBrewerStuck)
		} else {
			c.abort(now, FaultBrewerStuck)
		}
		return false
	}
	out.BrewerMotor = c.moveDir
	return false
}

func (c *Controller) brew(now uint32, in *Readings, out *Commands) {
	if c.step >= MaxSteps || c.recipe.Steps[c.step].Op == OpEnd {
		c.mode = ModeIdle
		c.recipe = nil
		c.drinksMade++
		return
	}
	st := c.recipe.Steps[c.step]
	if !c.stepStarted {
		c.stepStarted = true
		c.enterPhase(now, 0)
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
		switch c.phase {
		case 0: // wait for a cup
			if in.CupPresent {
				c.flow0 = in.FlowTotal
				c.flowCk = in.FlowTotal
				c.tAux = now
				c.enterPhase(now, 1)
			} else if elapsed > c.cfg.CupTimeoutMs {
				c.abort(now, FaultNoCup)
			}
		case 1: // pump
			poured := in.FlowTotal - c.flow0
			if poured >= uint32(st.Arg) {
				c.enterPhase(now, 2)
				return
			}
			if elapsed > c.cfg.ExtractMaxMs {
				c.abort(now, FaultNoFlow)
				return
			}
			// Cup pulled away mid-shot: pause and wait for it to return.
			if !in.CupPresent {
				c.tAux = now
				c.flowCk = in.FlowTotal
				if now-c.t0 > c.cfg.ExtractMaxMs {
					c.abort(now, FaultNoCup)
				}
				return
			}
			// Let the boiler catch up if cold water dragged it down.
			if in.BoilerTemp < c.setpoint-c.cfg.ExtractMinTemp {
				c.tAux = now
				c.flowCk = in.FlowTotal
				return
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
				return
			}
			out.Pump = true
			out.BrewValve = true
		case 2: // let it drip
			if elapsed >= c.cfg.SettleMs {
				c.nextStep(now)
			}
		}

	case OpEject:
		switch c.phase {
		case 0:
			if c.moveTo(now, PosRelease, in, out) {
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
	c.recipe = nil
	switch c.phase {
	case 0:
		if !c.loaded {
			c.enterPhase(now, 1)
			return
		}
		if c.moveTo(now, PosRelease, in, out) {
			c.loaded = false
			c.enterPhase(now, 1)
		}
	case 1:
		if c.moveTo(now, PosReceive, in, out) {
			c.mode = ModeIdle
		}
	}
}

func abs(x int32) int32 {
	if x < 0 {
		return -x
	}
	return x
}
