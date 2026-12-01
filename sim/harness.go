package sim

import (
	"github.com/lmis/coffee-machine/controller"
)

// TickMs is the control loop period used by the harness.
const TickMs = 10

// Harness wires a controller to a simulated machine, exactly like the
// firmware wires it to real pins: read sensors, tick, drive actuators.
type Harness struct {
	M   *Machine
	C   *controller.Controller
	In  controller.Readings
	Out controller.Commands
	Now uint32 // ms

	// Observer is called after every tick, e.g. for logging or invariants.
	Observer func(h *Harness)
}

// NewHarness returns a cold machine with the default controller.
func NewHarness() *Harness {
	c := controller.New(controller.DefaultConfig, controller.DefaultPrefs)
	c.Boot(controller.BootPowerOn)
	return &Harness{M: New(), C: c}
}

// Tick runs one control period.
func (h *Harness) Tick() {
	h.M.Sense(&h.In)
	h.C.Tick(h.Now, &h.In, &h.Out)
	h.M.Step(TickMs/1000.0, &h.Out)
	h.Now += TickMs
	if h.Observer != nil {
		h.Observer(h)
	}
}

// Run advances simulated time by ms milliseconds.
func (h *Harness) Run(ms uint32) {
	for end := h.Now + ms; h.Now < end; {
		h.Tick()
	}
}

// RunUntil ticks until cond is true or maxMs elapses. It reports whether
// cond became true.
func (h *Harness) RunUntil(maxMs uint32, cond func(h *Harness) bool) bool {
	for end := h.Now + maxMs; h.Now < end; {
		h.Tick()
		if cond(h) {
			return true
		}
	}
	return false
}

// Idle reports whether the controller is back to idle.
func Idle(h *Harness) bool { return h.C.Mode() == controller.ModeIdle }

// Brewing reports whether the controller is running a recipe or cleaning up.
func Busy(h *Harness) bool { return !Idle(h) }
