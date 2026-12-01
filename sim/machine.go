// Package sim is a physical simulation of the coffee machine. It plays the
// role of the real hardware: it reacts to controller.Commands and produces
// controller.Readings. It runs on the desktop only, so it uses floats freely.
package sim

import (
	"math"

	"github.com/lmis/coffee-machine/controller"
)

// Physical constants of the simulated machine.
const (
	AmbientTemp     = 20.0   // °C, also the temperature of tank water
	BoilerVolume    = 300.0  // ml
	HeaterPower     = 1000.0 // W
	HeatLoss        = 0.7    // W/K to the room
	SensorLag       = 1.5    // s, thermistor time constant
	FlowThroughPuck = 1.2    // ml/s with a tamped puck in the chamber
	FlowNoPuck      = 6.0    // ml/s through an empty chamber
	GrindRate       = 1.5    // g/s
	ChamberCapacity = 12.0   // g of grounds the chamber holds
	BrewerSpeed     = 25.0   // % of travel per second
	TankLowAt       = 150.0  // ml, tank switch threshold
	BeansLowAt      = 15.0   // g, hopper switch threshold
	BinCapacity     = 10     // pucks
)

// Cup is whatever sits under the spout.
type Cup struct {
	Volume    float64 // ml of coffee
	Coffee    float64 // g of ground coffee that was brewed into it
	Pucks     int     // pucks that contributed to it
	MinTemp   float64 // coldest water that went in
	MaxTemp   float64 // hottest water that went in
	heatTotal float64 // ml·°C, for the average
}

// AvgTemp is the volume-weighted brew water temperature.
func (c *Cup) AvgTemp() float64 {
	if c.Volume == 0 {
		return 0
	}
	return c.heatTotal / c.Volume
}

// Faults that can be injected into the hardware.
type Faults struct {
	BrewerStuck   bool // motor turns but the piston does not move
	HeaterWelded  bool // heater relay welded shut, always heating
	HeaterDead    bool // heater never heats
	SensorOpen    bool // thermistor disconnected
	PumpDead      bool // pump never moves water
	FlowMeterDead bool // flow meter never pulses
}

// Machine is the simulated hardware.
type Machine struct {
	// Environment, freely adjustable by tests.
	Tank       float64 // ml in the water tank
	Hopper     float64 // g of beans
	BinPucks   int     // pucks in the grounds bin
	CupPresent bool
	Cup        Cup
	Faults     Faults

	// Physical state.
	BoilerTemp  float64 // actual water temperature
	SensorTemp  float64 // what the thermistor reads (lagged)
	BrewerPos   float64 // %
	Chamber     float64 // g of grounds in the brewer
	puckBrewed  bool    // water has gone through the current puck
	FlowMeterMl float64 // water that has passed the flow meter

	// Damage report: anything here means the controller did something wrong.
	SpilledWater   float64 // ml that went anywhere but a cup
	SpilledGrounds float64 // g that missed the chamber
	MaxBoilerTemp  float64

	// The button being held, and for how much longer (s).
	button     controller.Button
	buttonHold float64

	Time        float64 // s since start
	PumpSeconds float64

	// Wall clock: WallStart is the minute of the week at Time == 0.
	// NoRTC simulates a board without a working real-time clock.
	WallStart uint16
	NoRTC     bool
}

// Buttons, re-exported for convenience.
const (
	ButtonEspresso = controller.BtnEspresso
	ButtonDoppio   = controller.BtnDoppio
	ButtonCancel   = controller.BtnCancel
)

// New returns a cold machine at room temperature with full supplies,
// the brewer parked under the grinder chute and a cup in place.
func New() *Machine {
	return &Machine{
		Tank:       1500,
		Hopper:     250,
		CupPresent: true,
		BoilerTemp: AmbientTemp,
		SensorTemp: AmbientTemp,
		BrewerPos:  float64(controller.PosReceive),
	}
}

// Press pushes a front-panel button for 100 ms.
func (m *Machine) Press(b controller.Button) { m.button, m.buttonHold = b, 0.1 }

// Held returns the button currently held down.
func (m *Machine) Held() controller.Button {
	if m.buttonHold > 0 {
		return m.button
	}
	return controller.BtnNone
}

// Clock is the wall-clock minute of the week.
func (m *Machine) Clock() uint16 {
	return uint16((uint32(m.WallStart) + uint32(m.Time/60)) % controller.MinutesPerWeek)
}

// SetClock sets the wall clock so that it reads minute m now.
func (m *Machine) SetClock(minute uint16) {
	elapsed := uint32(m.Time/60) % controller.MinutesPerWeek
	m.WallStart = uint16((uint32(minute) + controller.MinutesPerWeek - elapsed) % controller.MinutesPerWeek)
}

// PlaceCup puts a fresh, empty cup under the spout.
func (m *Machine) PlaceCup() {
	m.CupPresent = true
	m.Cup = Cup{}
}

// Sense produces what the controller's sensors would read right now.
func (m *Machine) Sense(r *controller.Readings) {
	*r = controller.Readings{}
	if m.Faults.SensorOpen {
		r.BoilerTemp = -400 // an open NTC reads as absurdly cold
	} else {
		r.BoilerTemp = int32(math.Round(m.SensorTemp * 10))
	}
	r.WaterLow = m.Tank < TankLowAt
	r.BeansLow = m.Hopper < BeansLowAt
	r.CupPresent = m.CupPresent
	r.GroundsBinFull = m.BinPucks >= BinCapacity
	r.BrewerPos = int32(math.Round(m.BrewerPos))
	r.FlowTotal = uint32(m.FlowMeterMl * 10)
	r.Button = m.Held()
	r.Clock, r.ClockOK = m.Clock(), !m.NoRTC
}

// Step advances the physics by dt seconds with the given actuator commands.
func (m *Machine) Step(dt float64, c *controller.Commands) {
	m.Time += dt
	if m.buttonHold > 0 {
		m.buttonHold -= dt
	}

	// Boiler.
	heating := (c.Heater || m.Faults.HeaterWelded) && !m.Faults.HeaterDead
	power := -HeatLoss * (m.BoilerTemp - AmbientTemp)
	if heating {
		power += HeaterPower
	}
	m.BoilerTemp += power / (BoilerVolume * 4.186) * dt
	m.SensorTemp += (m.BoilerTemp - m.SensorTemp) * dt / SensorLag
	if m.BoilerTemp > m.MaxBoilerTemp {
		m.MaxBoilerTemp = m.BoilerTemp
	}

	// Brewer piston.
	if c.BrewerMotor != 0 && !m.Faults.BrewerStuck {
		m.BrewerPos += float64(c.BrewerMotor) * BrewerSpeed * dt
		m.BrewerPos = math.Max(0, math.Min(100, m.BrewerPos))
	}
	if m.BrewerPos <= 2 && m.Chamber > 0 {
		m.BinPucks++
		m.Chamber = 0
		m.puckBrewed = false
	}

	// Grinder.
	if c.Grinder && m.Hopper > 0 {
		g := math.Min(GrindRate*dt, m.Hopper)
		m.Hopper -= g
		underChute := math.Abs(m.BrewerPos-float64(controller.PosReceive)) <= 2
		if underChute && m.Chamber+g <= ChamberCapacity {
			m.Chamber += g
		} else {
			m.SpilledGrounds += g
		}
	}

	// Pump.
	if c.Pump && !m.Faults.PumpDead && m.Tank > 0 {
		m.PumpSeconds += dt
		rate := FlowNoPuck
		if m.Chamber > 0 {
			rate = FlowThroughPuck
		}
		v := math.Min(rate*dt, m.Tank)
		if !c.BrewValve {
			v = 0 // dead-headed against a closed valve
		}
		m.Tank -= v
		if !m.Faults.FlowMeterDead {
			m.FlowMeterMl += v
		}
		// Hot water leaves the boiler, cold water from the tank replaces it.
		out := m.BoilerTemp
		m.BoilerTemp += (AmbientTemp - m.BoilerTemp) * v / BoilerVolume

		sealed := m.BrewerPos >= float64(controller.PosClose)-1.5
		if v > 0 {
			if !sealed || !m.CupPresent {
				m.SpilledWater += v
			} else {
				cup := &m.Cup
				if cup.Volume == 0 || out < cup.MinTemp {
					cup.MinTemp = out
				}
				if out > cup.MaxTemp {
					cup.MaxTemp = out
				}
				cup.Volume += v
				cup.heatTotal += v * out
				if m.Chamber > 0 && !m.puckBrewed {
					m.puckBrewed = true
					cup.Coffee += m.Chamber
					cup.Pucks++
				}
			}
		}
	}
}
