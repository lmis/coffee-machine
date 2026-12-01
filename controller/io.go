// Package controller is the brain of the coffee machine.
//
// It is written for tiny places: it runs unchanged on an 8-bit Arduino
// (via TinyGo) and on a desktop inside the simulator. To keep it small it
// uses fixed-point integers only (no floats), never allocates after start,
// does not use goroutines, and does not import fmt.
//
// Units used throughout:
//
//	temperature  deci-°C   (925 = 92.5 °C)
//	mass         deci-gram (90  = 9.0 g)
//	volume       deci-ml   (300 = 30.0 ml)
//	position     percent of brewer travel, 0..100
//	time         milliseconds
package controller

// Readings is everything the controller can sense. The hardware layer
// (real pins or the simulator) fills it in before every Tick.
type Readings struct {
	BoilerTemp     int32  // deci-°C, from the boiler thermistor
	WaterLow       bool   // tank level switch
	BeansLow       bool   // hopper level switch
	CupPresent     bool   // cup sensor under the spout
	GroundsBinFull bool   // grounds bin switch
	BrewerPos      int32  // brewer piston position, percent
	FlowTotal      uint32 // cumulative water through the flow meter, deci-ml

	// Front panel buttons (true while held down).
	ButtonEspresso bool
	ButtonDoppio   bool
	ButtonCancel   bool
}

// Commands is everything the controller can drive.
type Commands struct {
	Heater      bool
	Grinder     bool
	Pump        bool
	BrewValve   bool // opens the boiler -> brewer path
	BrewerMotor int8 // -1 down (towards release), 0 stop, +1 up (towards press)

	// Front panel LEDs.
	LedReady    bool
	LedBusy     bool
	LedError    bool
	LedWaterLow bool
	LedBeansLow bool
	LedBinFull  bool
	LedNeedCup  bool
}

// Brewer piston positions (percent of travel).
const (
	PosRelease int32 = 0  // bottom: puck is ejected into the grounds bin
	PosReceive int32 = 80 // chamber under the grinder chute
	PosClose   int32 = 90 // chamber sealed against the shower head
	PosPress   int32 = 95 // tamping pressure
)
