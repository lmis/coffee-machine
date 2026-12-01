package controller

// Op is a single instruction of a recipe.
type Op uint8

const (
	OpEnd     Op = iota
	OpHeat       // wait for the boiler to reach Arg deci-°C (also sets the setpoint)
	OpGrind      // grind Arg deci-grams into the brewer
	OpTamp       // press the grounds and seal the chamber
	OpExtract    // push Arg deci-ml of water through the puck into the cup
	OpEject      // drop the spent puck into the bin and return to receive
)

// Step is one recipe instruction with its argument.
type Step struct {
	Op  Op
	Arg int32
}

// MaxSteps bounds a recipe so it fits in a fixed-size array.
const MaxSteps = 12

// Recipe is a fixed-size, allocation-free list of steps terminated by OpEnd.
type Recipe struct {
	Name  string
	Steps [MaxSteps]Step
}

// BrewTemp is the target water temperature for espresso.
const BrewTemp int32 = 920 // 92.0 °C

// Espresso: one 9 g puck, 30 ml.
var Espresso = Recipe{
	Name: "espresso",
	Steps: [MaxSteps]Step{
		{OpHeat, BrewTemp},
		{OpGrind, 90},
		{OpTamp, 0},
		{OpExtract, 300},
		{OpEject, 0},
	},
}

// Doppio: a double shot, 18 g of coffee for 60 ml. The brewing chamber
// holds one 9 g puck, so it is made as two back-to-back pucks into the
// same cup.
var Doppio = Recipe{
	Name: "doppio",
	Steps: [MaxSteps]Step{
		{OpHeat, BrewTemp},
		{OpGrind, 90},
		{OpTamp, 0},
		{OpExtract, 300},
		{OpEject, 0},
		{OpHeat, BrewTemp},
		{OpGrind, 90},
		{OpTamp, 0},
		{OpExtract, 300},
		{OpEject, 0},
	},
}

func (o Op) String() string {
	switch o {
	case OpEnd:
		return "end"
	case OpHeat:
		return "heat"
	case OpGrind:
		return "grind"
	case OpTamp:
		return "tamp"
	case OpExtract:
		return "extract"
	case OpEject:
		return "eject"
	}
	return "?"
}
