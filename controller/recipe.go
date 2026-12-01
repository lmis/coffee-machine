package controller

// Op is a single instruction of a recipe.
type Op uint8

const (
	OpEnd      Op = iota
	OpHeat        // wait for the boiler to reach Arg deci-°C
	OpGrind       // grind Arg deci-grams into the brewer
	OpTamp        // press the grounds and seal the chamber
	OpExtract     // push Arg deci-ml of water through the puck into the cup
	OpEject       // drop the spent puck into the bin and return to receive
	OpHotWater    // seal the empty chamber and pour Arg deci-ml of hot water
)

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
	case OpHotWater:
		return "hot water"
	}
	return "?"
}

// Step is one recipe instruction with its argument.
type Step struct {
	Op  Op
	Arg int32
}

// MaxSteps bounds a recipe so it fits in a fixed-size array.
const MaxSteps = 14

// Recipe is a fixed-size, allocation-free list of steps terminated by OpEnd.
type Recipe struct {
	ID    RecipeID
	Steps [MaxSteps]Step
}

// Name is the recipe's name.
func (r *Recipe) Name() string { return r.ID.String() }

// RecipeID names one of the drinks the machine knows.
type RecipeID uint8

const (
	Espresso RecipeID = iota
	Doppio
	Ristretto
	Lungo
	Americano
	HotWater
	NumRecipes
)

// MaxNameLen is the longest recipe name.
const MaxNameLen = 12

// RecipeDef describes a drink compactly; Build turns it into steps using
// the user's preferences. Six of these sit in RAM (54 bytes); the names
// live in EEPROM, because the controller never needs them.
type RecipeDef struct {
	Pucks uint8 // 1-puck brew cycles, each into the same cup (0-2)
	Shot  int16 // deci-ml per puck at 100 % shot size
	Water int16 // deci-ml of hot water added afterwards
	Dose  int16 // deci-g per puck, 0 = use Prefs.Dose
	Temp  int16 // deci-°C, 0 = use Prefs.BrewTemp
}

// Limits for recipe values.
const (
	MaxPucks           = 2
	MinShot, MaxShot   = 100, 1500 // 10-150 ml per puck
	MinWater, MaxWater = 100, 3000 // 10-300 ml when used
)

// DefaultRecipes is the factory menu. The chamber holds one puck, so
// double drinks are brewed as two pucks into the same cup.
var DefaultRecipes = [NumRecipes]RecipeDef{
	Espresso:  {Pucks: 1, Shot: 300},
	Doppio:    {Pucks: 2, Shot: 300},
	Ristretto: {Pucks: 1, Shot: 180},
	Lungo:     {Pucks: 1, Shot: 800},
	Americano: {Pucks: 2, Shot: 300, Water: 1200},
	HotWater:  {Water: 2000},
}

// DefaultNames are the factory names of the recipe slots.
var DefaultNames = [NumRecipes]string{"Espresso", "Doppio", "Ristretto", "Lungo", "Americano", "Hot water"}

// String is the factory name of a slot (the machine may have renamed it).
func (id RecipeID) String() string {
	if id < NumRecipes {
		return DefaultNames[id]
	}
	return "?"
}

// LookupRecipe finds a slot by its factory name, ignoring case.
func LookupRecipe(name string) (RecipeID, bool) {
	for i := RecipeID(0); i < NumRecipes; i++ {
		if foldEqual(DefaultNames[i], name) {
			return i, true
		}
	}
	return 0, false
}

func foldEqual(a, b string) bool {
	if len(a) != len(b) {
		return false
	}
	for i := 0; i < len(a); i++ {
		x, y := a[i], b[i]
		if x >= 'A' && x <= 'Z' {
			x += 'a' - 'A'
		}
		if y >= 'A' && y <= 'Z' {
			y += 'a' - 'A'
		}
		if x != y {
			return false
		}
	}
	return true
}

func clamp16(v *int16, lo, hi int16) bool {
	switch {
	case *v < lo:
		*v = lo
	case *v > hi:
		*v = hi
	default:
		return false
	}
	return true
}

// Validate forces a recipe into safe, sensible ranges. It reports whether
// anything changed.
//
//go:noinline
func (d *RecipeDef) Validate() bool {
	changed := false
	if d.Pucks > MaxPucks {
		d.Pucks, changed = MaxPucks, true
	}
	if d.Pucks > 0 {
		changed = clamp16(&d.Shot, MinShot, MaxShot) || changed
	}
	if d.Water != 0 || d.Pucks == 0 {
		changed = clamp16(&d.Water, MinWater, MaxWater) || changed
	}
	if d.Dose != 0 {
		changed = clamp16(&d.Dose, MinDose, MaxDose) || changed
	}
	if d.Temp != 0 {
		changed = clamp16(&d.Temp, MinBrewTemp, MaxBrewTemp) || changed
	}
	return changed
}

// Build writes the steps for recipe d, made to preferences p, into r.
func Build(id RecipeID, d *RecipeDef, p *Prefs, r *Recipe) {
	*r = Recipe{ID: id}
	n := 0
	shot := int32(d.Shot) * p.ShotScale / 100
	dose, temp := int32(d.Dose), int32(d.Temp)
	if dose == 0 {
		dose = p.Dose
	}
	if temp == 0 {
		temp = p.BrewTemp
	}
	for i := uint8(0); i < d.Pucks; i++ {
		n = r.add(n, OpHeat, temp)
		n = r.add(n, OpGrind, dose)
		n = r.add(n, OpTamp, 0)
		n = r.add(n, OpExtract, shot)
		n = r.add(n, OpEject, 0)
	}
	if d.Water > 0 {
		n = r.add(n, OpHeat, temp)
		r.add(n, OpHotWater, int32(d.Water))
	}
}

// add appends a step, always leaving room for the OpEnd terminator.
func (r *Recipe) add(n int, op Op, arg int32) int {
	if n < MaxSteps-1 {
		r.Steps[n] = Step{op, arg}
		n++
	}
	return n
}
