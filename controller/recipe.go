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

// RecipeDef describes a drink compactly; Build turns it into steps using
// the user's preferences. Only the compact form is kept in RAM.
type RecipeDef struct {
	Name  string
	Pucks uint8 // number of 1-puck brew cycles, each into the same cup
	Shot  int32 // deci-ml per puck at 100 % shot size
	Water int32 // deci-ml of hot water added afterwards
}

// Recipes is the drink menu. The chamber holds one puck, so double drinks
// are brewed as two pucks into the same cup.
var Recipes = [NumRecipes]RecipeDef{
	Espresso:  {"espresso", 1, 300, 0},
	Doppio:    {"doppio", 2, 300, 0},
	Ristretto: {"ristretto", 1, 180, 0},
	Lungo:     {"lungo", 1, 800, 0},
	Americano: {"americano", 2, 300, 1200},
	HotWater:  {"hot water", 0, 0, 2000},
}

func (id RecipeID) String() string {
	if id < NumRecipes {
		return Recipes[id].Name
	}
	return "?"
}

// LookupRecipe finds a recipe by name.
func LookupRecipe(name string) (RecipeID, bool) {
	for i := RecipeID(0); i < NumRecipes; i++ {
		if Recipes[i].Name == name {
			return i, true
		}
	}
	return 0, false
}

// Build writes the steps for drink id, made to preferences p, into r.
func Build(id RecipeID, p *Prefs, r *Recipe) {
	*r = Recipe{ID: id}
	def := &Recipes[id]
	n := 0
	shot := def.Shot * p.ShotScale / 100
	for i := uint8(0); i < def.Pucks; i++ {
		n = r.add(n, OpHeat, p.BrewTemp)
		n = r.add(n, OpGrind, p.Dose)
		n = r.add(n, OpTamp, 0)
		n = r.add(n, OpExtract, shot)
		n = r.add(n, OpEject, 0)
	}
	if def.Water > 0 {
		n = r.add(n, OpHeat, p.BrewTemp)
		r.add(n, OpHotWater, def.Water)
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
