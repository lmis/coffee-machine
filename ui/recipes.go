package ui

import (
	"strconv"

	"github.com/lmis/coffee-machine/controller"
	g "github.com/lmis/coffee-machine/ui/gfx"
)

// recipes lists the six slots; tap one to edit it.
func (u *UI) recipes(f *g.Frame) {
	const rh = 28
	y := 34
	for i := 0; i < int(controller.NumRecipes); i++ {
		f.Text(&g.Medium, 16, y+19, u.name(i), cText)
		f.Right(&g.Small, 286, y+19, u.size(i), cText3)
		f.Text(&g.Medium, 296, y+19, "›", cText3)
		id := i
		u.addButton(u.name(i), 0, y, W, rh, func() { u.editID = id; u.scr = scrEdit })
		y += rh
		f.Fill(16, y, W-32, 1, cHair)
	}
	u.outlined(f, 12, 206, W-24, 28, "Done", cHair2, cText, func() { u.scr = scrSettings })
}

// edit changes one recipe; every tap is sent to the machine at once.
func (u *UI) edit(f *g.Frame) {
	id := u.editID
	d := u.M.Recipes[id].Def
	p := &u.M.Prefs
	slot := strconv.Itoa(id)
	set := func(field int, v int32) func() {
		return func() { u.send("W " + slot + " " + strconv.Itoa(field) + " " + strconv.Itoa(int(v))) }
	}

	// Name and a rename button.
	f.Text(&g.Title, 16, 56, u.name(id), cText)
	u.outlined(f, 232, 38, 76, 24, "Rename", cHair2, cText, func() {
		u.keys = append(u.keys[:0], u.M.Recipes[id].Name...)
		u.shift = len(u.keys) == 0
		u.scr = scrKeys
	})
	f.Fill(16, 66, W-32, 1, cHair)

	orDefault := func(v int16, def int32, unit string) string {
		if v == 0 {
			return "default " + deci(int(def)) + unit
		}
		return deci(int(v)) + unit
	}
	// Dose and temperature step from the global default when unset, and
	// fall back to "default" below their minimum.
	stepOpt := func(v int16, def int32, step, lo int32) (down, up int32) {
		cur := int32(v)
		if cur == 0 {
			cur = def
		}
		down, up = cur-step, cur+step
		if down < lo {
			down = 0
		}
		return
	}
	waterDown := int32(d.Water) - 100
	if waterDown < controller.MinWater {
		waterDown = 0
	}
	waterUp := int32(d.Water) + 100
	if d.Water == 0 {
		waterUp = controller.MinWater
	}
	doseDown, doseUp := stepOpt(d.Dose, p.Dose, 5, controller.MinDose)
	tempDown, tempUp := stepOpt(d.Temp, p.BrewTemp, 5, controller.MinBrewTemp)
	water := "none"
	if d.Water > 0 {
		water = strconv.Itoa(int(d.Water)/10) + " ml"
	}
	rows := []struct {
		label, value string
		down, up     func()
	}{
		{"Pucks", strconv.Itoa(int(d.Pucks)), set(0, int32(d.Pucks)-1), set(0, int32(d.Pucks)+1)},
		{"Shot per puck", strconv.Itoa(int(d.Shot)/10) + " ml", set(1, int32(d.Shot)-50), set(1, int32(d.Shot)+50)},
		{"Hot water", water, set(2, waterDown), set(2, waterUp)},
		{"Coffee per puck", orDefault(d.Dose, p.Dose, " g"), set(3, doseDown), set(3, doseUp)},
		{"Temperature", orDefault(d.Temp, p.BrewTemp, "°"), set(4, tempDown), set(4, tempUp)},
	}
	const rh = 27
	y := 67
	for _, r := range rows {
		f.Text(&g.Body, 16, y+18, r.label, cText2)
		f.Text(&g.Medium, 136, y+18, r.value, cText)
		u.stepper(f, 256, y+rh/2, "–", r.label+" –", r.down)
		u.stepper(f, 292, y+rh/2, "+", r.label+" +", r.up)
		y += rh
		f.Fill(16, y, W-32, 1, cHair)
	}
	u.outlined(f, 12, 206, 142, 28, "Factory reset", cHair2, cText2, func() { u.send("F " + slot) })
	u.outlined(f, 166, 206, 142, 28, "Done", cHair2, cText, func() { u.scr = scrRecipes })
}

// keyboard types a recipe name.
func (u *UI) keyboard(f *g.Frame) {
	// The text field.
	f.Round(8, 34, W-16, 26, 8, cSurface, cSurface, 255)
	f.Outline(8, 34, W-16, 26, 8, 1.2, cAccent)
	end := f.Text(&g.Medium, 18, 52, string(u.keys), cText)
	f.Fill(end+1, 39, 2, 16, cAccent)
	f.Right(&g.Small, W-16, 51, strconv.Itoa(len(u.keys))+"/"+strconv.Itoa(controller.MaxNameLen), cText3)

	key := func(x, y, w int, label string, do func()) {
		f.Round(x, y, w, 30, 7, cSurface, cSurface, 255)
		f.Outline(x, y, w, 30, 7, 1, cHair)
		f.Center(&g.Medium, x, y+20, w, label, cText)
		u.addButton(label, x, y, w, 30, do)
	}
	typeRune := func(c byte) func() {
		return func() {
			if len(u.keys) >= controller.MaxNameLen {
				return
			}
			if u.shift && c >= 'a' && c <= 'z' {
				c -= 'a' - 'A'
			}
			u.keys = append(u.keys, c)
			u.shift = false
		}
	}
	row := func(y, x0 int, chars string) {
		for i := 0; i < len(chars); i++ {
			c := chars[i]
			label := string(c)
			if u.shift && c >= 'a' && c <= 'z' {
				label = string(c - 'a' + 'A')
			}
			key(x0+i*31, y, 28, label, typeRune(c))
		}
	}
	row(64, 6, "1234567890")
	row(98, 6, "qwertyuiop")
	row(132, 21, "asdfghjkl")
	shiftLabel := "abc"
	if !u.shift {
		shiftLabel = "ABC"
	}
	key(6, 166, 44, shiftLabel, func() { u.shift = !u.shift })
	row(166, 54, "zxcvbnm")
	key(271, 166, 44, "Del", func() {
		if len(u.keys) > 0 {
			u.keys = u.keys[:len(u.keys)-1]
		}
	})
	key(6, 200, 74, "Cancel", func() { u.scr = scrEdit })
	key(84, 200, 152, "space", typeRune(' '))
	f.Round(240, 200, 74, 30, 7, cAccent, cAccent, 255)
	f.Center(&g.Medium, 240, 220, 74, "Save", cBg)
	u.addButton("Save", 240, 200, 74, 30, func() {
		name := string(u.keys)
		for len(name) > 0 && name[len(name)-1] == ' ' {
			name = name[:len(name)-1]
		}
		if name != "" {
			u.send("N " + strconv.Itoa(u.editID) + " " + name)
		}
		u.scr = scrEdit
	})
}
