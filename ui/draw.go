package ui

import (
	"strconv"

	"github.com/lmis/coffee-machine/controller"
	g "github.com/lmis/coffee-machine/ui/gfx"
)

// Design: an instrument panel, not a kiosk. Neutral near-black, flat
// surfaces with hairline borders, thin line icons, one restrained brass
// accent, status colours only on small dots and outlines.
var (
	cBg      = g.Hex(0x0f0f10)
	cSurface = g.Hex(0x19191b)
	cHair    = g.Hex(0x2c2b2a)
	cHair2   = g.Hex(0x403e3b)
	cText    = g.Hex(0xf3f0eb)
	cText2   = g.Hex(0x9b968f)
	cText3   = g.Hex(0x5f5b56)
	cAccent  = g.Hex(0xc9a27e)
	cOK      = g.Hex(0x86c29b)
	cWarn    = g.Hex(0xd6b06a)
	cBad     = g.Hex(0xe07a6c)
)

// Draw renders the current screen into f if anything changed. It reports
// whether it drew; push f to the panel (f.Changed) when it did.
func (u *UI) Draw(f *g.Frame) bool {
	if !u.dirty {
		return false
	}
	u.dirty = false
	u.buttons = u.buttons[:0]
	f.Fill(0, 0, W, H, cBg)
	u.header(f)
	switch {
	case !u.M.Known:
		f.Icon(&g.IconCup, 128, 72, cText3)
		f.Center(&g.Body, 0, 160, W, "Connecting to the machine…", cText2)
	case u.scr == scrSettings:
		u.settings(f)
	case u.scr == scrStats:
		u.stats(f)
	case u.scr == scrRecipes:
		u.recipes(f)
	case u.scr == scrEdit:
		u.edit(f)
	case u.scr == scrKeys:
		u.keyboard(f)
	case u.brewing():
		u.brewScreen(f)
	default:
		u.home(f)
	}
	return true
}

func (u *UI) addButton(label string, x, y, w, h int, do func()) {
	u.buttons = append(u.buttons, button{label, int16(x), int16(y), int16(w), int16(h), do})
}

// outlined draws a hairline pill button and registers it.
func (u *UI) outlined(f *g.Frame, x, y, w, h int, label string, edge, fg g.Color, do func()) {
	f.Round(x, y, w, h, h/2, cSurface, cSurface, 255)
	f.Outline(x, y, w, h, h/2, 1, edge)
	f.Center(&g.Medium, x, y+h/2+5, w, label, fg)
	u.addButton(label, x, y, w, h, do)
}

// ---- header ----

func (u *UI) status() (string, g.Color) {
	m := &u.M
	switch {
	case !m.Known:
		return "Connecting", cText3
	case m.Mode == controller.ModeHalted:
		return "Halted", cBad
	case m.Standby:
		return "Standby", cText3
	case m.Mode == controller.ModeCleanup:
		return "Cleaning", cWarn
	case m.Mode == controller.ModeBrewing:
		return "Brewing", cAccent
	case m.WaterLow || m.BeansLow || m.BinFull:
		return "Needs attention", cBad
	case m.Temp < m.Setpoint-10:
		return "Heating", cWarn
	}
	return "Ready", cOK
}

func (u *UI) header(f *g.Frame) {
	m := &u.M
	label, col := u.status()
	f.Circle(16, 17, 3.5, col)
	f.Text(&g.Medium, 26, 22, label, cText)
	right := W - 12
	if ct := clockText(m.Clock); ct != "" {
		f.Right(&g.Body, right, 22, ct, cText3)
		right -= g.Body.Width(ct) + 14
	}
	if m.Known {
		f.Right(&g.Medium, right, 22, deci(m.Temp)+"°", cText2)
	}
}

// ---- home ----

func (u *UI) home(f *g.Frame) {
	m := &u.M
	switch {
	case u.toast != "":
		u.banner(f, u.toast, u.toastBad)
	case m.Mode == controller.ModeHalted:
		u.banner(f, "Halted: "+m.Fault.String(), true)
	case m.WaterLow:
		u.banner(f, "Refill the water tank", true)
	case m.BeansLow:
		u.banner(f, "Add beans", true)
	case m.BinFull:
		u.banner(f, "Empty the grounds bin", true)
	case m.Standby:
		f.Center(&g.Body, 0, 50, W, "Choose a drink to wake the machine", cText3)
	case m.Temp < m.Setpoint-10:
		f.Center(&g.Body, 0, 50, W, "Warming up. Order now, it will wait.", cText3)
	}

	const tw, th, gap, x0, y0 = 96, 66, 8, 8, 60
	for i := controller.RecipeID(0); i < controller.NumRecipes; i++ {
		x, y := x0+int(i%3)*(tw+gap), y0+int(i/3)*(th+gap)
		ic, name, sub, edge := cText2, cText, cText3, cHair
		if i == controller.Doppio {
			ic, edge = cAccent, cAccent
		}
		if m.Standby {
			ic, name, edge = cText3, cText2, cHair
		}
		f.Round(x, y, tw, th, 14, cSurface, cSurface, 255)
		w := float32(1)
		if edge == cAccent {
			w = 1.5
		}
		f.Outline(x, y, tw, th, 14, w, edge)
		f.Icon(icon(&m.Recipes[i].Def), x+(tw-32)/2, y+3, ic)
		f.Center(&g.Medium, x, y+46, tw, u.name(int(i)), name)
		f.Center(&g.Small, x, y+59, tw, u.size(int(i)), sub)
		id := i
		u.addButton(u.name(int(id)), x, y, tw, th, func() { u.send("b " + strconv.Itoa(int(id))) })
	}

	// Dock: three quiet text buttons on a hairline.
	const dy = 207
	f.Fill(12, dy, W-24, 1, cHair)
	power := "Standby"
	if m.Standby {
		power = "Wake"
	}
	u.dock(f, 0, dy, &g.IconPower, power, func() {
		if u.M.Standby {
			u.send("o 1")
		} else {
			u.send("o 0")
		}
	})
	f.Fill(106, dy+9, 1, 16, cHair)
	u.dock(f, 106, dy, &g.IconGear, "Settings", func() { u.scr = scrSettings; u.send("p") })
	f.Fill(213, dy+9, 1, 16, cHair)
	u.dock(f, 213, dy, &g.IconStats, "Stats", func() { u.scr = scrStats; u.send("t") })
}

func (u *UI) dock(f *g.Frame, x, y int, ic *g.Icon, label string, do func()) {
	const w = 107
	tw := ic.W + 6 + g.Body.Width(label)
	tx := x + (w-tw)/2
	f.Icon(ic, tx, y+7, cText2)
	f.Text(&g.Body, tx+ic.W+6, y+22, label, cText2)
	u.addButton(label, x, y, w, H-y, do)
}

// banner shows a short message as a hairline pill under the header.
func (u *UI) banner(f *g.Frame, msg string, bad bool) {
	col, ic := cOK, &g.IconCheck
	if bad {
		col, ic = cBad, &g.IconAlert
	}
	w := g.Medium.Width(msg) + 46
	x := (W - w) / 2
	f.Round(x, 35, w, 22, 11, cSurface, cSurface, 255)
	f.Outline(x, 35, w, 22, 11, 1, g.Mix(cBg, col, 150))
	f.Icon(ic, x+11, 36, col)
	f.Text(&g.Medium, x+35, 51, msg, cText)
}

// icon picks a picture from what the drink is.
func icon(d *controller.RecipeDef) *g.Icon {
	switch {
	case d.Pucks == 0:
		return &g.IconWater
	case d.Water > 0:
		return &g.IconAmericano
	case d.Pucks >= 2:
		return &g.IconDoppio
	case d.Shot >= 600:
		return &g.IconLungo
	case d.Shot <= 200:
		return &g.IconRistretto
	}
	return &g.IconEspresso
}

// name is a slot's name as shown: first letter capitalised.
func (u *UI) name(id int) string {
	if id < 0 || id >= int(controller.NumRecipes) {
		return "?"
	}
	n := u.M.Recipes[id].Name
	if n != "" && n[0] >= 'a' && n[0] <= 'z' {
		n = string(n[0]-'a'+'A') + n[1:]
	}
	return n
}

// size summarises a recipe: coffee and total volume.
func (u *UI) size(id int) string {
	d := &u.M.Recipes[id].Def
	p := &u.M.Prefs
	scale := int(p.ShotScale)
	if scale == 0 {
		scale = 100
	}
	ml := (int(d.Shot)*scale/100*int(d.Pucks) + int(d.Water)) / 10
	if d.Pucks == 0 {
		return strconv.Itoa(ml) + " ml"
	}
	dose := int(d.Dose)
	if dose == 0 {
		dose = int(p.Dose)
	}
	if dose == 0 {
		dose = 90
	}
	return strconv.Itoa(dose*int(d.Pucks)/10) + " g · " + strconv.Itoa(ml) + " ml"
}

// ---- brewing ----

func stepText(st controller.Step) string {
	switch st.Op {
	case controller.OpHeat:
		return "Heating to " + deci(int(st.Arg)) + "°"
	case controller.OpGrind:
		return "Grinding " + deci(int(st.Arg)) + " g"
	case controller.OpTamp:
		return "Tamping"
	case controller.OpExtract:
		return "Extracting " + strconv.Itoa(int(st.Arg)/10) + " ml"
	case controller.OpEject:
		return "Clearing the puck"
	case controller.OpHotWater:
		return "Adding " + strconv.Itoa(int(st.Arg)/10) + " ml water"
	}
	return ""
}

func (u *UI) brewScreen(f *g.Frame) {
	m := &u.M
	n := 0
	for n < controller.MaxSteps && u.recipe.Steps[n].Op != controller.OpEnd {
		n++
	}
	idx := max(u.stepIdx, 0)
	frac := float32(0)
	if n > 0 {
		frac = (float32(idx) + 0.5) / float32(n)
	}

	const cx, cy = 82, 130
	ringCol := cAccent
	if m.Mode == controller.ModeCleanup {
		ringCol, frac = cBad, 1
	}
	f.Ring(cx, cy, 58, 3, frac, ringCol, cHair)
	f.Icon(&g.IconCup, cx-32, cy-34, cText2)

	const x = 160
	name := "Cleaning up"
	if m.Mode == controller.ModeBrewing && m.Recipe < int(controller.NumRecipes) {
		name = u.name(m.Recipe)
	}
	f.Text(&g.Display, x, 84, name, cText)
	switch {
	case m.Mode == controller.ModeCleanup:
		f.Text(&g.Medium, x, 110, "Stopped: "+m.Fault.String(), cBad)
		f.Text(&g.Small, x, 128, "Emptying the brewer", cText3)
	case idx < n:
		f.Text(&g.Medium, x, 110, stepText(u.recipe.Steps[idx]), cAccent)
		f.Text(&g.Small, x, 128, "Step "+strconv.Itoa(idx+1)+" of "+strconv.Itoa(n)+" · boiler "+deci(m.Temp)+"°", cText3)
	}

	if !m.Cup && m.Mode == controller.ModeBrewing {
		f.Round(x, 146, W-x-12, 28, 14, cSurface, cSurface, 255)
		f.Outline(x, 146, W-x-12, 28, 14, 1, cBad)
		f.Icon(&g.IconAlert, x+10, 150, cBad)
		f.Text(&g.Medium, x+36, 165, "Place a cup", cText)
	}
	if m.Mode == controller.ModeBrewing {
		u.outlined(f, x, 192, W-x-12, 36, "Cancel", cHair2, cBad, func() { u.send("x") })
	}
}

// ---- settings ----

func (u *UI) settings(f *g.Frame) {
	p := u.M.Prefs
	rows := []struct {
		label, value string
		field        int
		v, step      int32
	}{
		{"Temperature", deci(int(p.BrewTemp)) + "°C", 0, p.BrewTemp, 5},
		{"Coffee per puck", deci(int(p.Dose)) + " g", 1, p.Dose, 5},
		{"Shot size", strconv.Itoa(int(p.ShotScale)) + " %", 2, p.ShotScale, 10},
		{"Standby after", idleText(p.IdleOffMin), 3, p.IdleOffMin, 5},
	}
	const rh = 28
	y := 34
	for _, r := range rows {
		f.Text(&g.Body, 16, y+19, r.label, cText2)
		f.Text(&g.Medium, 148, y+19, r.value, cText)
		field, v, step := r.field, r.v, r.step
		u.stepper(f, 256, y+rh/2, "–", r.label+" –", func() {
			u.send("P " + strconv.Itoa(field) + " " + strconv.Itoa(int(max(v-step, 0))))
		})
		u.stepper(f, 292, y+rh/2, "+", r.label+" +", func() {
			u.send("P " + strconv.Itoa(field) + " " + strconv.Itoa(int(v+step)))
		})
		y += rh
		f.Fill(16, y, W-32, 1, cHair)
	}
	s := p.Slots[0]
	on := s.Days == 0x1f && s.From == 405 && s.To == 540
	label := "Warm up weekdays at 06:45"
	if !on && s.Days != 0 {
		label = "Warm-up: custom schedule"
	}
	f.Text(&g.Body, 16, y+19, label, cText2)
	track, knob, kc := cHair2, float32(275), cText2
	if on {
		track, knob, kc = cAccent, 295, cBg
	}
	f.Round(266, y+5, 38, 18, 9, track, track, 255)
	f.Circle(knob, float32(y)+14, 6.5, kc)
	u.addButton("Warm up", 250, y, 62, rh, func() {
		if on {
			u.send("S 1 0 0 0")
		} else {
			u.send("S 1 31 405 540")
		}
	})
	y += rh
	f.Fill(16, y, W-32, 1, cHair)
	f.Text(&g.Body, 16, y+19, "Recipes", cText2)
	f.Right(&g.Medium, 304, y+19, "Edit  ›", cText)
	u.addButton("Recipes", 0, y, W, rh, func() { u.scr = scrRecipes; u.send("r") })
	u.outlined(f, 12, 206, W-24, 28, "Done", cHair2, cText, func() { u.scr = scrHome })
}

// stepper draws a round hairline +/– button centred at (cx, cy); name
// labels it for Find, e.g. "Temperature +".
func (u *UI) stepper(f *g.Frame, cx, cy int, label, name string, do func()) {
	f.Circle(float32(cx), float32(cy), 13, cSurface)
	f.Outline(cx-13, cy-13, 26, 26, 13, 1, cHair2)
	f.Center(&g.Title, cx-13, cy+6, 26, label, cText)
	u.addButton(name, cx-17, cy-16, 34, 32, do)
}

func idleText(m int32) string {
	if m == 0 {
		return "never"
	}
	return strconv.Itoa(int(m)) + " min"
}

// ---- stats ----

func (u *UI) stats(f *g.Frame) {
	m := &u.M
	total, most := 0, 1
	for _, d := range m.Drinks {
		total += d
		most = max(most, d)
	}
	end := f.Text(&g.Huge, 14, 82, strconv.Itoa(total), cText)
	noun := "drinks"
	if total == 1 {
		noun = "drink"
	}
	f.Text(&g.Body, end+8, 82, noun, cText3)
	y := 96
	for i := controller.RecipeID(0); i < controller.NumRecipes; i++ {
		d := m.Drinks[i]
		f.Text(&g.Small, 16, y+9, u.name(int(i)), cText2)
		f.Fill(84, y+5, 52, 1, cHair)
		if d > 0 {
			f.Round(84, y+4, max(4, 52*d/most), 3, 1, cAccent, cAccent, 255)
		}
		f.Right(&g.Medium, 152, y+10, strconv.Itoa(d), cText)
		y += 17
	}
	f.Fill(166, 40, 1, 156, cHair)

	avg, tavg := "–", "–"
	if m.Shots > 0 {
		avg = deci(m.ShotSum/m.Shots) + " s"
		tavg = deci(m.TempSum/m.Shots) + "°"
	}
	lines := []struct{ k, v string }{
		{"Shots", strconv.Itoa(m.Shots)},
		{"Avg shot", avg},
		{"Avg temp", tavg},
		{"Water", strconv.Itoa(m.WaterDml/10000) + "." + two(m.WaterDml/100%100) + " l"},
		{"Coffee", strconv.Itoa(m.GroundDg/10) + " g"},
		{"Faults", strconv.Itoa(m.Faults)},
		{"Boots", strconv.Itoa(m.Boots)},
		{"Watchdog", strconv.Itoa(m.Watchdogs)},
	}
	y = 56
	for _, l := range lines {
		f.Text(&g.Small, 180, y, l.k, cText3)
		f.Right(&g.Medium, 306, y, l.v, cText)
		y += 19
	}
	u.outlined(f, 12, 204, W-24, 30, "Done", cHair2, cText, func() { u.scr = scrHome })
}
