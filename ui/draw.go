package ui

import (
	"image/color"
	"strconv"

	"github.com/lmis/coffee-machine/controller"
	"tinygo.org/x/tinyfont"
	"tinygo.org/x/tinyfont/freesans"
)

// Palette: dark roast background, crema accent.
var (
	cBg     = color.RGBA{0x1b, 0x15, 0x12, 0xff}
	cPanel  = color.RGBA{0x2c, 0x23, 0x1e, 0xff}
	cPanel2 = color.RGBA{0x3a, 0x2e, 0x27, 0xff}
	cText   = color.RGBA{0xf3, 0xe9, 0xdc, 0xff}
	cMuted  = color.RGBA{0xa8, 0x99, 0x8a, 0xff}
	cCrema  = color.RGBA{0xd9, 0xa4, 0x5b, 0xff}
	cOK     = color.RGBA{0x5c, 0xc2, 0x8a, 0xff}
	cWarn   = color.RGBA{0xf0, 0xae, 0x2c, 0xff}
	cBad    = color.RGBA{0xf0, 0x55, 0x55, 0xff}
	cWater  = color.RGBA{0x58, 0xa6, 0xea, 0xff}
	cDark   = color.RGBA{0x12, 0x0e, 0x0c, 0xff}
)

var (
	fSmall = &freesans.Regular9pt7b
	fBold  = &freesans.Bold9pt7b
	fMid   = &freesans.Bold12pt7b
	fBig   = &freesans.Bold18pt7b
)

// Draw redraws the screen if anything changed. It reports whether it drew.
func (u *UI) Draw(c Canvas) bool {
	if !u.dirty {
		return false
	}
	u.dirty = false
	u.buttons = u.buttons[:0]
	c.FillRectangle(0, 0, W, H, cBg)
	u.header(c)
	switch {
	case !u.M.Known:
		center(c, fMid, 0, 120, W, "Connecting...", cMuted)
	case u.scr == scrSettings:
		u.settings(c)
	case u.scr == scrStats:
		u.stats(c)
	case u.brewing():
		u.brewScreen(c)
	default:
		u.home(c)
	}
	c.Display()
	return true
}

func text(c Canvas, f tinyfont.Fonter, x, y int16, s string, col color.RGBA) {
	tinyfont.WriteLine(c, f, x, y, s, col)
}

func width(f tinyfont.Fonter, s string) int16 {
	_, w := tinyfont.LineWidth(f, s)
	return int16(w)
}

// center writes s centred horizontally in [x, x+w) with baseline y.
func center(c Canvas, f tinyfont.Fonter, x, y, w int16, s string, col color.RGBA) {
	text(c, f, x+(w-width(f, s))/2, y, s, col)
}

func (u *UI) addButton(x, y, w, h int16, do func()) {
	u.buttons = append(u.buttons, button{x, y, w, h, do})
}

// btn draws a labelled button and registers its action.
func (u *UI) btn(c Canvas, x, y, w, h int16, label string, bg, fg color.RGBA, do func()) {
	c.FillRectangle(x, y, w, h, bg)
	c.FillRectangle(x, y+h-3, w, 3, cDark) // a little depth
	center(c, fBold, x, y+h/2+5, w, label, fg)
	u.addButton(x, y, w, h, do)
}

// ---- header: state, temperature, clock ----

func (u *UI) header(c Canvas) {
	m := &u.M
	c.FillRectangle(0, 0, W, 30, cPanel)
	label, col := "READY", cOK
	switch {
	case !m.Known:
		label, col = "...", cMuted
	case m.Mode == controller.ModeHalted:
		label, col = "HALTED", cBad
	case m.Standby:
		label, col = "STANDBY", cMuted
	case u.brewing():
		label, col = "BREWING", cWarn
	case m.Temp < m.Setpoint-10:
		label, col = "HEATING", cWarn
	case m.WaterLow || m.BeansLow || m.BinFull:
		label, col = "CHECK", cBad
	}
	c.FillRectangle(8, 10, 10, 10, col)
	text(c, fBold, 24, 21, label, col)
	if m.Known {
		t := deci(m.Temp) + " C"
		text(c, fSmall, 140, 21, t, cText)
	}
	if ct := clockText(m.Clock); ct != "" {
		text(c, fSmall, W-8-width(fSmall, ct), 21, ct, cMuted)
	}
}

// ---- home: the drink menu ----

func (u *UI) home(c Canvas) {
	m := &u.M
	// One line for what needs attention, or the last result.
	msg, col := "", cMuted
	switch {
	case u.toast != "":
		msg, col = u.toast, cCrema
	case m.Mode == controller.ModeHalted:
		msg, col = "Halted: "+m.Fault.String()+". Power cycle to reset.", cBad
	case m.WaterLow:
		msg, col = "Refill the water tank", cWater
	case m.BeansLow:
		msg, col = "Add beans", cWarn
	case m.BinFull:
		msg, col = "Empty the grounds bin", cWarn
	case m.Standby:
		msg = "Tap a drink to wake and brew"
	case m.Temp < m.Setpoint-10:
		msg = "Heating up. You can order now."
	default:
		msg = "Choose a drink"
	}
	center(c, fSmall, 0, 50, W, msg, col)

	const tw, th, gap, x0, y0 = 98, 60, 7, 8, 58
	for i := controller.RecipeID(0); i < controller.NumRecipes; i++ {
		col, row := int16(i%3), int16(i/3)
		x, y := x0+col*(tw+gap), y0+row*(th+gap)
		bg := cPanel2
		if i == controller.Doppio {
			bg = cCrema
		}
		fg := cText
		if i == controller.Doppio {
			fg = cDark
		}
		if m.Standby {
			bg = cPanel
		}
		c.FillRectangle(x, y, tw, th, bg)
		if m.Standby {
			fg = cMuted
		}
		center(c, fBold, x, y+25, tw, drinkName(i), fg)
		center(c, fSmall, x, y+47, tw, drinkSize(i, &m.Prefs), fg)
		id := i
		u.addButton(x, y, tw, th, func() { u.send("b " + strconv.Itoa(int(id))) })
	}

	by := int16(H - 44)
	power := "Off"
	if m.Standby {
		power = "On"
	}
	u.btn(c, 8, by, 98, 36, power, cPanel2, cText, func() {
		if u.M.Standby {
			u.send("o 1")
		} else {
			u.send("o 0")
		}
	})
	u.btn(c, 111, by, 98, 36, "Settings", cPanel2, cText, func() { u.scr = scrSettings; u.send("p") })
	u.btn(c, 214, by, 98, 36, "Stats", cPanel2, cText, func() { u.scr = scrStats; u.send("t") })
}

func drinkName(id controller.RecipeID) string {
	switch id {
	case controller.Espresso:
		return "Espresso"
	case controller.Doppio:
		return "Doppio"
	case controller.Ristretto:
		return "Ristretto"
	case controller.Lungo:
		return "Lungo"
	case controller.Americano:
		return "Americano"
	case controller.HotWater:
		return "Hot water"
	}
	return "?"
}

func drinkSize(id controller.RecipeID, p *controller.Prefs) string {
	d := &controller.Recipes[id]
	scale := int(p.ShotScale)
	if scale == 0 {
		scale = 100
	}
	ml := (int(d.Shot)*scale/100*int(d.Pucks) + int(d.Water)) / 10
	if d.Pucks == 0 {
		return strconv.Itoa(ml) + " ml"
	}
	g := int(p.Dose) * int(d.Pucks) / 10
	return strconv.Itoa(g) + " g  " + strconv.Itoa(ml) + " ml"
}

// ---- brewing ----

func stepText(st controller.Step) string {
	switch st.Op {
	case controller.OpHeat:
		return "Heating to " + deci(int(st.Arg)) + " C"
	case controller.OpGrind:
		return "Grinding " + deci(int(st.Arg)) + " g"
	case controller.OpTamp:
		return "Tamping"
	case controller.OpExtract:
		return "Extracting " + strconv.Itoa(int(st.Arg)/10) + " ml"
	case controller.OpEject:
		return "Ejecting the puck"
	case controller.OpHotWater:
		return "Adding " + strconv.Itoa(int(st.Arg)/10) + " ml hot water"
	}
	return ""
}

func (u *UI) brewScreen(c Canvas) {
	m := &u.M
	name := "Cleaning up"
	if m.Mode == controller.ModeBrewing && m.Recipe < int(controller.NumRecipes) {
		name = drinkName(controller.RecipeID(m.Recipe))
	}
	center(c, fBig, 0, 72, W, name, cText)

	n := 0
	for n < controller.MaxSteps && u.recipe.Steps[n].Op != controller.OpEnd {
		n++
	}
	idx := u.stepIdx
	if idx < 0 {
		idx = 0
	}
	// Progress: one segment per step.
	if n > 0 && m.Mode == controller.ModeBrewing {
		const x0, y0, total = 16, 92, W - 32
		seg := int16(total / n)
		for i := 0; i < n; i++ {
			col := cPanel2
			switch {
			case i < idx:
				col = cCrema
			case i == idx:
				col = cWarn
			}
			c.FillRectangle(x0+int16(i)*seg, y0, seg-3, 10, col)
		}
		if idx < n {
			center(c, fMid, 0, 136, W, stepText(u.recipe.Steps[idx]), cCrema)
		}
	}
	if m.Mode == controller.ModeCleanup {
		center(c, fSmall, 0, 120, W, "stopped: "+m.Fault.String(), cBad)
	}
	if !m.Cup && m.Mode == controller.ModeBrewing {
		c.FillRectangle(16, 148, W-32, 26, cBad)
		center(c, fBold, 16, 166, W-32, "Place a cup under the spout", cText)
	} else {
		center(c, fSmall, 0, 166, W, "Boiler "+deci(m.Temp)+" C", cMuted)
	}
	if m.Mode == controller.ModeBrewing {
		u.btn(c, 60, H-50, 200, 42, "Cancel", cBad, cText, func() { u.send("x") })
	}
}

// ---- settings ----

func (u *UI) settings(c Canvas) {
	p := u.M.Prefs
	rows := []struct {
		label, value string
		field        int
		v, step      int32
	}{
		{"Temperature", deci(int(p.BrewTemp)) + " C", 0, p.BrewTemp, 5},
		{"Dose / puck", deci(int(p.Dose)) + " g", 1, p.Dose, 5},
		{"Shot size", strconv.Itoa(int(p.ShotScale)) + " %", 2, p.ShotScale, 10},
		{"Standby after", idleText(p.IdleOffMin), 3, p.IdleOffMin, 5},
	}
	const rh = 32
	y := int16(34)
	for _, r := range rows {
		c.FillRectangle(8, y, W-16, rh-4, cPanel)
		text(c, fSmall, 16, y+20, r.label, cMuted)
		text(c, fBold, 140, y+20, r.value, cText)
		field, v, step := r.field, r.v, r.step
		u.btn(c, W-92, y+2, 38, rh-8, "-", cPanel2, cText, func() {
			nv := v - step
			if nv < 0 {
				nv = 0
			}
			u.send("P " + strconv.Itoa(field) + " " + strconv.Itoa(int(nv)))
		})
		u.btn(c, W-48, y+2, 38, rh-8, "+", cPanel2, cText, func() {
			u.send("P " + strconv.Itoa(field) + " " + strconv.Itoa(int(v+step)))
		})
		y += rh
	}
	// Weekday breakfast warm-up as a single toggle; the console sets others.
	s := p.Slots[0]
	on := s.Days == 0x1f && s.From == 405 && s.To == 540
	c.FillRectangle(8, y, W-16, rh-4, cPanel)
	text(c, fSmall, 16, y+20, "Warm up weekdays 06:45", cMuted)
	label, bg, fg := "Off", cPanel2, cText
	if on {
		label, bg, fg = "On", cOK, cDark
	} else if s.Days != 0 {
		label = "Custom"
	}
	u.btn(c, W-92, y+2, 82, rh-8, label, bg, fg, func() {
		if on {
			u.send("S 1 0 0 0")
		} else {
			u.send("S 1 31 405 540")
		}
	})
	u.btn(c, 8, H-38, W-16, 32, "Done", cCrema, cDark, func() { u.scr = scrHome })
}

func idleText(m int32) string {
	if m == 0 {
		return "never"
	}
	return strconv.Itoa(int(m)) + " min"
}

// ---- stats ----

func (u *UI) stats(c Canvas) {
	m := &u.M
	y := int16(52)
	max := 1
	total := 0
	for _, d := range m.Drinks {
		if d > max {
			max = d
		}
		total += d
	}
	noun := " drinks"
	if total == 1 {
		noun = " drink"
	}
	text(c, fBold, 12, y-6, strconv.Itoa(total)+noun, cText)
	for i := controller.RecipeID(0); i < controller.NumRecipes; i++ {
		y += 22
		d := m.Drinks[i]
		text(c, fSmall, 12, y, drinkName(i), cMuted)
		bw := int16(44 * d / max)
		if d > 0 && bw < 2 {
			bw = 2
		}
		c.FillRectangle(98, y-10, bw, 10, cCrema)
		n := strconv.Itoa(d)
		text(c, fSmall, 164-width(fSmall, n), y, n, cText)
	}
	avg, tavg := "-", "-"
	if m.Shots > 0 {
		avg = deci(m.ShotSum/m.Shots) + "s"
		tavg = deci(m.TempSum/m.Shots) + "C"
	}
	lines := []struct{ k, v string }{
		{"Shots", strconv.Itoa(m.Shots)},
		{"Shot avg", avg},
		{"Temp", tavg},
		{"Water", strconv.Itoa(m.WaterDml/10000) + "." + two(m.WaterDml/100%100) + " l"},
		{"Coffee", strconv.Itoa(m.GroundDg/10) + " g"},
		{"Faults", strconv.Itoa(m.Faults)},
		{"Boots", strconv.Itoa(m.Boots)},
		{"Watchdog", strconv.Itoa(m.Watchdogs)},
	}
	c.FillRectangle(176, 36, 1, 158, cPanel2)
	y = 52
	for _, l := range lines {
		text(c, fSmall, 186, y, l.k, cMuted)
		text(c, fSmall, W-10-width(fSmall, l.v), y, l.v, cText)
		y += 19
	}
	u.btn(c, 8, H-38, W-16, 32, "Done", cCrema, cDark, func() { u.scr = scrHome })
}
