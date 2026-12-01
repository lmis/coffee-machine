// Package gfx is a small anti-aliased 2D renderer for a 320×240 RGB565
// display: rounded rectangles, gradients, soft shadows, rings, and text and
// icons pre-rendered by cmd/fontgen as 4-bit alpha masks. It draws into a
// frame in RAM (150 KB, fine on an RP2040) that is then sent to the panel,
// so there is no flicker and only changed rows need to be transmitted.
package gfx

import (
	_ "embed"
	"math"
)

// Frame size.
const (
	W = 320
	H = 240
)

//go:embed assets.bin
var assets string

// Color is RGB565, the panel's native format.
type Color uint16

// RGB packs an 8-bit-per-channel colour.
func RGB(r, g, b uint8) Color {
	return Color(uint16(r&0xf8)<<8 | uint16(g&0xfc)<<3 | uint16(b)>>3)
}

// Hex packs 0xRRGGBB.
func Hex(v uint32) Color { return RGB(uint8(v>>16), uint8(v>>8), uint8(v)) }

func (c Color) rgb() (r, g, b uint32) {
	return uint32(c>>11) & 31, uint32(c>>5) & 63, uint32(c) & 31
}

// Mix blends src over dst with alpha a (0..255).
func Mix(dst, src Color, a uint32) Color {
	if a >= 255 {
		return src
	}
	if a == 0 {
		return dst
	}
	dr, dg, db := dst.rgb()
	sr, sg, sb := src.rgb()
	r := (dr*(255-a) + sr*a) / 255
	g := (dg*(255-a) + sg*a) / 255
	b := (db*(255-a) + sb*a) / 255
	return Color(r<<11 | g<<5 | b)
}

// Frame is the image being drawn.
type Frame struct {
	Pix  [W * H]uint16
	rows [H]uint32 // row checksums of what the panel shows
}

func (f *Frame) put(x, y int, c Color, a uint32) {
	if x < 0 || y < 0 || x >= W || y >= H || a == 0 {
		return
	}
	i := y*W + x
	if a >= 255 {
		f.Pix[i] = uint16(c)
	} else {
		f.Pix[i] = uint16(Mix(Color(f.Pix[i]), c, a))
	}
}

// Fill paints a rectangle.
func (f *Frame) Fill(x, y, w, h int, c Color) {
	for yy := max(y, 0); yy < min(y+h, H); yy++ {
		row := f.Pix[yy*W : yy*W+W]
		for xx := max(x, 0); xx < min(x+w, W); xx++ {
			row[xx] = uint16(c)
		}
	}
}

// bayer is a 4×4 ordered-dither matrix, scaled to 0..7.
var bayer = [16]uint8{0, 4, 1, 5, 6, 2, 7, 3, 1, 5, 0, 4, 7, 3, 6, 2}

// Backdrop paints a full-quality vertical gradient between two 24-bit
// colours, dithered so dark tones don't band in 16-bit colour.
func (f *Frame) Backdrop(x, y, w, h int, top, bottom uint32) {
	tr, tg, tb := int(top>>16&255), int(top>>8&255), int(top&255)
	br, bg, bb := int(bottom>>16&255), int(bottom>>8&255), int(bottom&255)
	for yy := max(y, 0); yy < min(y+h, H); yy++ {
		t := (yy - y) * 256 / max(h-1, 1)
		r := tr*256 + (br-tr)*t
		g := tg*256 + (bg-tg)*t
		b := tb*256 + (bb-tb)*t
		for xx := max(x, 0); xx < min(x+w, W); xx++ {
			d := int(bayer[(yy&3)*4+(xx&3)]) * 32 // 0..224 in 1/256 units
			rr, gg, bb2 := min((r+d*8)>>8, 255), min((g+d*4)>>8, 255), min((b+d*8)>>8, 255)
			f.Pix[yy*W+xx] = uint16(RGB(uint8(rr), uint8(gg), uint8(bb2)))
		}
	}
}

// Gradient paints a rectangle shading from top colour c0 to bottom c1.
func (f *Frame) Gradient(x, y, w, h int, c0, c1 Color) {
	for yy := 0; yy < h; yy++ {
		f.Fill(x, y+yy, w, 1, Mix(c0, c1, uint32(yy*255/max(h-1, 1))))
	}
}

func coverage(d float32) uint32 {
	switch {
	case d <= -0.5:
		return 255
	case d >= 0.5:
		return 0
	}
	return uint32((0.5 - d) * 255)
}

func hypot(x, y float32) float32 { return float32(math.Sqrt(float64(x*x + y*y))) }

// Round paints an anti-aliased rounded rectangle shading from c0 at the
// top to c1 at the bottom, with overall opacity a.
func (f *Frame) Round(x, y, w, h, r int, c0, c1 Color, a uint32) {
	r = min(r, w/2, h/2)
	rf := float32(r)
	for yy := 0; yy < h; yy++ {
		c := c0
		if c0 != c1 {
			c = Mix(c0, c1, uint32(yy*255/max(h-1, 1)))
		}
		for xx := 0; xx < w; xx++ {
			cov := uint32(255)
			var cx, cy float32 = -1, -1
			switch {
			case xx < r:
				cx = rf
			case xx >= w-r:
				cx = float32(w - r)
			}
			switch {
			case yy < r:
				cy = rf
			case yy >= h-r:
				cy = float32(h - r)
			}
			if cx >= 0 && cy >= 0 {
				cov = coverage(hypot(float32(xx)+0.5-cx, float32(yy)+0.5-cy) - rf)
			}
			f.put(x+xx, y+yy, c, cov*a/255)
		}
	}
}

// Outline strokes the inside edge of a rounded rectangle with a line of
// width t, anti-aliased: hairline borders.
func (f *Frame) Outline(x, y, w, h, r int, t float32, c Color) {
	rf := float32(min(r, w/2, h/2))
	hw, hh := float32(w)/2, float32(h)/2
	cx, cy := float32(x)+hw, float32(y)+hh
	for yy := y; yy < y+h; yy++ {
		py := abs32(float32(yy)+0.5-cy) - hh + rf
		for xx := x; xx < x+w; xx++ {
			px := abs32(float32(xx)+0.5-cx) - hw + rf
			if px < -t-1-rf && py < -t-1-rf {
				continue // deep inside: nothing to draw
			}
			d := hypot(max(px, 0), max(py, 0)) + min(max(px, py), 0) - rf
			f.put(xx, yy, c, coverage(abs32(d+t/2)-t/2))
		}
	}
}

// Card paints a rounded rectangle with a soft drop shadow.
func (f *Frame) Card(x, y, w, h, r int, c0, c1 Color) {
	for i := 4; i >= 1; i-- {
		f.Round(x-i+1, y-i+3, w+2*i-2, h+2*i-2, r+i, 0, 0, uint32(22/i))
	}
	f.Round(x, y, w, h, r, c0, c1, 255)
}

// Circle paints an anti-aliased disc.
func (f *Frame) Circle(cx, cy, r float32, c Color) {
	for y := int(cy - r - 1); y <= int(cy+r+1); y++ {
		for x := int(cx - r - 1); x <= int(cx+r+1); x++ {
			f.put(x, y, c, coverage(hypot(float32(x)+0.5-cx, float32(y)+0.5-cy)-r))
		}
	}
}

// Ring paints an anti-aliased ring of radius r and thickness t, the first
// frac (0..1) of it clockwise from 12 o'clock in c and the rest in track.
func (f *Frame) Ring(cx, cy, r, t, frac float32, c, track Color) {
	ro := r + t/2 + 1
	for y := int(cy - ro); y <= int(cy+ro); y++ {
		for x := int(cx - ro); x <= int(cx+ro); x++ {
			dx, dy := float32(x)+0.5-cx, float32(y)+0.5-cy
			d := hypot(dx, dy)
			cov := coverage(abs32(d-r) - t/2)
			if cov == 0 {
				continue
			}
			ang := float32(math.Atan2(float64(dx), float64(-dy)))
			if ang < 0 {
				ang += 2 * math.Pi
			}
			col := track
			if ang/(2*math.Pi) <= frac {
				col = c
			}
			f.put(x, y, col, cov)
		}
	}
	// Rounded caps on the coloured arc.
	if frac > 0 && frac < 1 {
		f.Circle(cx, cy-r, t/2, c)
		s, co := math.Sincos(float64(frac) * 2 * math.Pi)
		f.Circle(cx+r*float32(s), cy-r*float32(co), t/2, c)
	}
}

func abs32(v float32) float32 {
	if v < 0 {
		return -v
	}
	return v
}

// ---- masks: glyphs and icons ----

func (f *Frame) mask(off uint32, w, h, x, y int, c Color) {
	stride := (w + 1) / 2
	for yy := 0; yy < h; yy++ {
		base := int(off) + yy*stride
		for xx := 0; xx < w; xx++ {
			b := assets[base+xx/2]
			v := uint32(b >> 4)
			if xx&1 == 1 {
				v = uint32(b & 15)
			}
			if v != 0 {
				f.put(x+xx, y+yy, c, v*17)
			}
		}
	}
}

// Glyph is one pre-rendered character.
type Glyph struct {
	W, H uint8
	X, Y int8 // offset of the bitmap from the pen position (Y up is negative)
	Adv  uint8
	Off  uint32
}

// Font is a set of glyphs for printable ASCII plus a few extras.
type Font struct {
	Ascent, Descent int
	Glyphs          []Glyph
}

func (ft *Font) glyph(r rune) *Glyph {
	i := -1
	switch {
	case r >= 32 && r <= 126:
		i = int(r - 32)
	case r == '°':
		i = 95
	case r == '·':
		i = 96
	case r == '–':
		i = 97
	case r == '›':
		i = 98
	}
	if i < 0 || i >= len(ft.Glyphs) {
		i = '?' - 32
	}
	return &ft.Glyphs[i]
}

// Width is the advance width of s in px.
func (ft *Font) Width(s string) int {
	w := 0
	for _, r := range s {
		w += int(ft.glyph(r).Adv)
	}
	return w
}

// Text draws s with its baseline at y and returns the pen x after it.
func (f *Frame) Text(ft *Font, x, y int, s string, c Color) int {
	for _, r := range s {
		g := ft.glyph(r)
		if g.W > 0 {
			f.mask(g.Off, int(g.W), int(g.H), x+int(g.X), y+int(g.Y), c)
		}
		x += int(g.Adv)
	}
	return x
}

// Center draws s centred in [x, x+w).
func (f *Frame) Center(ft *Font, x, y, w int, s string, c Color) {
	f.Text(ft, x+(w-ft.Width(s))/2, y, s, c)
}

// Right draws s ending at x.
func (f *Frame) Right(ft *Font, x, y int, s string, c Color) {
	f.Text(ft, x-ft.Width(s), y, s, c)
}

// Icon is a pre-rendered alpha mask.
type Icon struct {
	W, H int
	Off  uint32
}

// Icon draws an icon tinted c with its top-left at (x, y).
func (f *Frame) Icon(ic *Icon, x, y int, c Color) {
	f.mask(ic.Off, ic.W, ic.H, x, y, c)
}

// ---- output ----

// Changed calls send for each run of rows that differ from what was last
// sent, so the panel only receives what changed.
func (f *Frame) Changed(send func(y0, y1 int)) {
	start := -1
	for y := 0; y <= H; y++ {
		changed := false
		if y < H {
			var h uint32 = 2166136261
			for _, p := range f.Pix[y*W : y*W+W] {
				h = (h ^ uint32(p)) * 16777619
			}
			changed = h != f.rows[y]
			f.rows[y] = h
		}
		switch {
		case changed && start < 0:
			start = y
		case !changed && start >= 0:
			send(start, y)
			start = -1
		}
	}
}

// RGBA converts the frame to 8-bit RGBA (for browsers and PNGs).
func (f *Frame) RGBA(dst []byte) {
	for i, p := range f.Pix {
		c := Color(p)
		r, g, b := c.rgb()
		dst[i*4] = uint8(r<<3 | r>>2)
		dst[i*4+1] = uint8(g<<2 | g>>4)
		dst[i*4+2] = uint8(b<<3 | b>>2)
		dst[i*4+3] = 255
	}
}
