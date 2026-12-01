// Command fontgen pre-renders the touchscreen's fonts and icons into
// compact 4-bit alpha masks, so the Pico can draw anti-aliased text and
// icons with nothing but a table lookup and a blend.
//
//	go run ./cmd/fontgen   # writes ui/gfx/assets.bin and ui/gfx/assets_gen.go
//
// Fonts are the Go fonts (BSD licence, shipped with golang.org/x/image).
// Icons are drawn here from signed distance functions.
package main

import (
	"bytes"
	"fmt"
	"go/format"
	"image"
	"image/draw"
	"log"
	"math"
	"os"

	"golang.org/x/image/font"
	"golang.org/x/image/font/gofont/gomedium"
	"golang.org/x/image/font/gofont/goregular"
	"golang.org/x/image/font/opentype"
	"golang.org/x/image/math/fixed"
)

// Extra characters beyond printable ASCII, in glyph-table order after '~'.
var extras = []rune{'°', '·', '–', '›'}

type fontSpec struct {
	name string
	ttf  []byte
	px   float64
}

var fonts = []fontSpec{
	{"Small", goregular.TTF, 12},
	{"Body", goregular.TTF, 14},
	{"Medium", gomedium.TTF, 14},
	{"Title", gomedium.TTF, 18},
	{"Display", goregular.TTF, 30},
	{"Huge", goregular.TTF, 46},
}

var data bytes.Buffer
var src bytes.Buffer

// pack appends an alpha image as 4-bit pixels, two per byte, rows padded.
func pack(a *image.Alpha) uint32 {
	off := uint32(data.Len())
	b := a.Bounds()
	for y := b.Min.Y; y < b.Max.Y; y++ {
		for x := b.Min.X; x < b.Max.X; x += 2 {
			hi := a.AlphaAt(x, y).A >> 4
			lo := uint8(0)
			if x+1 < b.Max.X {
				lo = a.AlphaAt(x+1, y).A >> 4
			}
			data.WriteByte(hi<<4 | lo)
		}
	}
	return off
}

func genFont(f fontSpec) {
	tt, err := opentype.Parse(f.ttf)
	if err != nil {
		log.Fatal(err)
	}
	face, err := opentype.NewFace(tt, &opentype.FaceOptions{Size: f.px, DPI: 72, Hinting: font.HintingFull})
	if err != nil {
		log.Fatal(err)
	}
	m := face.Metrics()
	runes := []rune{}
	for r := rune(32); r <= 126; r++ {
		runes = append(runes, r)
	}
	runes = append(runes, extras...)
	fmt.Fprintf(&src, "\n// %s is Go %s at %.0f px.\nvar %s = Font{Ascent: %d, Descent: %d, Glyphs: []Glyph{\n",
		f.name, fontName(f), f.px, f.name, m.Ascent.Ceil(), m.Descent.Ceil())
	for _, r := range runes {
		dr, mask, mp, adv, ok := face.Glyph(fixed.Point26_6{}, r)
		if !ok {
			log.Fatalf("%s: no glyph %q", f.name, r)
		}
		w, h := dr.Dx(), dr.Dy()
		a := image.NewAlpha(image.Rect(0, 0, w, h))
		draw.Draw(a, a.Bounds(), mask, mp, draw.Src)
		off := pack(a)
		fmt.Fprintf(&src, "\t{W: %d, H: %d, X: %d, Y: %d, Adv: %d, Off: %d}, // %q\n", w, h, dr.Min.X, dr.Min.Y, adv.Round(), off, r)
	}
	src.WriteString("}}\n")
}

func fontName(f fontSpec) string {
	switch {
	case bytes.Equal(f.ttf, goregular.TTF):
		return "Regular"
	case bytes.Equal(f.ttf, gomedium.TTF):
		return "Medium"
	}
	return "Bold"
}

// ---- icons from signed distance functions (negative inside, in px) ----

type sdf func(x, y float64) float64

func circle(cx, cy, r float64) sdf {
	return func(x, y float64) float64 { return math.Hypot(x-cx, y-cy) - r }
}

func box(cx, cy, hw, hh, r float64) sdf {
	return func(x, y float64) float64 {
		dx := math.Abs(x-cx) - hw + r
		dy := math.Abs(y-cy) - hh + r
		return math.Hypot(math.Max(dx, 0), math.Max(dy, 0)) + math.Min(math.Max(dx, dy), 0) - r
	}
}

func ring(cx, cy, r, t float64) sdf {
	return func(x, y float64) float64 { return math.Abs(math.Hypot(x-cx, y-cy)-r) - t/2 }
}

func seg(ax, ay, bx, by, t float64) sdf {
	return func(x, y float64) float64 {
		px, py, vx, vy := x-ax, y-ay, bx-ax, by-ay
		h := math.Max(0, math.Min(1, (px*vx+py*vy)/(vx*vx+vy*vy)))
		return math.Hypot(px-vx*h, py-vy*h) - t/2
	}
}

func union(fs ...sdf) sdf {
	return func(x, y float64) float64 {
		d := math.Inf(1)
		for _, f := range fs {
			d = math.Min(d, f(x, y))
		}
		return d
	}
}

func minus(a, b sdf) sdf {
	return func(x, y float64) float64 { return math.Max(a(x, y), -b(x, y)) }
}

func clipX(a sdf, minX float64) sdf {
	return func(x, y float64) float64 { return math.Max(a(x, y), minX-x) }
}

func clipY(a sdf, maxY float64) sdf {
	return func(x, y float64) float64 { return math.Max(a(x, y), y-maxY) }
}

// rot rotates the plane around (cx, cy) before evaluating f.
func rot(f sdf, cx, cy, deg float64) sdf {
	s, c := math.Sincos(deg * math.Pi / 180)
	return func(x, y float64) float64 {
		dx, dy := x-cx, y-cy
		return f(cx+dx*c+dy*s, cy-dx*s+dy*c)
	}
}

// line turns a filled shape into its outline, w px wide.
func line(f sdf, w float64) sdf {
	return func(x, y float64) float64 { return math.Abs(f(x, y)) - w/2 }
}

// cupBody is a cup shape with square top corners and a rounded base.
func cupBody(x0, y0, x1, y1 float64) sdf {
	cx, hw, hh := (x0+x1)/2, (x1-x0)/2, (y1-y0)/2
	rb := math.Min(hw, hh) * 0.7
	return union(box(cx, (y0+y1)/2, hw, hh, rb), box(cx, y0+rb/2, hw, rb/2, 0))
}

// cup is a line-art cup with a handle, strokes w px wide.
func cup(x0, y0, x1, y1, w float64) sdf {
	hr := math.Max(2.6, (y1-y0)*0.24)
	cy := y0 + (y1-y0)*0.4
	handle := clipX(ring(x1, cy, hr, w), x1+w/2)
	return union(line(cupBody(x0, y0, x1, y1), w), handle)
}

func steam(x, y0, y1, w float64) sdf {
	m := (y0 + y1) / 2
	return union(seg(x, y1, x-1.5, m, w), seg(x-1.5, m, x, y0, w))
}

func saucer(x0, x1, y, w float64) sdf { return seg(x0, y, x1, y, w) }

const lw = 1.6 // icon line width

var icons = []struct {
	name string
	size int
	f    sdf
}{
	{"IconEspresso", 32, union(cup(9, 14, 21, 24, lw), saucer(6, 26, 27.5, lw), steam(13, 5, 10.5, 1.3), steam(17.5, 6, 10.5, 1.3))},
	{"IconDoppio", 32, union(cup(3.5, 15, 12.5, 24, lw), cup(17, 15, 26, 24, lw), saucer(2, 30, 27.5, lw), steam(8, 6, 11.5, 1.3), steam(21.5, 6, 11.5, 1.3))},
	{"IconRistretto", 32, union(cup(10.5, 17, 19.5, 24, lw), saucer(8, 24, 27.5, lw), steam(15, 9, 13.5, 1.3))},
	{"IconLungo", 32, union(cup(9, 8, 20, 26, lw), saucer(6.5, 25, 29, lw))},
	{"IconAmericano", 32, union(cup(6.5, 10, 21.5, 28, lw), steam(11.5, 2, 7.5, 1.3), steam(16.5, 2, 7.5, 1.3))},
	{"IconWater", 32, line(union(circle(16, 19.5, 7.5), rot(box(16, 14.5, 5.3, 5.3, 0.6), 16, 14.5, 45)), lw)},
	{"IconPower", 20, union(clipY(minus(ring(10, 11, 6.2, 1.6), box(10, 3.5, 3.4, 4, 0)), 30), seg(10, 2.5, 10, 9.5, 1.6))},
	{"IconGear", 20, union(line(gear(), 1.4), ring(10, 10, 2.6, 1.4))},
	{"IconStats", 20, union(seg(5, 16, 5, 11, 1.8), seg(10, 16, 10, 5, 1.8), seg(15, 16, 15, 8.5, 1.8))},
	{"IconCheck", 20, union(seg(4.5, 10.5, 8.5, 14.5, 1.8), seg(8.5, 14.5, 15.5, 6, 1.8))},
	{"IconCup", 64, union(cup(18, 27, 42, 47, 2.2), saucer(12, 50, 52, 2.2), steam(26, 9, 20, 1.8), steam(34, 10, 20, 1.8))},
	{"IconAlert", 20, union(line(union(seg(10, 3.5, 3.5, 16, 0.01), seg(10, 3.5, 16.5, 16, 0.01), seg(3.5, 16, 16.5, 16, 0.01), tri()), 1.5), seg(10, 8, 10, 11.5, 1.6), circle(10, 14, 0.9))},
}

func tri() sdf {
	// filled triangle (3.5,16) (10,3.5) (16.5,16) via half-planes
	return func(x, y float64) float64 {
		d1 := y - 16
		d2 := ((10-3.5)*(y-16) - (3.5-16)*(x-3.5)) / math.Hypot(6.5, 12.5) * -1
		d3 := ((16.5-10)*(y-3.5) - (16-3.5)*(x-10)) / math.Hypot(6.5, 12.5) * -1
		return math.Max(d1, math.Max(d2, d3))
	}
}

func gear() sdf {
	parts := []sdf{circle(10, 10, 6.2)}
	for i := 0; i < 8; i++ {
		parts = append(parts, rot(box(10, 3, 1.6, 2, 0.6), 10, 10, float64(i)*45))
	}
	return minus(union(parts...), circle(10, 10, 2.6))
}

func genIcon(name string, n int, f sdf) {
	a := image.NewAlpha(image.Rect(0, 0, n, n))
	const ss = 4 // supersampling
	for y := 0; y < n; y++ {
		for x := 0; x < n; x++ {
			cov := 0.0
			for sy := 0; sy < ss; sy++ {
				for sx := 0; sx < ss; sx++ {
					px := float64(x) + (float64(sx)+0.5)/ss
					py := float64(y) + (float64(sy)+0.5)/ss
					d := f(px, py)
					cov += math.Max(0, math.Min(1, 0.5-d*ss/2))
				}
			}
			a.Pix[y*n+x] = uint8(math.Round(cov / (ss * ss) * 255))
		}
	}
	off := pack(a)
	fmt.Fprintf(&src, "\n// %s is a %d px icon.\nvar %s = Icon{W: %d, H: %d, Off: %d}\n", name, n, name, n, n, off)
}

func main() {
	src.WriteString("// Code generated by cmd/fontgen; DO NOT EDIT.\n\npackage gfx\n")
	for _, f := range fonts {
		genFont(f)
	}
	for _, ic := range icons {
		genIcon(ic.name, ic.size, ic.f)
	}
	if err := os.WriteFile("ui/gfx/assets.bin", data.Bytes(), 0o644); err != nil {
		log.Fatal(err)
	}
	code, err := format.Source(src.Bytes())
	if err != nil {
		log.Fatal(err)
	}
	if err := os.WriteFile("ui/gfx/assets_gen.go", code, 0o644); err != nil {
		log.Fatal(err)
	}
	fmt.Printf("assets: %d bytes of glyph and icon data\n", data.Len())
}
