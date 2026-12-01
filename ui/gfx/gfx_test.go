package gfx

import (
	"image"
	"image/png"
	"os"
	"path/filepath"
	"testing"
)

func TestMixEnds(t *testing.T) {
	a, b := Hex(0x102030), Hex(0xf0e0d0)
	if Mix(a, b, 0) != a || Mix(a, b, 255) != b {
		t.Error("mix endpoints")
	}
}

func TestChangedRows(t *testing.T) {
	var f Frame
	n := 0
	f.Changed(func(y0, y1 int) { n++ })
	f.Changed(func(y0, y1 int) { t.Errorf("unchanged frame sent rows %d-%d", y0, y1) })
	f.Fill(10, 100, 5, 3, Hex(0xffffff))
	var spans [][2]int
	f.Changed(func(y0, y1 int) { spans = append(spans, [2]int{y0, y1}) })
	if len(spans) != 1 || spans[0] != [2]int{100, 103} {
		t.Errorf("spans %v", spans)
	}
}

func TestGlyphsInBounds(t *testing.T) {
	for _, ft := range []*Font{&Small, &Body, &Medium, &Title, &Display, &Huge} {
		for _, g := range ft.Glyphs {
			if int(g.Off)+(int(g.W)+1)/2*int(g.H) > len(assets) {
				t.Fatal("glyph past end of assets")
			}
		}
	}
}

// TestPreview writes a specimen when SCREENSHOTS is set.
func TestPreview(t *testing.T) {
	dir := os.Getenv("SCREENSHOTS")
	if dir == "" {
		t.Skip("set SCREENSHOTS to write a specimen")
	}
	var f Frame
	f.Gradient(0, 0, W, H, Hex(0x1a1310), Hex(0x2a1f19))
	x := 10
	for _, ic := range []*Icon{&IconEspresso, &IconDoppio, &IconRistretto, &IconLungo, &IconAmericano, &IconWater} {
		f.Card(x, 10, 44, 44, 10, Hex(0x3a2d25), Hex(0x2e241e))
		f.Icon(ic, x+6, 16, Hex(0xf3e9dc))
		x += 50
	}
	x = 10
	for _, ic := range []*Icon{&IconPower, &IconGear, &IconStats, &IconCheck, &IconAlert} {
		f.Icon(ic, x, 64, Hex(0xd9a45b))
		x += 28
	}
	f.Icon(&IconCup, 240, 60, Hex(0xd9a45b))
	f.Ring(272, 92, 40, 7, 0.62, Hex(0xd9a45b), Hex(0x3a2d25))
	f.Text(&Huge, 10, 140, "92.4°", Hex(0xf3e9dc))
	f.Text(&Display, 130, 136, "Doppio", Hex(0xf3e9dc))
	f.Text(&Title, 10, 172, "Extracting 30 ml", Hex(0xd9a45b))
	f.Text(&Medium, 10, 196, "Medium 14 · 18 g · 60 ml", Hex(0xf3e9dc))
	f.Text(&Body, 10, 214, "Body 14 – Heating up, you can order now.", Hex(0xc9b9a8))
	f.Text(&Small, 10, 232, "Small 12 – Mon 07:02 · boiler 91.8°C", Hex(0xa8998a))
	img := image.NewRGBA(image.Rect(0, 0, W, H))
	f.RGBA(img.Pix)
	big := image.NewRGBA(image.Rect(0, 0, W*2, H*2))
	for y := 0; y < H*2; y++ {
		for x := 0; x < W*2; x++ {
			big.Set(x, y, img.At(x/2, y/2))
		}
	}
	out, _ := os.Create(filepath.Join(dir, "touch-specimen.png"))
	defer out.Close()
	png.Encode(out, big)
}
