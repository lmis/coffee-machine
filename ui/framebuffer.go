package ui

import (
	"image"
	"image/color"
)

// Framebuffer is an in-memory Canvas, used by the simulator, the browser
// test bench and tests. Pix is RGBA, W*H*4 bytes.
type Framebuffer struct {
	Pix []byte
}

// NewFramebuffer returns a blank 320×240 framebuffer.
func NewFramebuffer() *Framebuffer { return &Framebuffer{Pix: make([]byte, W*H*4)} }

func (f *Framebuffer) Size() (int16, int16) { return W, H }

func (f *Framebuffer) SetPixel(x, y int16, c color.RGBA) {
	if x < 0 || y < 0 || x >= W || y >= H {
		return
	}
	i := (int(y)*W + int(x)) * 4
	f.Pix[i], f.Pix[i+1], f.Pix[i+2], f.Pix[i+3] = c.R, c.G, c.B, 255
}

func (f *Framebuffer) Display() error { return nil }

func (f *Framebuffer) FillRectangle(x, y, w, h int16, c color.RGBA) error {
	for yy := y; yy < y+h; yy++ {
		for xx := x; xx < x+w; xx++ {
			f.SetPixel(xx, yy, c)
		}
	}
	return nil
}

// Image returns the framebuffer as an image (for PNG screenshots).
func (f *Framebuffer) Image() *image.RGBA {
	return &image.RGBA{Pix: f.Pix, Stride: W * 4, Rect: image.Rect(0, 0, W, H)}
}
