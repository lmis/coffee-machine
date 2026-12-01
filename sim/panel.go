package sim

import (
	"github.com/lmis/coffee-machine/ui"
	"github.com/lmis/coffee-machine/ui/gfx"
)

// Panel is the touchscreen board (ui.UI on a Raspberry Pi Pico) wired to
// the bench's serial port, as on the real machine: it reads everything the
// firmware prints and writes protocol commands back.
type Panel struct {
	B      *Bench
	U      *ui.UI
	FB     *gfx.Frame
	cursor int

	// Replies lists the byte ranges of Bench.Serial that answer the
	// panel's own commands, so another observer of the serial line (the web
	// console) can leave out the panel's polling.
	Replies [][2]int
}

// NewPanel attaches a touchscreen to a bench.
func NewPanel(b *Bench) *Panel {
	return &Panel{B: b, U: ui.New(), FB: &gfx.Frame{}}
}

// Sync exchanges serial traffic and redraws if needed. Call it every few
// milliseconds of bench time.
func (p *Panel) Sync() {
	for _, cmd := range p.U.Tick(p.B.Now) {
		start := p.B.Serial.Len()
		p.B.Raw(cmd)
		p.Replies = append(p.Replies, [2]int{start, p.B.Serial.Len()})
	}
	all := p.B.Serial.Bytes()
	if p.cursor > len(all) {
		p.cursor = 0
	}
	p.U.Feed(all[p.cursor:])
	p.cursor = len(all)
	p.U.Draw(p.FB)
}

// Run advances the bench, syncing the panel every 10 ms.
func (p *Panel) Run(ms uint32) {
	for end := p.B.Now + ms; p.B.Now < end; {
		p.B.Run(10)
		p.Sync()
	}
}

// RunUntil runs until cond holds or maxMs passes.
func (p *Panel) RunUntil(maxMs uint32, cond func(p *Panel) bool) bool {
	for end := p.B.Now + maxMs; p.B.Now < end; {
		p.B.Run(10)
		p.Sync()
		if cond(p) {
			return true
		}
	}
	return false
}

// Tap touches the screen and lets the machine react.
func (p *Panel) Tap(x, y int) {
	p.U.Touch(x, y)
	p.Sync()
}
