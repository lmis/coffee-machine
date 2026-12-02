package spec

import (
	"fmt"
	"reflect"
	"testing"
	"time"
)

// The factory menu: six slots, one per hard button and touchscreen tile.
func TestFactoryMenu(t *testing.T) {
	r := NewRig(t)
	r.Run(time.Second)
	want := [6]Recipe{
		{1, 300, 0, 0, 0, "Espresso"},
		{2, 300, 0, 0, 0, "Doppio"},
		{1, 180, 0, 0, 0, "Ristretto"},
		{1, 800, 0, 0, 0, "Lungo"},
		{2, 300, 1200, 0, 0, "Americano"},
		{0, 0, 2000, 0, 0, "Hot water"},
	}
	if got := r.Recipes(); got != want {
		t.Errorf("factory menu\n got %+v\nwant %+v", got, want)
	}
}

// What each factory drink puts in the cup, from a cold start, and the
// exact sequence of steps it takes.
func TestEveryFactoryDrink(t *testing.T) {
	heat, grind, tamp, eject := [2]int{OpHeat, 920}, [2]int{OpGrind, 90}, [2]int{OpTamp, 0}, [2]int{OpEject, 0}
	extract := func(ml int) [2]int { return [2]int{OpExtract, ml * 10} }
	cases := []struct {
		slot       int
		ml, coffee float64
		pucks      int
		minT       float64
		steps      [][2]int
	}{
		{1, 30, 9, 1, 90, [][2]int{heat, grind, tamp, extract(30), eject}},
		{2, 60, 18, 2, 90, [][2]int{heat, grind, tamp, extract(30), eject, heat, grind, tamp, extract(30), eject}},
		{3, 18, 9, 1, 90, [][2]int{heat, grind, tamp, extract(18), eject}},
		{4, 80, 9, 1, 90, [][2]int{heat, grind, tamp, extract(80), eject}},
		{5, 180, 18, 2, 85, [][2]int{heat, grind, tamp, extract(30), eject, heat, grind, tamp, extract(30), eject, heat, {OpHotWater, 1200}}},
		{6, 200, 0, 0, 85, [][2]int{heat, {OpHotWater, 2000}}},
	}
	for _, c := range cases {
		t.Run(fmt.Sprintf("slot%d", c.slot), func(t *testing.T) {
			r := NewRig(t)
			evs := r.Brew(c.slot)
			cup := r.Cup()
			within(t, "volume ml", cup.ML, c.ml, 1.5)
			within(t, "coffee g", cup.Coffee, c.coffee, 0.5)
			if cup.Pucks != c.pucks || r.BinPucks() != c.pucks {
				t.Errorf("pucks in cup %d, in bin %d; want %d", cup.Pucks, r.BinPucks(), c.pucks)
			}
			if cup.MinTemp < c.minT || cup.MaxTemp > 94 {
				t.Errorf("water went in at %.1f..%.1f °C", cup.MinTemp, cup.MaxTemp)
			}
			if got := steps(evs); !reflect.DeepEqual(got, c.steps) {
				t.Errorf("steps\n got %v\nwant %v", got, c.steps)
			}
			order, done, shots := find(evs, EvOrder), find(evs, EvDone), find(evs, EvShot)
			if len(order) != 1 || order[0].A != c.slot-1 || len(done) != 1 || done[0].A != c.slot-1 {
				t.Errorf("order/done events %v %v", order, done)
			}
			within(t, "done event ml", float64(done[0].B)/10, c.ml, 1.5)
			if len(shots) != c.pucks {
				t.Errorf("%d shot events for %d pucks", len(shots), c.pucks)
			}
			noSpill(t, r)
			if l := r.Lights(); l.Busy || l.Error {
				t.Errorf("lights after the drink %+v", l)
			}
			// Drinks with a lot of water cool the boiler; it is ready again
			// within a minute.
			r.MustRunUntil(time.Minute, "the ready light", func() bool { return r.Lights().Ready })
			if s := r.Status(); s.Mode != ModeIdle || s.Fault != FaultNone || s.BrewerPos < 79 || s.BrewerPos > 81 {
				t.Errorf("status after the drink %+v", s)
			}
		})
	}
}

// A doppio from a cold machine: heating dominates; shots take 25 s.
func TestDoppioTiming(t *testing.T) {
	r := NewRig(t)
	evs := r.Brew(2)
	done := find(evs, EvDone)[0].T
	within(t, "cold doppio seconds", done.Seconds(), 173, 8)
	for _, s := range find(evs, EvShot) {
		within(t, "shot deci-seconds", float64(s.B), 250, 20)
	}
	// Once hot, the next one skips most of the heating.
	r.FreshCup()
	start := r.Elapsed()
	r.Brew(2)
	within(t, "hot doppio seconds", (r.Elapsed() - start).Seconds(), 80, 10)
}

// Orders while busy are ignored; the drink in progress is unchanged.
func TestSecondOrderIgnoredWhileBrewing(t *testing.T) {
	r := NewRig(t)
	mark := r.Mark()
	r.Press(2)
	r.Run(2 * time.Second)
	r.Press(1)
	r.Press(6)
	r.MustRunUntil(10*time.Minute, "done", func() bool { return len(find(r.EventsSince(mark), EvDone)) > 0 })
	if o := find(r.EventsSince(mark), EvOrder); len(o) != 1 || o[0].A != 1 {
		t.Errorf("orders %v", o)
	}
	within(t, "volume", r.Cup().ML, 60, 1.5)
}

// The machine keeps making drinks; the bin fills by one puck per puck.
func TestDrinksBackToBack(t *testing.T) {
	r := NewRig(t)
	for i := 1; i <= 4; i++ {
		r.FreshCup()
		r.Brew(2)
		within(t, "volume", r.Cup().ML, 60, 1.5)
		if r.BinPucks() != 2*i {
			t.Fatalf("bin %d after %d doppios", r.BinPucks(), i)
		}
	}
	if s := r.Stats(); s.Drinks != [6]int{0, 4, 0, 0, 0, 0} || s.Shots != 8 {
		t.Errorf("stats %+v", s)
	}
	noSpill(t, r)
}

// Hot water needs neither beans nor room in the bin.
func TestHotWaterNeedsNoBeansOrBin(t *testing.T) {
	r := NewRig(t)
	r.SetBeans(0)
	r.SetBin(BinCapacity)
	r.Brew(6)
	within(t, "hot water", r.Cup().ML, 200, 2)
}

// Brew water stays within 2 °C of the setpoint while pumping.
func TestBrewTemperatureStable(t *testing.T) {
	r := NewRig(t)
	r.WarmUp()
	r.Brew(4) // the longest shot
	c := r.Cup()
	if c.MinTemp < 90 || c.MaxTemp > 94 {
		t.Errorf("lungo water %.1f..%.1f °C", c.MinTemp, c.MaxTemp)
	}
}
