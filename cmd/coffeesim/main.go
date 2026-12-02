// Command coffeesim runs the real controller against the simulated
// machine and prints what happens.
//
//	go run ./cmd/coffeesim                 # cold start, one doppio
//	go run ./cmd/coffeesim -drink espresso
//	go run ./cmd/coffeesim -warm -v
package main

import (
	"flag"
	"fmt"
	"os"

	"github.com/lmis/coffee-machine/controller"
	"github.com/lmis/coffee-machine/sim"
)

func main() {
	drink := flag.String("drink", "doppio", "espresso, doppio, ristretto, lungo, americano or hotwater")
	warm := flag.Bool("warm", false, "let the machine heat up before ordering")
	verbose := flag.Bool("v", false, "print a status line every 5 s")
	flag.Parse()

	name := *drink
	if name == "hotwater" || name == "water" {
		name = "hot water"
	}
	id, ok := controller.LookupRecipe(name)
	if !ok {
		fmt.Fprintf(os.Stderr, "unknown drink %q; try espresso, doppio, ristretto, lungo, americano, hotwater\n", *drink)
		os.Exit(2)
	}
	button := controller.RecipeButton(id)

	h := sim.NewBench()
	if *warm {
		h.RunUntil(10*60*1000, func(h *sim.Bench) bool { return h.FW.Out.LedReady })
		fmt.Printf("%6.1fs  ready, boiler %.1f °C\n", h.M.Time, h.M.BoilerTemp)
	}

	var last string
	h.Observer = func(h *sim.Bench) {
		s := describe(h)
		if s != last {
			fmt.Printf("%6.1fs  %-34s boiler %5.1f °C  brewer %3.0f%%  cup %5.1f ml\n",
				h.M.Time, s, h.M.BoilerTemp, h.M.BrewerPos, h.M.Cup.Volume)
			last = s
		} else if *verbose && h.Now%5000 == 0 {
			fmt.Printf("%6.1fs  %-34s boiler %5.1f °C  brewer %3.0f%%  cup %5.1f ml\n",
				h.M.Time, "...", h.M.BoilerTemp, h.M.BrewerPos, h.M.Cup.Volume)
		}
	}

	fmt.Printf("%6.1fs  press %s\n", h.M.Time, *drink)
	h.M.Press(button)
	h.RunUntil(1000, sim.Busy)
	if !h.RunUntil(15*60*1000, sim.Idle) {
		fmt.Println("timed out")
		os.Exit(1)
	}

	c := h.M.Cup
	fmt.Println()
	fmt.Printf("Result:   %s\n", outcome(h))
	fmt.Printf("Cup:      %.1f ml from %.1f g coffee (%d pucks)\n", c.Volume, c.Coffee, c.Pucks)
	fmt.Printf("Water:    %.1f–%.1f °C, avg %.1f °C\n", c.MinTemp, c.MaxTemp, c.AvgTemp())
	fmt.Printf("Spilled:  %.1f ml water, %.1f g grounds\n", h.M.SpilledWater, h.M.SpilledGrounds)
	fmt.Printf("Bin:      %d pucks\n", h.M.BinPucks)
	if h.FW.Ctrl.Fault() != controller.FaultNone {
		os.Exit(1)
	}
}

func describe(h *sim.Bench) string {
	switch h.FW.Ctrl.Mode() {
	case controller.ModeBrewing:
		st := h.FW.Ctrl.CurrentStep()
		s := fmt.Sprintf("%s: %s", h.FW.Ctrl.Recipe().Name(), st.Op)
		switch st.Op {
		case controller.OpHeat:
			s += fmt.Sprintf(" to %.1f °C", float64(st.Arg)/10)
		case controller.OpGrind:
			s += fmt.Sprintf(" %.1f g", float64(st.Arg)/10)
		case controller.OpExtract, controller.OpHotWater:
			s += fmt.Sprintf(" %.0f ml", float64(st.Arg)/10)
		}
		if h.FW.Out.LedNeedCup {
			s += " (need cup)"
		}
		return s
	case controller.ModeCleanup:
		return "cleanup after " + h.FW.Ctrl.Fault().String()
	case controller.ModeHalted:
		return "HALTED: " + h.FW.Ctrl.Fault().String()
	}
	return "idle"
}

func outcome(h *sim.Bench) string {
	if f := h.FW.Ctrl.Fault(); f != controller.FaultNone {
		return "FAILED (" + f.String() + ")"
	}
	return "enjoy your coffee ☕"
}
