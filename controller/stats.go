package controller

// Stats are lifetime counters. The board saves them to EEPROM so they
// survive power cuts. All arithmetic saturates rather than wraps.
type Stats struct {
	Boots          uint16
	WatchdogResets uint16
	Drinks         [NumRecipes]uint16
	Shots          uint32 // pucks brewed
	Pucks          uint32 // pucks ejected into the bin
	WaterDeciMl    uint32 // all water pumped
	GroundDeciG    uint32 // all coffee ground
	HeaterSec      uint32 // heater on-time
	PumpSec        uint32 // pump on-time
	ShotTimeMin    uint16 // deci-seconds of pumping per shot
	ShotTimeMax    uint16
	ShotTimeSum    uint32
	ShotTempSum    uint32 // sum over shots of each shot's average brew temperature, deci-°C
	Faults         [NumFaults]uint16
}

func inc16(p *uint16) {
	if *p < 0xffff {
		*p++
	}
}

func add32(p *uint32, v uint32) {
	if *p+v < *p {
		*p = 0xffffffff
	} else {
		*p += v
	}
}

// ShotTimeAvg is the mean extraction time in deci-seconds.
func (s *Stats) ShotTimeAvg() uint32 {
	if s.Shots == 0 {
		return 0
	}
	return s.ShotTimeSum / s.Shots
}

// ShotTempAvg is the mean brew temperature in deci-°C.
func (s *Stats) ShotTempAvg() uint32 {
	if s.Shots == 0 {
		return 0
	}
	return s.ShotTempSum / s.Shots
}

// TotalDrinks sums drinks of all kinds.
func (s *Stats) TotalDrinks() uint32 {
	var t uint32
	for _, d := range s.Drinks {
		t += uint32(d)
	}
	return t
}

func (s *Stats) addShot(deciSec uint16, avgTemp int32) {
	add32(&s.Shots, 1)
	if s.Shots == 1 || deciSec < s.ShotTimeMin {
		s.ShotTimeMin = deciSec
	}
	if deciSec > s.ShotTimeMax {
		s.ShotTimeMax = deciSec
	}
	add32(&s.ShotTimeSum, uint32(deciSec))
	if avgTemp > 0 {
		add32(&s.ShotTempSum, uint32(avgTemp))
	}
}
