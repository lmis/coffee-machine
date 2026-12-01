package controller

// EventCode says what happened. Events are tiny binary records so that
// logging costs no strings, no formatting and no allocation on the
// microcontroller; they are turned into text only when printed.
type EventCode uint8

const (
	EvBoot    EventCode = iota + 1 // A = BootReason
	EvOrder                        // A = RecipeID
	EvRefused                      // A = Fault
	EvStep                         // A = Op, B = argument
	EvShot                         // A = RecipeID, B = extraction time in deci-seconds
	EvDone                         // A = RecipeID, B = deci-ml poured
	EvAbort                        // A = Fault
	EvHalt                         // A = Fault
	EvCleaned                      // brewer emptied and parked after an abort
	EvStandby                      // A = Reason
	EvWake                         // A = Reason
	EvPrefs                        // preferences changed
	EvRecipe                       // A = recipe slot edited or renamed
)

// BootReason is why the microcontroller (re)started.
type BootReason uint8

const (
	BootPowerOn BootReason = iota
	BootWatchdog
	BootBrownOut
	BootReset // reset button or programmer
)

func (b BootReason) String() string {
	switch b {
	case BootPowerOn:
		return "power on"
	case BootWatchdog:
		return "watchdog"
	case BootBrownOut:
		return "brown-out"
	case BootReset:
		return "reset"
	}
	return "?"
}

// Reason says why the machine went to or left standby.
type Reason uint8

const (
	ReasonButton Reason = iota
	ReasonIdle
	ReasonSchedule
	ReasonConsole
)

func (r Reason) String() string {
	switch r {
	case ReasonButton:
		return "button"
	case ReasonIdle:
		return "idle timeout"
	case ReasonSchedule:
		return "schedule"
	case ReasonConsole:
		return "console"
	}
	return "?"
}

// Event is one log record. 8 bytes.
type Event struct {
	T    uint32 // ms since boot
	Code EventCode
	A    uint8
	B    int16
}

// LogSize is the number of events kept in RAM.
const LogSize = 16

// Log is a ring buffer of the most recent events. Every event gets a
// sequence number; readers keep the last number they saw and ask for
// newer ones, so nothing is missed as long as they read at least every
// LogSize events.
type Log struct {
	buf [LogSize]Event
	n   uint32
}

// Add records an event.
func (l *Log) Add(e Event) {
	l.buf[l.n%LogSize] = e
	l.n++
}

// Next is the sequence number the next event will get.
func (l *Log) Next() uint32 { return l.n }

// At returns event number seq if it is still in the buffer.
func (l *Log) At(seq uint32) (Event, bool) {
	if seq >= l.n || l.n-seq > LogSize {
		return Event{}, false
	}
	return l.buf[seq%LogSize], true
}

// Oldest is the sequence number of the oldest event still held.
func (l *Log) Oldest() uint32 {
	if l.n < LogSize {
		return 0
	}
	return l.n - LogSize
}
