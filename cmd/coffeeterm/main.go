// Command coffeeterm is a terminal for a real coffee machine on a serial
// port. You type readable commands; it sends the machine's compact
// protocol and translates the replies and streamed events back.
//
//	coffeeterm -port /dev/ttyACM0
//
// The Arduino talks at 9600 baud. On Linux the port is configured with
// stty before opening; on macOS use the /dev/cu.usbmodem… device.
package main

import (
	"bufio"
	"flag"
	"fmt"
	"io"
	"os"
	"os/exec"
	"runtime"

	"github.com/lmis/coffee-machine/board/human"
)

func main() {
	port := flag.String("port", "/dev/ttyACM0", "serial device of the machine")
	raw := flag.Bool("raw", false, "also print the raw protocol")
	flag.Parse()

	flagName := "-F"
	if runtime.GOOS == "darwin" {
		flagName = "-f"
	}
	if err := exec.Command("stty", flagName, *port, "9600", "raw", "-echo").Run(); err != nil {
		fmt.Fprintln(os.Stderr, "warning: could not configure port with stty:", err)
	}
	dev, err := os.OpenFile(*port, os.O_RDWR, 0)
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	defer dev.Close()

	go func() {
		var text human.Stream
		buf := make([]byte, 256)
		for {
			n, err := dev.Read(buf)
			if n > 0 {
				if *raw {
					fmt.Print(string(buf[:n]))
				}
				fmt.Print(text.Feed(string(buf[:n])))
			}
			if err == io.EOF || err != nil && n == 0 {
				fmt.Fprintln(os.Stderr, "port closed:", err)
				os.Exit(1)
			}
		}
	}()

	fmt.Println("connected; type help")
	in := bufio.NewScanner(os.Stdin)
	for in.Scan() {
		wire, local, err := human.Encode(in.Text())
		switch {
		case err != nil:
			fmt.Println("error:", err)
		case wire == "":
			if local != "" {
				fmt.Println(local)
			}
		default:
			if _, err := io.WriteString(dev, wire+"\n"); err != nil {
				fmt.Fprintln(os.Stderr, err)
				os.Exit(1)
			}
		}
	}
}
