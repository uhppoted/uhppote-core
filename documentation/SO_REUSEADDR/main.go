//go:build ignore

// Quick and dirty script to test UDP client ports with SO_REUSEDADDR.
//
// Ref. https://codeberg.org/uhppoted/uhppoted-core/issues/1)
//
//	go run main.go              # with SO_REUSEADDR
//	go run main.go -reuse=false # without
//
// Notes:
// 1. Does not manifest on MacOS - Linux only.

package main

import (
	"context"
	"flag"
	"fmt"
	"net"
	"os"
	"syscall"
)

func main() {
	n := flag.Int("n", 12500, "number of sockets to hold open")
	reuse := flag.Bool("reuse", true, "set SO_REUSEADDR before bind")
	flag.Parse()

	var lc net.ListenConfig
	if *reuse {
		lc.Control = func(_, _ string, c syscall.RawConn) error {
			var serr error
			if err := c.Control(func(fd uintptr) {
				serr = syscall.SetsockoptInt(int(fd), syscall.SOL_SOCKET, syscall.SO_REUSEADDR, 1)
			}); err != nil {
				return err
			}
			return serr
		}
	}

	var conns []net.PacketConn

	defer func() {
		for _, c := range conns {
			c.Close()
		}
	}()

	seen := map[string]bool{}
	dups := 0
	for i := 0; i < *n; i++ {
		c, err := lc.ListenPacket(context.Background(), "udp4", "127.0.0.1:0")
		if err != nil {
			fmt.Fprintf(os.Stderr, "socket %d: %v\n", i, err)
			break
		}
	
		conns = append(conns, c)
		addr := c.LocalAddr().String()
		if seen[addr] {
			dups++
		}
	
		seen[addr] = true
	}

	fmt.Printf("reuse=%t sockets=%d duplicates=%d\n", *reuse, len(conns), dups)
}
