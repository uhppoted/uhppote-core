//go:build integration

package uhppote

import (
	"errors"
	"fmt"
	"net"
	"net/netip"
	"testing"
	"time"

	"codeberg.org/uhppoted/uhppoted-core/types"
)

func TestMain(m *testing.M) {
	if c, err := udp_stub(); err != nil {
		fmt.Printf("... error creating stub UDP socket (%v)\n", err)
		return
	} else {
		m.Run()
		c.Close()
	}
}

func TestReuseAddr(t *testing.T) {
	bind := types.MustParseBindAddr("0.0.0.0:0")
	broadcast := types.MustParseBroadcastAddr("255.255.255.255:60005")
	listen := types.MustParseListenAddr("0.0.0.0:59999")
	timeout := 2500 * time.Millisecond
	controllers := []Device{}

	u := NewUHPPOTE(bind, broadcast, listen, timeout, controllers, true)

	if controller, err := u.GetDevice(405419896); err != nil {
		t.Errorf("error fetching controller (%v)", err)
	} else {
		t.Errorf("woot (%v)", controller)
	}
}

func udp_stub() (*net.UDPConn, error) {
	addr := netip.MustParseAddrPort("0.0.0.0:60005")
	bind := net.UDPAddrFromAddrPort(addr)

	if c, err := net.ListenUDP("udp4", bind); err != nil {
		return nil, err
	} else {
		go func() {
			buffer := make([]byte, 2048)
			for {
				println(" ... listening")

				N, remote, err := c.ReadFromUDPAddrPort(buffer)
				if err != nil && errors.Is(err, net.ErrClosed) {
					fmt.Printf("... closed\n")
					return
				}

				if err != nil {
					fmt.Printf("... error reading from UDP socket (%v)\n", err)
					continue
				}

				go func() {
					fmt.Printf("... received %v bytes from %v\n", N, remote)
					fmt.Printf("%v\n", buffer[0:N])

					reply := []byte{0x17, 0x94, 0x00, 0x00, 0x78, 0x37, 0x2a, 0x18, 0xc0, 0xa8, 0x01, 0x64, 0xff, 0xff, 0xff, 0x00, 0xc0,
						0xa8, 0x01, 0x01, 0x00, 0x12, 0x23, 0x34, 0x45, 0x56, 0x08, 0x92, 0x20, 0x18, 0x11, 0x05, 0x00, 0x00,
						0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
						0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
					}

					if N, err := c.WriteToUDPAddrPort(reply, remote); err != nil {
						fmt.Printf("... error writing to UDP socket (%v)\n", err)
					} else {
						fmt.Printf("... sent %v bytes to %v\n", N, remote)
					}
				}()
			}
		}()

		return c, nil
	}
}
