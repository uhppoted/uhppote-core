package uhppote

import (
	"syscall"
)

/*
 * Linux platform specific implementation to set SO_REUSEADDR, SO_REUSEPORT and TCP_QUICKACK.
 */
func setSocketOptions(fd uintptr, options ...SocketOption) error {
	for _, option := range options {
		switch option {
		case ReuseAddr:
			if err := syscall.SetsockoptInt(int(fd), syscall.SOL_SOCKET, syscall.SO_REUSEADDR, 1); err != nil {
				return err
			}

		case ReusePort:
		// NTS: seems SO_REUSEPORT not supported on linux
		// if err := syscall.SetsockoptInt(int(fd), syscall.SOL_SOCKET, syscall.SO_REUSEPORT, 1); err != nil {
		// 	return err
		// }

		case TcpQuickAck:
			if err := syscall.SetsockoptInt(int(fd), syscall.SOL_SOCKET, syscall.TCP_QUICKACK, 1); err != nil {
				return err
			}
		}
	}

	return nil
}
