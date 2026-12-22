package uhppote

import (
	"errors"
	"fmt"
	"net/netip"
)

var ErrInvalidListenerAddress = errors.New("invalid listener address")
var ErrIncorrectController = errors.New("response from incorrect controller")
var ErrInvalidCard = errors.New("invalid card")
var ErrAddressInUse = errors.New("address in use")

type IncorrectControllerError struct {
	Expected uint32
	Got      uint32
}

func (e *IncorrectControllerError) Error() string {
	return fmt.Sprintf("%v - expected:%v, got:%v", ErrIncorrectController, e.Expected, e.Got)
}

func (e *IncorrectControllerError) Unwrap() error {
	return ErrIncorrectController
}

type AddressInUseError struct {
	Address netip.AddrPort
}

func (e *AddressInUseError) Error() string {
	return fmt.Sprintf("%v (%v)", ErrAddressInUse, e.Address)
}

func (e *AddressInUseError) Unwrap() error {
	return ErrAddressInUse
}
