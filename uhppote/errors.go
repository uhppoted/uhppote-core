package uhppote

import (
	"errors"
	"fmt"
)

var ErrInvalidListenerAddress = errors.New("invalid listener address")
var ErrIncorrectController = errors.New("response from incorrect controller")
var ErrInvalidCard = errors.New("invalid card")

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
