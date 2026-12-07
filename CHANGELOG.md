# CHANGELOG

## Unreleased

### Updated
1. Set SO_REUSEADDR only for non-ephemeral ports.


## [0.9.1](https://codeberg.org/uhppoted/uhppote-core/releases/tag/v0.9.1) - 2026-10-06

### Added
1. Added _set-first-card_ API function.
2. Added _first-card_ privileges to card APIs.

### Updated
1. Updated to Go version 1.27.
2. Updated _modern Go_ with `go fix`.
3. Migrated from _github.com/uhppoted/uhppote-core_ to _codeberg.org/uhppoted/uhppoted-core_.
4. Added retries on _send-to-self_ to UDP and TCP transports.


## [0.9.0](https://github.com/uhppoted/uhppote-core/releases/tag/v0.9.0) - 2026-01-27

### Updated
1. Updated to Go version 1.25.
2. Added deprecation notice to README and godoc.


## [0.8.11](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.11) - 2025-06-30

### Added
1. API function for `get/set-anti-passback`.

### Updated
1. Bumped Go version to 1.24.
2. Added check to prevent UDP bind address from using broadcast port.


## [0.8.10](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.10) - 2025-01-29

### Added
1. Added auto-send _interval_ parameter to _get-listener_ and _set-listener_ API functions.
2. Added `MustParseDateTime` and `ParseDateTime` utility functions.


## [0.8.9](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.9) - 2024-09-06

### Added
1. Implemented TCP/IP transport support.

### Updated
1. Reworked UT0311-L0x driver to use connected UDP sockets.
2. Renamed _master_ branch to _main_ branch.
3. Updated network stack to use modern Go IP constructs.
4. `put-card` fails with 'invalid card' for card numbers 0, 0xffffffff and 0x00ffffff (as per SDK).
5. Updated to Go 1.23.


## [0.8.8](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.8) - 2024-03-26

### Added
1. Implemented `restore-default-parameters` function.

### Updated
1. Bumped Go version to 1.22


## [0.8.7](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.7) - 2023-12-01

### Added
1. Implemented `set-super-passwords` function.

### Updated
1. Reworked `nil` event pointers as zero values.


## [0.8.6](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.6) - 2023-08-30

### Added
1. Implemented `activate-keypads` function.

### Updated
1. Reworked `put-card` implementation to allow for validation against multiple card formats.


## [0.8.5](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.5) - 2023-06-13

### Added
1. `set-interlock` extended function.

### Updated
1. Reworkd `get-card-xxx` to use zero valued dates rather than pointers.
2. Reworkd card `From` and `To` dates to not be pointers.
3. Added check for valid Wiegand-26 card number to `put-card`


## [0.8.4](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.4) - 2023-03-17

### Added
1. `doc.go` package overview documentation.
2. `SetPCControl` request and response (https://github.com/uhppoted/uhppote-core/issues/7)
3. Added PIN field to get-card, get-card-by-index and put-card messages and card record struct
   (cf. https://github.com/uhppoted/uhppote-core/issues/8)

### Updated
1. Fixed initial round of _staticcheck_ lint errors and permanently added _staticcheck_ to
   CI build.
2. Fixed `Status` formatting to accomodate events with indices greater than 100000.
3. Reworked `get-status` and events to handle controller with uninitialised system date/time.


## [0.8.3](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.3) - 2022-12-16

1. Maintenance release for version compatibility.


## [0.8.2](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.2) - 2022-10-14

### Changed
1. Updated go.mod to Go 1.19.


## [0.8.1](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.1) - 2022-08-01

1. Maintenance release to update dependencies.


## [0.8.0](https://github.com/uhppoted/uhppote-core/releases/tag/v0.8.0) - 2022-07-01

### Changed
1. Date.UnmarshalJSON: unmarshalled "" to zero value


## [0.7.3](https://github.com/uhppoted/uhppote-core/releases/tag/v0.7.3) - 2022-06-01

### Changed
1. Added -trimpath to build to anonymize local folders
2. Reworked types.Date to use zero value as invalid
3. Reworked types.DateTime to use zero value as invalid
4. Added ModeUnknown for door control state


## [0.7.2](https://github.com/uhppoted/uhppote-core/releases/tag/v0.7.2) - 2022-01-26

### Changed
1. Retyped UHPPOTE.BindAddress as types.BindAddr
2. Retyped UHPPOTE.BroadcastAddress as types.BroadcastAddr
3. Retyped UHPPOTE.ListenAddress as types.ListenAddr
4. Removed rollover (ref. https://github.com/uhppoted/uhppote-cli/issues/7)


## [0.7.1](https://github.com/uhppoted/uhppote-core/releases/tag/v0.7.1)

### Added
1. Implemented `clear-task-list`
2. Implemented `add-task`
3. Implemented `refresh-task-list`

### Changed
1. DateTime Stringer implementation reworked to not take pointer receiver
2. `encoding/conf` moved to `uhppoted-lib`


## [0.7.0](https://github.com/uhppoted/uhppote-core/releases/tag/v0.7.0)

### Added
2. Implemented `get-time-profile`
3. Implemented `set-time-profile`

### Changed
1. Rearchitected UHPPOTE implementation to use internal driver to send and receive UDP packets

## [0.6.12](https//github.com/uhppoted/uhppote-core/releases/tag/v0.6.12)

Improved handling of concurrent requests and invalid responses

## [0.6.10](https//github.com/uhppoted/uhppote-core/releases/tag/v0.6.10)

Bumped version to 0.6.10 for initial `uhppoted-app-wild-apricot` release

## [0.6.8](https//github.com/uhppoted/uhppote-core/releases/tag/v0.6.8)

Improved internal support for UHPPOTE v6.62 firmware

## [0.6.7](https//github.com/uhppoted/uhppote-core/releases/tag/v0.6.7)

Implements `record-special-events` for enabling and disabling door events

## [0.6.5](https//github.com/uhppoted/uhppote-core/releases/tag/v0.6.5)

Maintenance release for version compatibility with NodeRED module

## [0.6.4](https//github.com/uhppoted/uhppote-core/releases/tag/v0.6.4)

Added support for uhppoted-app-sheets

## [0.6.3](https//github.com/uhppoted/uhppote-core/releases/tag/v0.6.3)

Added support for MQTT ACL API

## [0.6.2](https//github.com/uhppoted/uhppote-core/releases/tag/v0.6.2)

Added support for REST ACL API

## [v0.6.1](https//github.com/uhppoted/uhppote-core/releases/tag/v0.6.1)

Added support for CLI ACL commands

## [v0.6.0](https//github.com/uhppoted/uhppote-core/releases/tag/v0.6.0)

Added `IDevice` interface to support `uhppoted-api` ACL functionality

## [0.5.1](https//github.com/uhppoted/uhppote-core/releases/tag/v0.5.1)

Initial release following restructuring into standalone Go *modules* and *git submodules*


