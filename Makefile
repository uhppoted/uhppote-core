DIST     ?= development
DEBUG    ?= --debug

.DEFAULT_GOAL := test
.PHONY: bump
.PHONY: update
.PHONY: update-release
.PHONY: vet
.PHONY: lint

all: test      \
	 benchmark \
     coverage

clean:
	go clean
	rm -rf bin
	rm -rf dist

format: 
	go fmt ./...

update:
	go mod tidy
	go fix ./...

update-release:
	go mod tidy
	go fix ./...

build: format
	go build -trimpath ./...

test: build
	go test ./...

integration-tests: build
	go test -count=1 -tags=integration ./...

integration-tests-docker: build
	docker run --rm --sysctl net.ipv4.ip_local_port_range="40000 40500" -v $(CURDIR):/app -w /app golang:1.27 go test -count=1 -v -tags=integration  -run 'TestSO_REUSEADDR' ./...

benchmark: build
	go test -bench=.  ./... 

coverage: build
	go test -cover ./...

vet:
	go vet ./...

lint:
	env GOOS=darwin  GOARCH=amd64 staticcheck ./...
	env GOOS=linux   GOARCH=amd64 staticcheck ./...
	env GOOS=windows GOARCH=amd64 staticcheck ./...

vuln:
	govulncheck ./...

build-all: test vet lint
	env GOOS=linux   GOARCH=amd64       GOWORK=off go build -trimpath ./...
	env GOOS=linux   GOARCH=arm GOARM=7 GOWORK=off go build -trimpath ./...
	env GOOS=darwin  GOARCH=amd64       GOWORK=off go build -trimpath ./...
	env GOOS=windows GOARCH=amd64       GOWORK=off go build -trimpath ./...

release: clean build-all

publish: release
	echo "Releasing version $(VERSION)"
	gh release create "$(VERSION)" --draft --prerelease --title "$(VERSION)-beta" --notes-file release-notes.md

debug: build
	cd ../uhppoted-cli && make debug

godoc:
	godoc -http=:80	-index_interval=60s

