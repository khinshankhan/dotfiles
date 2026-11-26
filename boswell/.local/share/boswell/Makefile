# Set .SHELLFLAGS to use "bash strict mode". This will fail on any error, fail
# on an error in a pipeline, and fail on any undefined variable.
SHELL := bash
# Run the whole recipe in one shell session.
.ONESHELL:
.SHELLFLAGS := -eu -o pipefail -c
# Both of the above are GNU Make 3.82+. macOS ships 3.81 and ignores them,
# so a multi-command recipe there gets no strict mode and needs its own
# `set -e` to keep a failure from passing as success.
.DELETE_ON_ERROR:
MAKEFLAGS += --warn-undefined-variables
MAKEFLAGS += --no-builtin-rules

# boswell is cgo-free on every platform, enforced by exporting this to every
# recipe: an accidental cgo dependency fails the build instead of sneaking
# in.
export CGO_ENABLED := 0

# VARIABLES
GOSERVICES = $(sort $(notdir $(realpath $(dir $(wildcard ./cmd/*/main.go)))))
PREFIX ?= $(HOME)/.local

.PHONY: $(GOSERVICES)

.PHONY: build
build: $(GOSERVICES)

# creates a TARGET per binary. Build by package path, not file list -- Go
# only embeds VCS info for package builds.
$(GOSERVICES): % : ./cmd/%/main.go
	go build -o bin/$@ ./cmd/$@

# list available binaries
.PHONY: services
services:
	@echo $(GOSERVICES)

# build and launch the TUI. Pass arguments with ARGS, eg `make run ARGS="ls"`.
ARGS ?=
.PHONY: run
run: boswell
	./bin/boswell $(ARGS)

# copy the binaries into $(PREFIX)/bin
.PHONY: install
install: build
	mkdir -p $(PREFIX)/bin
	for s in $(GOSERVICES); do install -m 0755 bin/$$s $(PREFIX)/bin/$$s; done

.PHONY: test
test:
	go test ./...

.PHONY: vet
vet:
	go vet ./...

# list files gofmt would change, and fail if there are any
.PHONY: fmt-check
fmt-check:
	out="$$(gofmt -l .)"
	if [ -n "$$out" ]; then echo "$$out"; exit 1; fi

.PHONY: fmt
fmt:
	gofmt -w .

# fmt-check, vet and test: what CI should run
.PHONY: check
check: fmt-check vet test

.PHONY: clean
clean:
	rm -rf bin

# platforms `cross` proves the build on. Each is a target of its own too, so
# `make darwin/arm64` checks just that one.
GOCROSSPLATFORMS = linux/amd64 linux/arm64 darwin/arm64 darwin/amd64

# prove every binary builds cgo-free for every shipping platform.
.PHONY: cross $(GOCROSSPLATFORMS)
cross: $(GOCROSSPLATFORMS)

$(GOCROSSPLATFORMS):
	GOOS=$(@D) GOARCH=$(@F) go build -o /dev/null ./cmd/...
