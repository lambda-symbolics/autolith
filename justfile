set shell := ["bash", "-euo", "pipefail", "-c"]
set positional-arguments := true

toolchain := `if command -v nix >/dev/null 2>&1; then printf '%s' 'nix develop --no-update-lock-file --command'; fi`

default:
    @just --list

alias setup := build

# Build the source checkout with its locked dependencies.
build:
    @{{ toolchain }} ./script/bootstrap

run *args:
    @{{ toolchain }} ./bin/autolith "$@"

check *args:
    @{{ toolchain }} ./script/check "$@"

test name:
    @{{ toolchain }} ./script/check --test "$1" --jobs 1

lint:
    @{{ toolchain }} ./script/check --source

fix:
    @{{ toolchain }} ./script/check --fix

recovery:
    @{{ toolchain }} ./script/build-recovery
