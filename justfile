set shell := ["bash", "-euo", "pipefail", "-c"]

default:
    @just --list

setup choice='':
    #!/usr/bin/env bash
    set -euo pipefail
    marker=.autolith-toolchain
    choice="{{choice}}"

    case $choice in
      nix|system) ;;
      ask) choice= ;;
      "") [[ -f $marker ]] && choice=$(<"$marker") ;;
      *)
        echo "Unknown choice '$choice'; use nix, system, or ask." >&2
        exit 1
        ;;
    esac

    if [[ $choice != nix && $choice != system ]]; then
      if command -v nix >/dev/null 2>&1; then
        if [[ -t 0 ]]; then
          read -r -p "Nix is available. Build and run through the flake instead? [Y/n] " reply
          case ${reply:-y} in
            [nN]*) choice=system ;;
            *)     choice=nix ;;
          esac
        else
          choice=nix
        fi
      else
        choice=system
      fi
    fi

    if [[ $choice == nix ]]; then
      command -v nix >/dev/null 2>&1 || {
        echo "Nix is not installed. Run 'just setup system' to use a system package manager." >&2
        exit 1
      }
      printf '%s\n' "$choice" > "$marker"
      echo "Saved choice: nix. 'just build' and 'just run' use the flake."
      exit 0
    fi

    printf '%s\n' "$choice" > "$marker"
    echo "Saved choice: system."
    if command -v brew >/dev/null 2>&1; then
      brew install sbcl cmake pkgconf openssl@3 rust
    elif command -v malt >/dev/null 2>&1; then
      malt install sbcl cmake pkgconf openssl@3 rust
    elif command -v apt >/dev/null 2>&1; then
      sudo apt install sbcl cmake pkg-config libssl-dev bubblewrap rustc cargo
    elif command -v pacman >/dev/null 2>&1; then
      sudo pacman -S sbcl cmake pkgconf openssl bubblewrap rust
    else
      echo "Install SBCL >= $(cat sbcl-minimum.version), cmake, pkgconf, OpenSSL and Rust first, or run 'just setup nix'." >&2
      exit 1
    fi
    if [[ ! -f $HOME/quicklisp/setup.lisp ]]; then
      curl --create-dirs -o "$HOME/quicklisp/quicklisp.lisp" https://beta.quicklisp.org/quicklisp.lisp
      sbcl --script script/ensure-quicklisp.lisp "$HOME/quicklisp/quicklisp.lisp"
    fi

build:
    @if [[ -f .autolith-toolchain && $(<.autolith-toolchain) == nix ]]; then nix build .; else ./script/bootstrap; fi

run *args:
    @if [[ -f .autolith-toolchain && $(<.autolith-toolchain) == nix ]]; then nix run . -- {{args}}; else ./bin/autolith {{args}}; fi

check *args:
    ./script/check {{args}}

test name:
    ./script/check --test {{name}} --jobs 1

lint:
    ./script/check --source

fix:
    ./script/check --fix

recovery:
    ./script/build-recovery
