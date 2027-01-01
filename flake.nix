{
  description = "Autolith - a live, self-modifying Common Lisp agent";

  # Pin the tested nixpkgs and its Quicklisp package set for reproducible builds.
  # sbcl.version pins the runtime for packages, development shells and tests.
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

    # This rev must equal the defingerprinter rev in qlfile.lock. Evaluation
    # fails while they differ.
    defingerprinter = {
      url = "github:chakanysystems/defingerprinter/20ff2c26a89ce18fad0dc8bb4fdfd97f3d98327d";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-parts.follows = "flake-parts";
    };

    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
  };

  nixConfig = {
    extra-substituters = [
      "https://symbolics.cachix.org"
      "https://ci.chakany.systems/projects/autolith/nix-cache"
    ];
    extra-trusted-public-keys = [
      "symbolics.cachix.org-1:Wdgpxequ4fzP4FAckIf4MqMG9OpNxWz6CttNwiGf4AI="
      "ci.chakany.systems-1:ddcAi38+Jg66LGr9n74yz4Qb5iBTRdBxMWk6exKKJyc="
    ];
  };

  outputs = inputs:
    inputs.flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ];

      flake.auiTests.x86_64-linux.aui-tests = import ./nix/aui-tests.nix {
        pkgs = inputs.nixpkgs.legacyPackages.x86_64-linux;
        autolith = inputs.self.packages.x86_64-linux.autolith-headless;
        inherit (inputs.self.packages.x86_64-linux.autolith.aui) auiSource lightfastSource;
      };

      perSystem = { pkgs, ... }:
        let
          # Packaging and CI files do not reach the runtime. Excluding them
          # keeps their edits from changing the package identity, which would
          # make every user rebuild both images.
          source = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.difference ./. (pkgs.lib.fileset.unions [
              ./.github
              ./Formula
              (pkgs.lib.fileset.maybeMissing ./extras)
              ./flake.lock
              ./flake.nix
              ./justfile
              ./nix
              ./release/aui-commit
              ./release/lightfast-commit
            ]);
          };
          packageArguments = {
            inherit pkgs;
            inherit (inputs) defingerprinter;
            src = source;
            metadataSource = ./.;
          };
          basePackage = import ./nix/package.nix;
          autolith = pkgs.lib.makeOverridable basePackage packageArguments;
          # Apply overrides to the base before assembling the GUI package.
          bundle = pkgs.lib.makeOverridable (args: import ./nix/aui.nix {
            inherit (args) pkgs;
            autolith = basePackage args;
            directoryName = args.directoryName or null;
            productName = args.productName or null;
            commandName = args.commandName or null;
            siteConfigRoot = args.siteConfigRoot or null;
          }) packageArguments;
          cacheName = baseNameOf (toString autolith.autolithSystem);
        in
        {
          packages = {
            default = bundle;
            autolith = bundle;
            autolith-headless = autolith;
          };

          apps.default = {
            type = "app";
            program = "${autolith}/bin/autolith";
            meta.description = "Run Autolith";
          };

          # The shell loads Autolith from the checkout and every Lisp
          # dependency from the store, as qlfile.lock pins them through
          # nix/sources.nix. The native libraries also come from the store, so
          # the shell needs no Rust or C toolchain.
          devShells.default = pkgs.mkShell {
            packages = [ autolith.developmentRuntime pkgs.git pkgs.just ]
              ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [ pkgs.bubblewrap ];
            AUTOLITH_SBCL = "${autolith.developmentRuntime}/bin/sbcl";
            AUTOLITH_SBCL_SOURCE_ROOT = "${autolith.sbclSource}";
            AUTOLITH_DEPENDENCY_SOURCE = "asdf";
            AUTOLITH_FFF_LIBRARY =
              "${autolith.fffLibrary}/lib/libfff_c${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}";
            CL_EXEC_SANDBOX_PROCESS_GROUP_HELPER =
              "${autolith.sandboxHelper}/libexec/cl-exec-sandbox-process-group";
            shellHook = pkgs.lib.optionalString autolith.defingerprinterSupported ''
              export AUTOLITH_DEFINGERPRINTER_LIBRARY="${autolith.defingerprinterNative.lib}/lib/libdefingerprinter${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}"
            '' + pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isLinux ''
              export CL_EXEC_SANDBOX_BWRAP="''${CL_EXEC_SANDBOX_BWRAP:-${pkgs.bubblewrap}/bin/bwrap}"
              export CL_EXEC_SANDBOX_HELPER="${autolith.sandboxHelper}/libexec/cl-exec-sandbox-helper"
            '' + ''
              # The SBCL wrapper maps each store dependency to its own FASLs.
              # Everything else, the checkout included, compiles to a cache of
              # its own, because Nix and host SBCL can share a version but use
              # different collectors.
              export ASDF_OUTPUT_TRANSLATIONS="/:''${XDG_CACHE_HOME:-$HOME/.cache}/common-lisp/autolith-nix/${baseNameOf (toString autolith.sbcl)}/"
              printf '%s\n' \
                "Autolith: Lisp dependencies load from the Nix store, as qlfile.lock pins them." \
                "Autolith: Autolith itself loads from this checkout." >&2
            '';
          };

          checks = {
            aui = import ./nix/aui-check.nix { inherit pkgs autolith bundle; };
            startup = pkgs.runCommand "autolith-startup-check" {
              nativeBuildInputs = [
                autolith
                pkgs.coreutils
                pkgs.gnugrep
              ];
            } ''
              umask 022
              (
                first_run="$TMPDIR/first-run"
                export HOME="$first_run/home"
                export XDG_CONFIG_HOME="$first_run/config"
                export XDG_DATA_HOME="$first_run/data"
                export XDG_STATE_HOME="$first_run/state"
                export XDG_CACHE_HOME="$first_run/cache"
                mkdir -p "$XDG_STATE_HOME/autolith" "$XDG_CONFIG_HOME/autolith"
                printf '%s\n' preserved > "$XDG_STATE_HOME/autolith/private-state"
                cp -R ${./tests/fixtures/lode-basic} "$first_run/lode-basic"
                printf '(declare-lode :system "lode-basic" :source (list :file "%s/"))\n' \
                  "$first_run/lode-basic" > "$XDG_CONFIG_HOME/autolith/init.lisp"
                printf '%s\n' '(status)' > "$first_run/input"
                status=0
                "${bundle}/bin/autolith" < "$first_run/input" \
                  > "$first_run/stdout" 2> "$first_run/stderr" || status=$?
                cat "$first_run/stderr" >&2
                cat "$first_run/stdout"
                if [ "$status" -ne 0 ]; then
                  echo "Autolith first run exited with status $status" >&2
                  exit "$status"
                fi
                if [ -e "$XDG_DATA_HOME/autolith/nix" ]; then
                  echo "Autolith built a local Nix image on first run" >&2
                  exit 1
                fi
                if [ "$(cat "$XDG_STATE_HOME/autolith/private-state")" != preserved ]; then
                  echo "Autolith changed private state on first run" >&2
                  exit 1
                fi
                if ! grep -Fq 'conversation' "$first_run/stdout"; then
                  echo "Autolith first run omitted its status response" >&2
                  exit 1
                fi
                # ASDF must use the runtime cache rather than the home of the image builder.
                fasl=$(find "$XDG_CACHE_HOME" -type f -path '*/lode-basic/source.fasl' -print -quit)
                if [ ! -s "$fasl" ]; then
                  echo "Autolith did not compile the lode into the runtime cache" >&2
                  exit 1
                fi
              )

              export HOME="$TMPDIR/home"
              export XDG_CONFIG_HOME="$TMPDIR/config"
              export XDG_DATA_HOME="$TMPDIR/data"
              export XDG_CACHE_HOME="$TMPDIR/cache"
              export XDG_STATE_HOME="$TMPDIR/state"
              mkdir -p "$HOME" "$XDG_STATE_HOME/autolith"
              printf '%s\n' preserved > "$XDG_STATE_HOME/autolith/private-state"

              ${pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isLinux ''
                # Check the environment of a shell started by the packaged worker.
                check_library_path() {
                  env "$@" autolith --worker > "$TMPDIR/response" <<'EOF'
                (:request :id 1 :operation :eval :arguments (:forms ("(uiop:run-program (uiop:getenv \"CHECK_LIBRARY_PATH\"))")))
                EOF
                  grep -F ':STATUS :OK' "$TMPDIR/response"
                }
                export CHECK_LIBRARY_PATH='test "''${LD_LIBRARY_PATH-unset}" = "$expected"'
                check_library_path -u LD_LIBRARY_PATH expected=unset
                for path in "" "/host/lib with spaces::/host/lib:"; do
                  check_library_path LD_LIBRARY_PATH="$path" expected="$path"
                done
                unset CHECK_LIBRARY_PATH
              ''}
              runtime_root="$XDG_DATA_HOME/autolith/runtimes/${autolith.sbcl.version}"
              mkdir -p "$runtime_root/source"
              printf '%s\n' 'unmanaged source tree' > \
                "$runtime_root/source/generate-version.sh"
              chmod 000 "$runtime_root/source/generate-version.sh"

              chmod 750 "$XDG_DATA_HOME/autolith" "$XDG_STATE_HOME/autolith"
              first_output="$TMPDIR/first-output"
              concurrent_output="$TMPDIR/concurrent-output"
              second_output="$TMPDIR/second-output"
              autolith --version > "$first_output" 2>&1 &
              first_pid=$!
              autolith --version > "$concurrent_output" 2>&1 &
              concurrent_pid=$!
              wait "$first_pid"
              wait "$concurrent_pid"
              test "$(cat "$first_output")" = \
                "autolith version ${autolith.autolithSystem.version}"
              test "$(cat "$concurrent_output")" = \
                "autolith version ${autolith.autolithSystem.version}"

              # Trace the shared launcher to distinguish an active boot from a source load.
              active_core="${autolith.activeImage}/autolith-active.core"
              grep -Eq '^\(:SBCL-GENERATIONS-IMAGE-MANIFEST :VERSION 3([[:space:]]|$)' \
                "${autolith.activeImage}/manifest.sexp"
              cat > "$TMPDIR/trace-launcher" <<'SH'
              if [ "$0" = "${autolith.autolithSystem}/bin/autolith" ]; then
                set -x
              fi
              SH
              BASH_ENV="$TMPDIR/trace-launcher" autolith --version \
                > "$TMPDIR/active-output" 2> "$TMPDIR/active-trace"
              test "$(cat "$TMPDIR/active-output")" = \
                "autolith version ${autolith.autolithSystem.version}"
              grep -F -- "--core $active_core --end-runtime-options ${autolith.autolithSystem} --version" \
                "$TMPDIR/active-trace"

              test ! -e "$XDG_DATA_HOME/autolith/nix"
              test ! -e "$XDG_DATA_HOME/autolith/active"

              cache_directory="$XDG_CACHE_HOME/autolith/nix/asdf-cache/${cacheName}"
              test -d "$cache_directory"
              test "$(stat -c %a "$XDG_CACHE_HOME/autolith")" = 700
              chmod 750 "$XDG_CACHE_HOME/autolith"
              recovery_output="$TMPDIR/recovery-output"
              # The store has no revision history. Recovery therefore stops
              # after the recovery image has started.
              autolith --recovery --version > "$recovery_output" 2>&1 || true
              grep -Fxq 'RECOVERY IMAGE' "$recovery_output"
              if grep -F 'Pristine recovery image is missing or invalid' \
                   "$recovery_output"; then
                exit 1
              fi
              test "$(cat "$XDG_STATE_HOME/autolith/private-state")" = preserved
              test "$(stat -c %a "$XDG_DATA_HOME/autolith")" = 750
              test "$(stat -c %a "$XDG_STATE_HOME/autolith")" = 750
              test -d "$runtime_root/source"
              test ! -L "$runtime_root/source"
              test -e "$runtime_root/source/generate-version.sh"

              autolith --version > "$second_output"
              test "$(cat "$second_output")" = \
                "autolith version ${autolith.autolithSystem.version}"
              test "$(stat -c %a "$XDG_CACHE_HOME/autolith")" = 750

              HOME="$TMPDIR/unset-cache-home" env -u XDG_CACHE_HOME \
                autolith --version > "$TMPDIR/unset-cache-output"
              test -d "$TMPDIR/unset-cache-home/.cache/autolith/nix/asdf-cache/${cacheName}"
              test "$(stat -c %a "$TMPDIR/unset-cache-home/.cache/autolith")" = 700

              # Relative XDG bases are invalid and must use the HOME fallback.
              fallback_output="$TMPDIR/fallback-output"
              XDG_DATA_HOME=relative/data XDG_STATE_HOME=relative/state \
                XDG_CACHE_HOME=relative/cache autolith --version > "$fallback_output"
              test "$(tail -n 1 "$fallback_output")" = \
                "autolith version ${autolith.autolithSystem.version}"
              test ! -e "$TMPDIR/relative/data/autolith"
              test "$(stat -c %a "$HOME/.local/share/autolith")" = 700
              test -d "$HOME/.cache/autolith/nix/asdf-cache/${cacheName}"
              test "$(stat -c %a "$HOME/.cache/autolith")" = 700
              test ! -e "$TMPDIR/relative/cache/autolith/nix"

              export COLORLISP_NATIVE_LIBRARY="${autolith.colorlispNativeLibrary}/lib/libcolorlisp-tree-sitter${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}"
              "${autolith.runtime}/bin/sbcl" \
                --noinform \
                --no-sysinit \
                --no-userinit \
                --non-interactive \
                --load "${autolith.runtime.asdfFasl}/asdf.${autolith.runtime.faslExt}" \
                --eval '(asdf:load-system :colorlisp)' \
                --eval '(unless (find :number (colorlisp:highlight-spans "fn main() { 42 }" :language :rust) :key (function colorlisp:span-category)) (error "Packaged ColorLisp failed to classify a Rust number."))'
              touch "$out"
            '';

            acp-startup = pkgs.runCommand "autolith-acp-startup-check" {} ''
              export HOME="$TMPDIR/home"
              export XDG_CONFIG_HOME="$TMPDIR/config"
              export XDG_DATA_HOME="$TMPDIR/data"
              export XDG_STATE_HOME="$TMPDIR/state"
              export XDG_CACHE_HOME="$TMPDIR/cache"
              mkdir -p "$HOME"
              "${autolith.testRuntime}/bin/sbcl" \
                --noinform --no-sysinit --no-userinit --non-interactive \
                --load "${autolith.testRuntime.asdfFasl}/asdf.${autolith.testRuntime.faslExt}" \
                --eval "(asdf:initialize-output-translations '(:output-translations (\"${autolith.autolithSystem}/src/\" t) (\"${autolith.autolithSystem}/\" \"$TMPDIR/fasls/\") :inherit-configuration))" \
                --eval '(asdf:load-system :autolith/test-fixtures)' \
                --eval '(let ((result (autolith::acp-launcher-tests/initialize-with-caller-environment "${autolith}/bin/autolith"))) (assert (equal "autolith" (agentcomms:json-get (agentcomms:json-get result "agentInfo") "name"))) (assert (agentcomms:acp-capability-enabled-p (agentcomms:json-get result "agentCapabilities") "loadSession")))'
              touch "$out"
            '';
          } // pkgs.lib.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
            release-archive = import ./nix/darwin-release.nix {
              inherit pkgs bundle;
              source = ./.;
            };
          };
        };
    };
}
