{
  description = "Autolith - a live, self-modifying Common Lisp agent";

  # Pin the tested nixpkgs and its Quicklisp package set for reproducible builds.
  # sbcl.version names the bundled release; sbcl-minimum.version sets the
  # independent minimum accepted from nixpkgs or the host.
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/d482ef84049d9b7276b83a06e4e4d76983830097";
    crane.url = "github:ipetkov/crane";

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
              ./flake.lock
              ./flake.nix
              ./justfile
              ./nix
            ]);
          };
          autolith = import ./nix/package.nix {
            inherit pkgs;
            inherit (inputs) crane;
            src = source;
          };
          upgradeSource = pkgs.runCommand "autolith-upgrade-regression-source" {} ''
            cp -R ${source}/. "$out"
            chmod -R u+w "$out"
            printf '%s\n' ';; Nix package upgrade regression source.' >> \
              "$out/src/core/package.lisp"
          '';
          upgradeAutolith = import ./nix/package.nix {
            inherit pkgs;
            inherit (inputs) crane;
            src = upgradeSource;
          };
          cacheName = builtins.baseNameOf (toString autolith.autolithSystem);
          upgradeCacheName =
            builtins.baseNameOf (toString upgradeAutolith.autolithSystem);
        in
        {
          packages = {
            default = autolith;
            autolith = autolith;
          };

          apps.default = {
            type = "app";
            program = "${autolith}/bin/autolith";
            meta.description = "Run Autolith";
          };

          devShells.default = pkgs.mkShell {
            inputsFrom = [ autolith.autolithSystem autolith.fffLibrary ];
            packages = [ autolith.sbcl pkgs.just ]
              ++ pkgs.lib.optionals pkgs.stdenv.isLinux [ pkgs.bubblewrap ];
            buildInputs = [ pkgs.openssl ];
            shellHook = pkgs.lib.optionalString pkgs.stdenv.isLinux ''
              export CL_EXEC_SANDBOX_BWRAP="''${CL_EXEC_SANDBOX_BWRAP:-${pkgs.bubblewrap}/bin/bwrap}"
            '';
            AUTOLITH_SBCL = "${autolith.sbcl}/bin/sbcl";
            AUTOLITH_SBCL_SOURCE_ROOT = "${autolith.sbclSource}";
            # Nix and host SBCL can share a version but use different collectors.
            ASDF_OUTPUT_TRANSLATIONS = ''
              (:output-translations
                (t (:user-cache "autolith-nix" "${builtins.baseNameOf (toString autolith.sbcl)}"))
                :ignore-inherited-configuration)
            '';
          };

          checks = {
            startup = pkgs.runCommand "autolith-startup-check" {
              nativeBuildInputs = [
                autolith
                upgradeAutolith
                pkgs.coreutils
                pkgs.gitMinimal
                pkgs.gnugrep
              ];
            } ''
              umask 022
              export HOME="$TMPDIR/home"
              export XDG_CONFIG_HOME="$TMPDIR/config"
              export XDG_DATA_HOME="$TMPDIR/data"
              export XDG_CACHE_HOME="$TMPDIR/cache"
              export XDG_STATE_HOME="$TMPDIR/state"
              mkdir -p "$HOME" "$XDG_STATE_HOME/autolith"
              printf '%s\n' preserved > "$XDG_STATE_HOME/autolith/private-state"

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

              AUTOLITH_INSTALLATION_KIND=nix \
                AUTOLITH_NIX_SOURCE_ROOT="${autolith.autolithSystem}/" \
                GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=safe.directory \
                GIT_CONFIG_VALUE_0="${autolith.autolithSystem}" \
                "${autolith.runtime}/bin/sbcl" \
                --noinform --no-sysinit --no-userinit --non-interactive \
                --load "${autolith.runtime.asdfFasl}/asdf.${autolith.runtime.faslExt}" \
                --eval '(asdf:load-system :autolith)' \
                --eval '(let* ((source #P"${autolith.autolithSystem}/")
                                (core #P"${autolith.activeImage}/autolith-active.core")
                                (config (autolith::make-configuration
                                         :source-root source :active-image-core core
                                         :provider-validation-p nil))
                                (arguments (list "--version")))
                           (assert (equal (rest (autolith::active-image-process-command config arguments))
                                          (list "--noinform" "--core" (namestring core)
                                                "--end-runtime-options" (namestring source) "--version")))
                           (autolith::platform-setenv "AUTOLITH_NIX_SOURCE_ROOT" "${upgradeAutolith.autolithSystem}/")
                           (assert (equal (rest (autolith::active-image-process-command config arguments))
                                          (list "--noinform" "--script"
                                                (namestring (merge-pathnames "bin/autolith-active" source))
                                                "--version"))))'
              test ! -e "$XDG_DATA_HOME/autolith/nix"
              test ! -e "$XDG_DATA_HOME/autolith/active"

              cache_directory="$XDG_CACHE_HOME/autolith/nix/asdf-cache/${cacheName}"
              test -d "$cache_directory"
              test "$(stat -c %a "$XDG_CACHE_HOME/autolith")" = 700
              chmod 750 "$XDG_CACHE_HOME/autolith"
              recovery_output="$TMPDIR/recovery-output"
              autolith --recovery --list > "$recovery_output" 2>&1
              grep -Fxq 'No retained generations exist.' "$recovery_output"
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

              # A second package sharing the same XDG roots must start from its
              # own active core and ASDF cache without touching the user's
              # private state.
              upgrade_output="$TMPDIR/upgrade-output"
              "${upgradeAutolith}/bin/autolith" --version > "$upgrade_output" 2>&1
              test "$(cat "$upgrade_output")" = \
                "autolith version ${upgradeAutolith.autolithSystem.version}"
              test "${upgradeCacheName}" != "${cacheName}"
              test -d "$XDG_CACHE_HOME/autolith/nix/asdf-cache/${upgradeCacheName}"
              test "$(cat "$XDG_STATE_HOME/autolith/private-state")" = preserved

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
                --eval '(asdf:load-system :autolith/tests)' \
                --eval '(let ((result (autolith::acp-launcher-tests--initialize-with-caller-environment "${autolith}/bin/autolith"))) (assert (equal "autolith" (agentcomms:json-get (agentcomms:json-get result "agentInfo") "name"))) (assert (agentcomms:acp-capability-enabled-p (agentcomms:json-get result "agentCapabilities") "loadSession")))'
              touch "$out"
            '';
          };
        };
    };
}
