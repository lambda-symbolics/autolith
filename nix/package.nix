{ pkgs
, src
, crane
  # Packagers that ship Autolith under another name set these defaults in the
  # launcher. Nonempty AUTOLITH_* environment variables override these defaults.
, directoryName ? null
, productName ? null
, commandName ? null
, siteConfigRoot ? null
}:

let
  lib = pkgs.lib;
  inherit (pkgs.stdenv.hostPlatform.extensions) sharedLibrary;
  colorlispSharedLibraryFlag = if pkgs.stdenv.isDarwin
    then "-dynamiclib"
    else "-shared";
  # Build SBCL with the default generational collector, as the release runtime
  # does. nixpkgs selects the mark-region collector, whose saved cores are
  # mostly zero-filled pages: an empty core is 109 MiB rather than 33 MiB.
  # The nixpkgs install step also copies two outputs of the SBCL test suite,
  # an ELF core object and an executable embedding it, into lib/sbcl/src.
  # They are about 110 MiB each and nothing reads them. Remove the preInstall
  # deletion once the pinned nixpkgs no longer installs them.
  sbcl = pkgs.wrapLisp {
    pkg = pkgs.sbcl.overrideAttrs (old: {
      markRegionGC = false;
      preInstall = (old.preInstall or "") + ''
        rm -f src/runtime/embedcore-sbcl src/runtime/wrappedcore.o
      '';
    } // lib.optionalAttrs (pkgs.stdenv.hostPlatform.isDarwin && old.version == "2.6.6") {
      # Upstream skips BUG-936304 because the stress test is unreliable.
      # Remove this backport when nixpkgs moves to SBCL 2.6.7 or later.
      patches = old.patches ++ [
        (pkgs.fetchpatch {
          url = "https://github.com/sbcl/sbcl/commit/117122e16d4404727e2e6e764faf83cb51d0d3c9.patch";
          hash = "sha256-P5MqL1f53xIcwg9SlQpbF133t9Nr9/6YuK4HEpise1c=";
        })
      ];
    });
    faslExt = "fasl";
    # These flags repeat the ones nixpkgs gives its own SBCL wrapper.
    flags = [ "--dynamic-space-size" "3000" ];
  };
  minimumSbclVersion = lib.removeSuffix "\n" (builtins.readFile "${src}/sbcl-minimum.version");
  fffSourceCommit = lib.removeSuffix "\n" (builtins.readFile "${src}/native/fff/commit");

  # Git dependencies come from qlfile.lock, the same lock qlot installs from.
  # The lock records each git source as
  #   ("name" . (:class qlot/source/git:source-git
  #              :initargs (:remote-url "URL" :ref "SHA") :version "git-SHA"))
  # script/lock-nix-sources.lisp generates nix/sources.nix from this lock.
  # Evaluation checks the repository URL and revision before using each hash.
  # Most sources are fetched by fixed-output derivations at build time.
  # Defingerprinter is still fetched at evaluation because its Nix code is imported.
  qlotLock = builtins.readFile "${src}/qlfile.lock";
  qlotGitSources =
    let
      pattern = ''\("([^"]+)" \.[[:space:]]+\(:class qlot/source/git:source-git[[:space:]]+:initargs \(:remote-url "([^"]+)" :ref "([0-9a-f]{40})"\)'';
      matches = builtins.filter builtins.isList (builtins.split pattern qlotLock);
    in
    builtins.listToAttrs (map (match: {
      name = builtins.elemAt match 0;
      value = {
        url = builtins.elemAt match 1;
        rev = builtins.elemAt match 2;
      };
    }) matches);
  qlotEntry = name:
    qlotGitSources.${name}
      or (throw "qlfile.lock has no git source named ${name}; add it to the qlfile and run ./script/bootstrap.");
  qlotSourceHashes = import ./sources.nix;
  qlotSourceMatches = name:
    let
      entry = qlotEntry name;
      locked = qlotSourceHashes.${name} or {};
    in
    locked ? owner && locked ? repo
    && entry.url == "https://github.com/${locked.owner}/${locked.repo}.git"
    && entry.rev == (locked.rev or null);
  qlotSourcesOutOfDate = builtins.filter
    (name: !qlotSourceMatches name)
    (builtins.attrNames qlotGitSources);
  qlotSourcesNotLocked = lib.subtractLists
    (builtins.attrNames qlotGitSources) (builtins.attrNames qlotSourceHashes);
  qlotLockedSource = name:
    assert lib.assertMsg (qlotSourceMatches name)
      "nix/sources.nix does not match qlfile.lock for ${name}; run sbcl --script script/lock-nix-sources.lisp.";
    qlotSourceHashes.${name};
  qlotSource = name:
    pkgs.fetchFromGitHub { inherit (qlotLockedSource name) owner repo rev hash; };
  # Evaluation imports the Nix expression of this source, so evaluation fetches
  # it. The hash pins the same store path that qlotSource builds.
  qlotEvaluationSource = name:
    let
      locked = qlotLockedSource name;
    in
    builtins.fetchTree {
      type = "github";
      inherit (locked) owner repo rev;
      narHash = locked.hash;
    };
  qlotVersion = name: "git-${builtins.substring 0 12 (qlotEntry name).rev}";

  # Every git source in the lock must have build metadata below. A dependency
  # added to the qlfile without a buildASDFSystem entry fails evaluation here
  # instead of quietly shipping a release that never loaded it.
  qlotLibrariesWithBuildMetadata = [
    "agentcomms" "argo" "cl+ssl" "cl-colorist" "cl-exec-sandbox" "cl-hashline" "cl-jobpond"
    "cl-jpeg" "cl-llm-provider-api" "cl-lsp" "cl-resources" "cl-rfc8252" "cl-rfc8628"
    "cl-skills" "cl-termdown" "cl-worktree" "clasted" "clermaid" "clifff" "clinedi"
    "clinker-transcript" "colordiff" "colorlisp" "daphne" "datalisp" "defingerprinter" "fetch-gist"
    "idsmall" "image-daemon" "lambda-debugger" "lisp-em" "lisp-layout" "llh2" "ls-compat" "ls-flock"
    "mcparen" "org-templater" "parenchek" "prezdivka" "sbcl-generations" "sbcl-workers" "setinka" "sexp-config"
    "sexp-store" "sito" "sophisticated-clipboard" "structlisp" "surgeon" "yolokuva"
  ];
  qlotSourcesWithoutBuildMetadata =
    lib.subtractLists qlotLibrariesWithBuildMetadata (builtins.attrNames qlotGitSources);

  # Use the locked sources throughout the Lisp package scope.
  lispPackages = sbcl.pkgs.overrideScope (final: previous: {
    cl_plus_ssl = previous.cl_plus_ssl.overrideAttrs {
      version = qlotVersion "cl+ssl";
      src = qlotSource "cl+ssl";
    };
    cl-jpeg = previous.cl-jpeg.overrideAttrs {
      version = qlotVersion "cl-jpeg";
      src = qlotSource "cl-jpeg";
    };
  });

  # Quicklisp's NYAML archive includes dangling symlinks in its unused test data.
  nyaml = lispPackages.nyaml.overrideAttrs (old: {
    postInstall = (old.postInstall or "") + ''
      rm -rf "$out/test/yaml-test-suite-data"
    '';
  });

  defingerprinterSource = qlotEvaluationSource "defingerprinter";
  defingerprinter = sbcl.buildASDFSystem {
    pname = "defingerprinter";
    version = qlotVersion "defingerprinter";
    src = defingerprinterSource;
    lispLibs = with lispPackages; [ cffi babel bordeaux-threads ];
  };

  # Import upstream packaging from the same locked checkout as the Lisp binding.
  # Loading the ASDF system does not load this library or initialize its model.
  defingerprinterSupported = builtins.elem pkgs.stdenv.hostPlatform.system
    [ "aarch64-darwin" "aarch64-linux" "x86_64-linux" ];
  defingerprinterPackages = (import "${defingerprinterSource}/nix/default.nix" {
    inherit crane;
  }) { inherit pkgs; };
  # The upstream postInstall moves the library to $lib before crane strips the
  # vendored crate paths from $out. Those paths in the library would keep every
  # crate source in the closure. Remove this override once upstream strips the
  # references from every output.
  defingerprinterNative = if defingerprinterSupported then
    defingerprinterPackages.packages.default.overrideAttrs (old: {
      postInstall = (old.postInstall or "") + ''
        removeReferencesToVendoredSources "$lib" "$cargoVendorDir"
        removeReferencesToVendoredSources "$bin" "$cargoVendorDir"
      '';
    })
    else null;

  defingerprinterChecks = pkgs.runCommand "autolith-defingerprinter-checks" {
    nativeBuildInputs = [ (sbcl.withPackages (_: [ defingerprinter ])) ];
  } ''
    export HOME="$TMPDIR/home"
    mkdir -p "$HOME"
    export DEFINGERPRINTER_LIBRARY="${defingerprinterNative.lib}/lib/libdefingerprinter${sharedLibrary}"
    # ASDF loading must not open the native library before explicit consent.
    sbcl --noinform --no-sysinit --no-userinit --non-interactive \
      --eval '(require :asdf)' \
      --eval '(asdf:load-system :defingerprinter)' \
      --eval '(assert (null defingerprinter::*library*))' \
      --eval '(assert (null defingerprinter::*library-path*))' \
      --load "${defingerprinterSource}/tests/cffi.lisp" \
      --eval '(defingerprinter-tests:run-tests)'
    touch "$out"
  '';

  agentcomms = sbcl.buildASDFSystem {
    pname = "agentcomms";
    version = qlotVersion "agentcomms";
    src = qlotSource "agentcomms";
    lispLibs = [ argo llh2 lsCompat ] ++ (with lispPackages; [
      babel
      bordeaux-threads
      cl-base64
      ironclad
      serapeum
      usocket
    ]);
  };

  llh2 = sbcl.buildASDFSystem {
    pname = "llh2";
    version = qlotVersion "llh2";
    src = qlotSource "llh2";
    systems = [ "llh2" ];
    lispLibs = with lispPackages; [
      bordeaux-threads
      cl-base64
      serapeum
    ];
  };

  clColorist = sbcl.buildASDFSystem {
    pname = "cl-colorist";
    version = qlotVersion "cl-colorist";
    src = qlotSource "cl-colorist";
  };

  clLlmProviderApi = sbcl.buildASDFSystem {
    pname = "cl-llm-provider-api";
    version = qlotVersion "cl-llm-provider-api";
    systems = [
      "cl-llm-provider-api"
      "cl-llm-provider-api/wire"
      "cl-llm-provider-api/dexador"
      "cl-llm-provider-api/context"
      "cl-llm-provider-api/contracts"
      "cl-llm-provider-api/registry"
    ];
    src = qlotSource "cl-llm-provider-api";
    lispLibs = with lispPackages; [
      argo
      babel
      bordeaux-threads
      ironclad
      yason
      dexador
      cl_plus_ssl
      usocket
      clinkerTranscript
      clRfc8628
    ];
  };

  clLsp = sbcl.buildASDFSystem {
    pname = "cl-lsp";
    version = qlotVersion "cl-lsp";
    src = qlotSource "cl-lsp";
    lispLibs = [ argo sexpConfig ] ++ (with lispPackages; [
      bordeaux-threads
      quri
      serapeum
    ]);
  };

  clRfc8252 = sbcl.buildASDFSystem {
    pname = "cl-rfc8252";
    version = qlotVersion "cl-rfc8252";
    src = qlotSource "cl-rfc8252";
    lispLibs = [ clRfc8628 ] ++ (with lispPackages; [
      babel
      cl-base64
      ironclad
      quri
      usocket
    ]);
  };
  clRfc8628 = sbcl.buildASDFSystem {
    pname = "cl-rfc8628";
    version = qlotVersion "cl-rfc8628";
    src = qlotSource "cl-rfc8628";
    lispLibs = with lispPackages; [
      bordeaux-threads
      cl-base64
      dexador
      quri
      yason
    ];
  };

  clinkerTranscript = sbcl.buildASDFSystem {
    pname = "clinker-transcript";
    version = qlotVersion "clinker-transcript";
    src = qlotSource "clinker-transcript";
    lispLibs = with lispPackages; [
      yason
      structlisp
    ];
  };

  lambdaDebugger = sbcl.buildASDFSystem {
    pname = "lambda-debugger";
    version = qlotVersion "lambda-debugger";
    src = qlotSource "lambda-debugger";
    lispLibs = [ lispPackages.trivial-gray-streams ];
  };

  imageDaemon = sbcl.buildASDFSystem {
    pname = "image-daemon";
    version = qlotVersion "image-daemon";
    src = qlotSource "image-daemon";
    systems = [ "image-daemon" "image-daemon/runtime" "image-daemon/eval" "image-daemon/messages" ];
    lispLibs = [
      idsmall
      lispPackages.ironclad
      lispPackages.bordeaux-threads
      lispPackages.serapeum
      lsCompat
      lsFlock
      sexpConfig
      sexpStore
      structlisp
      lispPackages.trivial-gray-streams
    ];
  };

  argo = sbcl.buildASDFSystem {
    pname = "argo";
    version = qlotVersion "argo";
    src = qlotSource "argo";
    lispLibs = with lispPackages; [
      flexi-streams
      serapeum
      yason
    ];
  };

  setinka = sbcl.buildASDFSystem {
    pname = "setinka";
    version = qlotVersion "setinka";
    src = qlotSource "setinka";
    lispLibs = with lispPackages; [
      bordeaux-threads
      serapeum
    ];
  };

  lsCompat = sbcl.buildASDFSystem {
    pname = "ls-compat";
    version = qlotVersion "ls-compat";
    src = qlotSource "ls-compat";
    systems = [ "ls-compat" "ls-compat/posix" "ls-compat/files" "ls-compat/tcp" ];
    lispLibs = with lispPackages; [
      babel
      serapeum
      usocket
    ];
  };

  lsFlock = sbcl.buildASDFSystem {
    pname = "ls-flock";
    version = qlotVersion "ls-flock";
    src = qlotSource "ls-flock";
    lispLibs = with lispPackages; [
      bordeaux-threads
    ];
  };

  clSkills = sbcl.buildASDFSystem {
    pname = "cl-skills";
    version = qlotVersion "cl-skills";
    src = qlotSource "cl-skills";
    systems = [ "cl-skills" "cl-skills/executable" ];
    lispLibs = [
      clLlmProviderApi
      lispPackages.ironclad
      lsCompat
      nyaml
      lispPackages.serapeum
      sexpConfig
    ];
  };

  clinedi = sbcl.buildASDFSystem {
    pname = "clinedi";
    version = qlotVersion "clinedi";
    src = qlotSource "clinedi";
    systems = [ "clinedi" "clinedi/posix" "clinedi/lisp-layout" ];
    lispLibs = [ clColorist parenchek ] ++ (with lispPackages; [ bordeaux-threads trivial-gray-streams ]);
  };

  mcparen = sbcl.buildASDFSystem {
    pname = "mcparen";
    version = qlotVersion "mcparen";
    src = qlotSource "mcparen";
    systems = [ "mcparen" "mcparen/managed" ];
    lispLibs = [ argo lsCompat ] ++ (with lispPackages; [
      babel
      bordeaux-threads
      dexador
      quri
      serapeum
    ]);
  };

  colorlispSource = qlotSource "colorlisp";

  colorlispNativeLibrary = pkgs.stdenv.mkDerivation {
    pname = "colorlisp-tree-sitter";
    version = qlotVersion "colorlisp";
    src = colorlispSource;
    # Any SBCL can run the build script, so the cached nixpkgs one is used.
    nativeBuildInputs = [ pkgs.sbcl ];
    dontConfigure = true;
    buildPhase = ''
      runHook preBuild
      sbcl --noinform --disable-debugger --script script/build-native.lisp \
        shared "$PWD/libcolorlisp-tree-sitter${sharedLibrary}" \
        "$CC" "$AR" "${colorlispSharedLibraryFlag}"
      runHook postBuild
    '';
    installPhase = ''
      runHook preInstall
      install -Dm755 libcolorlisp-tree-sitter${sharedLibrary} \
        "$out/lib/libcolorlisp-tree-sitter${sharedLibrary}"
      runHook postInstall
    '';
  };

  # The Lisp system needs only its code, highlight queries and licenses. Its
  # FASLs record their source paths, so the C sources of the vendored grammars
  # stay out of this tree instead of being kept alive at runtime.
  colorlispLispSource = pkgs.runCommand "colorlisp-lisp-source" {} ''
    cp -R ${colorlispSource} "$out"
    chmod -R u+w "$out"
    rm -r "$out/vendor/grammars" "$out/vendor/tree-sitter" "$out/vendor/common"
  '';

  colorlisp = sbcl.buildASDFSystem {
    pname = "colorlisp";
    version = qlotVersion "colorlisp";
    src = colorlispLispSource;
    lispLibs = with lispPackages; [
      babel
      cffi
      cl-ppcre
    ];
    # ColorLisp loads its bundled library when COLORLISP_NATIVE_LIBRARY is
    # unset. It cannot build one, because the grammar sources are absent.
    postInstall = ''
      ln -s "${colorlispNativeLibrary}/lib/libcolorlisp-tree-sitter${sharedLibrary}" \
        "$out/native/libcolorlisp-tree-sitter.so"
    '';
  };

  colordiff = sbcl.buildASDFSystem {
    pname = "colordiff";
    version = qlotVersion "colordiff";
    src = qlotSource "colordiff";
    lispLibs = [
      clColorist
      colorlisp
    ];
  };

  clermaid = sbcl.buildASDFSystem {
    pname = "clermaid";
    version = qlotVersion "clermaid";
    src = qlotSource "clermaid";
    lispLibs = [ clinedi ];
  };

  lispEm = sbcl.buildASDFSystem {
    pname = "lisp-em";
    version = qlotVersion "lisp-em";
    src = qlotSource "lisp-em";
    systems = [ "lisp-em" ];
    lispLibs = [ argo lispPackages.cl-base64 ];
  };

  lispLayout = sbcl.buildASDFSystem {
    pname = "lisp-layout";
    version = qlotVersion "lisp-layout";
    src = qlotSource "lisp-layout";
    systems = [ "lisp-layout" ];
    lispLibs = [ lispPackages.serapeum ];
  };

  clTermdown = sbcl.buildASDFSystem {
    pname = "cl-termdown";
    version = qlotVersion "cl-termdown";
    src = qlotSource "cl-termdown";
    lispLibs = with lispPackages; [
      clinedi
      clermaid
      colordiff
      colorlisp
      serapeum
    ];
  };

  parenchek = sbcl.buildASDFSystem {
    pname = "parenchek";
    version = qlotVersion "parenchek";
    src = qlotSource "parenchek";
    lispLibs = [ lsCompat ] ++ (with lispPackages; [
      serapeum
    ]);
  };

  orgTemplater = sbcl.buildASDFSystem {
    pname = "org-templater";
    version = qlotVersion "org-templater";
    src = qlotSource "org-templater";
  };

  structlisp = sbcl.buildASDFSystem {
    pname = "structlisp";
    version = qlotVersion "structlisp";
    src = qlotSource "structlisp";
  };

  clHashline = sbcl.buildASDFSystem {
    pname = "cl-hashline";
    version = qlotVersion "cl-hashline";
    src = qlotSource "cl-hashline";
    systems = [ "cl-hashline" ];
    lispLibs = [ structlisp ] ++ (with lispPackages; [ babel ironclad ]);
  };

  clifff = sbcl.buildASDFSystem {
    pname = "clifff";
    version = qlotVersion "clifff";
    src = qlotSource "clifff";
    lispLibs = with lispPackages; [
      bordeaux-threads
      cffi
    ];
  };

  sexpStore = sbcl.buildASDFSystem {
    pname = "sexp-store";
    version = qlotVersion "sexp-store";
    src = qlotSource "sexp-store";
    lispLibs = [ lsCompat lsFlock sexpConfig ];
  };

  datalisp = sbcl.buildASDFSystem {
    pname = "datalisp";
    version = qlotVersion "datalisp";
    src = qlotSource "datalisp";
    lispLibs = [ sexpConfig sexpStore ] ++ (with lispPackages; [ alexandria serapeum ]);
  };

  sbclWorkers = sbcl.buildASDFSystem {
    pname = "sbcl-workers";
    version = qlotVersion "sbcl-workers";
    src = qlotSource "sbcl-workers";
    systems = [ "sbcl-workers" "sbcl-workers/host-callbacks" ];
    lispLibs = [ lsCompat sexpStore ] ++ (with lispPackages; [
      bordeaux-threads
      trivial-gray-streams
    ]);
  };

  yolokuva = sbcl.buildASDFSystem {
    pname = "yolokuva";
    version = qlotVersion "yolokuva";
    src = qlotSource "yolokuva";
    systems = [ "yolokuva" "yolokuva/opticl" ];
    lispLibs = with lispPackages; [ opticl ];
  };

  surgeon = sbcl.buildASDFSystem {
    pname = "surgeon";
    version = qlotVersion "surgeon";
    src = qlotSource "surgeon";
    lispLibs = [ lsCompat ] ++ (with lispPackages; [
      closer-mop
      serapeum
    ]);
  };

  idsmall = sbcl.buildASDFSystem {
    pname = "idsmall";
    version = qlotVersion "idsmall";
    src = qlotSource "idsmall";
    lispLibs = with lispPackages; [ bordeaux-threads ];
  };

  prezdivka = sbcl.buildASDFSystem {
    pname = "prezdivka";
    version = qlotVersion "prezdivka";
    src = qlotSource "prezdivka";
  };

  sito = sbcl.buildASDFSystem {
    pname = "sito";
    version = qlotVersion "sito";
    src = qlotSource "sito";
  };

  sexpConfig = sbcl.buildASDFSystem {
    pname = "sexp-config";
    version = qlotVersion "sexp-config";
    src = qlotSource "sexp-config";
  };

  sophisticatedClipboard = sbcl.buildASDFSystem {
    pname = "sophisticated-clipboard";
    version = qlotVersion "sophisticated-clipboard";
    src = qlotSource "sophisticated-clipboard";
    lispLibs = with lispPackages; [ cl-base64 flexi-streams ];
  };

  sbclGenerations = sbcl.buildASDFSystem {
    pname = "sbcl-generations";
    version = qlotVersion "sbcl-generations";
    src = qlotSource "sbcl-generations";
    lispLibs = with lispPackages; [ bordeaux-threads ironclad ];
  };

  clJobpond = sbcl.buildASDFSystem {
    pname = "cl-jobpond";
    version = qlotVersion "cl-jobpond";
    src = qlotSource "cl-jobpond";
    systems = [
      "cl-jobpond"
      "cl-jobpond/durable-state"
      "cl-jobpond/schedules"
      "cl-jobpond/mailboxes"
      "cl-jobpond/completions"
    ];
    lispLibs = with lispPackages; [ bordeaux-threads ];
  };

  clResources = sbcl.buildASDFSystem {
    pname = "cl-resources";
    version = qlotVersion "cl-resources";
    src = qlotSource "cl-resources";
    lispLibs = with lispPackages; [ babel bordeaux-threads ];
  };

  clWorktree = sbcl.buildASDFSystem {
    pname = "cl-worktree";
    version = qlotVersion "cl-worktree";
    src = qlotSource "cl-worktree";
  };

  clasted = sbcl.buildASDFSystem {
    pname = "clasted";
    version = qlotVersion "clasted";
    src = qlotSource "clasted";
    systems = [ "clasted" "clasted/ast-grep" ];
    lispLibs = [ argo ] ++ (with lispPackages; [ babel ironclad ]);
  };

  daphne = sbcl.buildASDFSystem {
    pname = "daphne";
    version = qlotVersion "daphne";
    src = qlotSource "daphne";
    lispLibs = [ argo ] ++ (with lispPackages; [ babel bordeaux-threads ]);
  };

  clExecSandboxSource = qlotSource "cl-exec-sandbox";

  clExecSandbox = sbcl.buildASDFSystem {
    pname = "cl-exec-sandbox";
    version = qlotVersion "cl-exec-sandbox";
    src = clExecSandboxSource;
  };

  # Full-access execution on Linux and macOS still needs process-group supervision.
  # Linux also builds the sandbox helper for seccomp and network namespaces;
  # macOS sandboxing uses the system Seatbelt backend instead.
  sandboxHelper = pkgs.stdenv.mkDerivation {
    pname = "cl-exec-sandbox-helper";
    version = "0.1.0";
    src = clExecSandboxSource;
    nativeBuildInputs = [ pkgs.bash ];
    dontConfigure = true;
    buildPhase = ''
      runHook preBuild
      bash scripts/build-helper
      runHook postBuild
    '';
    installPhase = ''
      runHook preInstall
      install -Dm755 build/cl-exec-sandbox-process-group \
        "$out/libexec/cl-exec-sandbox-process-group"
      ${lib.optionalString pkgs.stdenv.isLinux ''
        install -Dm755 build/cl-exec-sandbox-helper \
          "$out/libexec/cl-exec-sandbox-helper"
      ''}
      runHook postInstall
    '';
  };

  fffLibrary = pkgs.rustPlatform.buildRustPackage {
    pname = "fff-c";
    version = "unstable-${builtins.substring 0 7 fffSourceCommit}";
    src = pkgs.fetchFromGitHub {
      owner = "dmtrKovalenko";
      repo = "fff";
      rev = fffSourceCommit;
      hash = "sha256-CKWthCiJzsonqqwrEacooZx6p1PbfXzWKprrartPfcQ=";
    };
    cargoHash = "sha256-v9Bqp7kXtMPwTaoyiaMZA47AUjAN3EkCeSa94JWauyA=";
    cargoBuildFlags = [ "-p" "fff-c" ];
    cargoTestFlags = [ "-p" "fff-c" ];
    nativeBuildInputs = [ pkgs.cmake pkgs.pkg-config ];
    buildInputs = [ pkgs.zlib ];
    installPhase = ''
      runHook preInstall
      install -Dm755 \
        "$(find target -type f -name 'libfff_c${sharedLibrary}' -print -quit)" \
        "$out/lib/libfff_c${sharedLibrary}"
      runHook postInstall
    '';
  };

  fetchGist = sbcl.buildASDFSystem {
    pname = "fetch-gist";
    version = qlotVersion "fetch-gist";
    src = qlotSource "fetch-gist";
    lispLibs = with lispPackages; [
      dexador
      plump
    ];
  };

  autolithSystem = sbcl.buildASDFSystem {
    pname = "autolith";
    version = lib.removeSuffix "\n" (builtins.readFile "${src}/VERSION");
    inherit src;
    systems = [ "autolith" "autolith/structural" "autolith/debug" ];
    lispLibs = with lispPackages; [
      agentcomms
      argo
      bordeaux-threads
      cl-base64
      cffi
      clingon
      closer-mop
      colorlisp
      colordiff
      clTermdown
      lispEm
      lispLayout
      dexador
      defingerprinter
      fetchGist
      ironclad
      parenchek
      orgTemplater
      quri
      serapeum
      alexandria
      split-sequence
      trivial-gray-streams
      clColorist
      clinedi
      clExecSandbox
      clHashline
      clifff
      clinkerTranscript
      clJobpond
      clLlmProviderApi
      clLsp
      clResources
      clRfc8252
      clRfc8628
      clSkills
      clWorktree
      clasted
      daphne
      datalisp
      idsmall
      imageDaemon
      lambdaDebugger
      lsCompat
      lsFlock
      mcparen
      prezdivka
      sbclGenerations
      sbclWorkers
      setinka
      sito
      sexpConfig
      sexpStore
      sophisticatedClipboard
      structlisp
      surgeon
      yolokuva
    ];
    nativeBuildInputs = [ pkgs.git ];

    postInstall = ''
      # Detached sessions execute the source launcher directly, without the wrapper.
      substituteInPlace "$out/bin/autolith" \
        --replace-fail '#!/usr/bin/env bash' '#!${pkgs.bash}/bin/bash'

      # Upstream launchers load .qlot/setup.lisp. Map that tiny interface to
      # the Nix-provided ASDF registry so startup and image builds stay offline.
      mkdir -p "$out/.qlot"
      cat > "$out/.qlot/setup.lisp" <<'LISP'
      (require :asdf)
      ;; Match the ASDF used to compile the Nix-provided dependency FASLs.
      (load (uiop:getenv "ASDF"))
      (let* ((source-root (uiop:getenv "AUTOLITH_NIX_SOURCE_ROOT"))
             (cache-root  (uiop:getenv "AUTOLITH_ASDF_CACHE")))
        (when (and source-root cache-root)
          (let* ((source
                   (uiop:ensure-directory-pathname source-root))
                 (configuration
                   (asdf/output-translations:parse-output-translations-string
                    (uiop:getenv "ASDF_OUTPUT_TRANSLATIONS")))
                 (entry
                   (find-if
                    (lambda (candidate)
                      (and (consp candidate)
                           (stringp (first candidate))
                           (uiop:pathname-equal
                            source
                            (uiop:ensure-directory-pathname
                             (first candidate)))))
                    (rest configuration))))
            (unless entry
              (error "No Nix ASDF mapping exists for ~A" source-root))
            (setf (second entry) (format nil "~A//" cache-root))
            (asdf:initialize-output-translations configuration))))
      (defpackage #:ql
        (:use #:cl)
        (:export #:quickload))
      (in-package #:ql)
      (defun quickload (system &key silent &allow-other-keys)
        (declare (ignore silent))
        (asdf:load-system system))
      LISP

      rm -f "$out/.gitignore"
      cp ${src}/.gitignore "$out/.gitignore"
      chmod u+w "$out/.gitignore"
      printf '\n/nix-support/\n' >> "$out/.gitignore"

      # Autolith records source provenance with Git. Flake source archives do
      # not contain .git, so create a deterministic, read-only repository.
      # The empty template omits the sample hooks, which would keep Perl alive.
      git init --quiet --template= --initial-branch=master "$out"
      git -C "$out" config user.name "Autolith Nix build"
      git -C "$out" config user.email "nix-build@localhost"
      git -C "$out" config gc.auto 0
      git -C "$out" config maintenance.auto false
      git -C "$out" add --all
      GIT_AUTHOR_DATE='2000-01-01T00:00:00Z' \
        GIT_COMMITTER_DATE='2000-01-01T00:00:00Z' \
        git -C "$out" commit --quiet --message "Autolith source"

      # A stat-less index does not need refreshing when Git reads it from the
      # immutable Nix store at runtime.
      rm "$out/.git/index"
      git -C "$out" read-tree HEAD

      # Pack synchronously before Nix scans the output. Background maintenance
      # can otherwise remove loose objects during the fixup phase.
      git -C "$out" gc --quiet --prune=now
    '';
  };

  # The test system and FiveAM are development dependencies. Only the flake's
  # checks load them, from this variant, so the package never contains them.
  autolithTests = autolithSystem.overrideLispAttrs (old: {
    pname = "autolith-tests";
    systems = old.systems ++ [ "autolith/tests" ];
    lispLibs = old.lispLibs ++ (with lispPackages; [ fiveam ]);
  });

  testRuntime = sbcl.withPackages (_: [ autolithTests ]);

  # Include the trusted native path in SBCL launches as well as the CLI, so
  # workers and checks inherit it without enabling diagnostics consent.
  runtime = (sbcl.withPackages (_: [ autolithSystem ])).overrideAttrs (old: {
    # Preserve empty ASDF output-mapping fields in the existing binary wrapper.
    nativeBuildInputs = (old.nativeBuildInputs or []) ++ [ pkgs.makeBinaryWrapper ];
    postFixup = (old.postFixup or "") + lib.optionalString defingerprinterSupported ''
      wrapProgram "$out/bin/sbcl" \
        --set AUTOLITH_DEFINGERPRINTER_LIBRARY "${defingerprinterNative.lib}/lib/libdefingerprinter${sharedLibrary}"
    '' + ''
      # Capture before withPackages' binary wrapper prefixes ASDF settings,
      # including direct worker and development-runtime invocations.
      mv "$out/bin/sbcl" "$out/bin/.autolith-sbcl"
      cat > "$out/bin/sbcl" <<EOF
      #!${pkgs.bash}/bin/bash
      source "${autolithSystem}/script/launcher-cli.sh"
      autolith_launcher_capture_asdf_environment
      # Keep private startup independent of the captured caller configuration.
      unset CL_SOURCE_REGISTRY ASDF_OUTPUT_TRANSLATIONS
      exec "$out/bin/.autolith-sbcl" "\$@"
      EOF
      chmod +x "$out/bin/sbcl"
    '';
  });

  # nixpkgs installs the patched source that it compiled SBCL from below
  # lib/sbcl. Autolith expects a source root with version.lisp-expr, which the
  # installation omits, so this root links the installed source directories
  # instead of unpacking a second, unpatched copy of the archive.
  sbclSource = pkgs.runCommand "autolith-sbcl-${sbcl.version}-source" {} ''
    mkdir -p "$out"
    printf '"%s"\n' ${lib.escapeShellArg sbcl.version} > "$out/version.lisp-expr"
    ln -s ${sbcl}/lib/sbcl/src "$out/src"
    ln -s ${sbcl}/lib/sbcl/contrib "$out/contrib"
    test -f "$out/src/code/list.lisp"
    test -f "$out/contrib/sb-sprof/sb-sprof.asd"
  '';

  # Resolve helpers from the Nix store, not the Lisp system's build directory.
  sandboxEnvironment = ''
    export CL_EXEC_SANDBOX_PROCESS_GROUP_HELPER="${sandboxHelper}/libexec/cl-exec-sandbox-process-group"
  '' + lib.optionalString pkgs.stdenv.isLinux ''
    export CL_EXEC_SANDBOX_BWRAP="${pkgs.bubblewrap}/bin/bwrap"
    export CL_EXEC_SANDBOX_HELPER="${sandboxHelper}/libexec/cl-exec-sandbox-helper"
  '';

  # The pristine recovery image depends only on this package, and Autolith
  # never writes to it, so Nix builds it once as a read-only output beside the
  # source. A saved SBCL core is not bit-for-bit reproducible, and its manifest
  # records the build time, so this output must not be rebuilt for comparison.
  recoveryImage = pkgs.runCommand "autolith-recovery-image-${autolithSystem.version}" {
    nativeBuildInputs = [ pkgs.gitMinimal ];
  } ''
    export HOME="$TMPDIR/home"
    export XDG_CONFIG_HOME="$TMPDIR/config"
    export XDG_DATA_HOME="$TMPDIR/data"
    export XDG_STATE_HOME="$TMPDIR/state"
    export AUTOLITH_SBCL="${runtime}/bin/sbcl"
    export AUTOLITH_SBCL_SOURCE_ROOT="${sbclSource}"
    export AUTOLITH_ASDF_CACHE="$TMPDIR/asdf-cache"
    export AUTOLITH_NIX_SOURCE_ROOT="${autolithSystem}/"
    export AUTOLITH_INSTALLATION_KIND=nix
    export GIT_CONFIG_COUNT=1
    export GIT_CONFIG_KEY_0=safe.directory
    export GIT_CONFIG_VALUE_0="${autolithSystem}"
    export GIT_OPTIONAL_LOCKS=0

    mkdir -p "$HOME" "$AUTOLITH_ASDF_CACHE" "$out"
    "$AUTOLITH_SBCL" --script "${autolithSystem}/script/build-recovery.lisp" \
      "$out/autolith-recovery.core"
    test -f "$out/autolith-recovery.core"
    test -f "$out/manifest.sexp"
  '';

  # The active image is built from the packaged source like the recovery image.
  # Durable self-modifications are replay scripts in private Git history that
  # load after it, so the running agent never writes this core.
  activeImage = pkgs.runCommand "autolith-active-image-${autolithSystem.version}" {
    nativeBuildInputs = [ pkgs.gitMinimal ];
  } ''
    export HOME="$TMPDIR/home"
    export XDG_CONFIG_HOME="$TMPDIR/config"
    export XDG_DATA_HOME="$TMPDIR/data"
    export XDG_STATE_HOME="$TMPDIR/state"
    export AUTOLITH_SBCL="${runtime}/bin/sbcl"
    export AUTOLITH_SBCL_SOURCE_ROOT="${sbclSource}"
    export AUTOLITH_ASDF_CACHE="$TMPDIR/asdf-cache"
    export AUTOLITH_NIX_SOURCE_ROOT="${autolithSystem}/"
    export AUTOLITH_INSTALLATION_KIND=nix
    export COLORLISP_NATIVE_LIBRARY="${colorlispNativeLibrary}/lib/libcolorlisp-tree-sitter${sharedLibrary}"
    export AUTOLITH_FFF_LIBRARY="${fffLibrary}/lib/libfff_c${sharedLibrary}"
    ${sandboxEnvironment}
    export GIT_CONFIG_COUNT=1
    export GIT_CONFIG_KEY_0=safe.directory
    export GIT_CONFIG_VALUE_0="${autolithSystem}"
    export GIT_OPTIONAL_LOCKS=0

    mkdir -p "$HOME" "$AUTOLITH_ASDF_CACHE" "$out"
    "$AUTOLITH_SBCL" --script "${autolithSystem}/script/build-active.lisp" \
      "$out/autolith-active.core" --runtime-policy os-version-independent
    test -f "$out/autolith-active.core"
    test -f "$out/manifest.sexp"
  '';

  # Packaged defaults apply if the corresponding variables are unset or empty.
  portableName = name: builtins.match "[A-Za-z0-9][A-Za-z0-9._-]*" name != null;
  launcherName = if commandName == null then "autolith" else commandName;
  packagedDefault = variable: value:
    lib.optionalString (value != null) ''
      if [ -z "''${${variable}:-}" ]; then
        export ${variable}=${lib.escapeShellArg (toString value)}
      fi
    '';
  packagedDefaults = lib.concatStrings [
    (packagedDefault "AUTOLITH_DIRECTORY_NAME" directoryName)
    (packagedDefault "AUTOLITH_PRODUCT_NAME" productName)
    (packagedDefault "AUTOLITH_COMMAND_NAME" commandName)
    (packagedDefault "AUTOLITH_SITE_CONFIG_ROOT" siteConfigRoot)
  ];

in
assert lib.assertMsg (qlotSourcesWithoutBuildMetadata == [])
  "qlfile.lock git sources without Nix build metadata in nix/package.nix: ${toString qlotSourcesWithoutBuildMetadata}";
assert lib.assertMsg (qlotSourcesOutOfDate == [] && qlotSourcesNotLocked == [])
  "nix/sources.nix does not match qlfile.lock for ${toString (qlotSourcesOutOfDate ++ qlotSourcesNotLocked)}; run sbcl --script script/lock-nix-sources.lisp.";
assert lib.assertMsg (lib.subtractLists (builtins.attrNames qlotGitSources) qlotLibrariesWithBuildMetadata == [])
  "nix/package.nix lists build metadata for libraries no longer in qlfile.lock: ${toString (lib.subtractLists (builtins.attrNames qlotGitSources) qlotLibrariesWithBuildMetadata)}";
assert with pkgs.stdenv.hostPlatform;
  (isLinux && (isx86_64 || isAarch64)) || (isDarwin && isAarch64);
assert lib.versionAtLeast sbcl.version minimumSbclVersion;
assert lib.assertMsg (directoryName == null || portableName directoryName)
  "directoryName ${toString directoryName} must match the ASCII pattern ^[A-Za-z0-9][A-Za-z0-9._-]*$.";
assert lib.assertMsg (commandName == null || portableName commandName)
  "commandName ${toString commandName} must match the ASCII pattern ^[A-Za-z0-9][A-Za-z0-9._-]*$.";
pkgs.writeShellApplication {
  name = launcherName;
  runtimeInputs = [
    pkgs.bash
    pkgs.coreutils
    # The full Git package would add Python, Perl and the manual.
    pkgs.gitMinimal
    pkgs.gnugrep
    runtime
  ] ++ lib.optionals pkgs.stdenv.hostPlatform.isLinux [ pkgs.bubblewrap pkgs.procps ];
    text = ''
      ${packagedDefaults}
      # shellcheck source=/dev/null
      source "${autolithSystem}/script/launcher-cli.sh"
      autolith_launcher_capture_asdf_environment
      autolith_launcher_parse nix "$@"
      xdg_base_directory()
      {
        case ''${1:-} in
          /*) printf '%s\n' "$1" ;;
          *) printf '%s\n' "$2" ;;
        esac
      }

      home="''${HOME:-/home/user}"
      data_home=$(xdg_base_directory "''${XDG_DATA_HOME:-}" "$home/.local/share")
      cache_home=$(xdg_base_directory "''${XDG_CACHE_HOME:-}" "$home/.cache")
      directory_name=$(autolith_directory_name) || exit 1
      # ASDF reads this variable before project initialization can validate it.
      export XDG_CACHE_HOME="$cache_home"
    export AUTOLITH_SBCL="${runtime}/bin/sbcl"
    export AUTOLITH_SBCL_SOURCE_ROOT="${sbclSource}"
    export COLORLISP_NATIVE_LIBRARY="${colorlispNativeLibrary}/lib/libcolorlisp-tree-sitter${sharedLibrary}"
    export AUTOLITH_FFF_LIBRARY="${fffLibrary}/lib/libfff_c${sharedLibrary}"
    ${sandboxEnvironment}

    # The packaged source repository is root-owned in /nix/store. Permit Git
    # provenance reads without weakening safe.directory globally.
    export GIT_CONFIG_COUNT=2
    export GIT_CONFIG_KEY_0=safe.directory
    export GIT_CONFIG_VALUE_0="${autolithSystem}"
    export GIT_CONFIG_KEY_1=safe.directory
    export GIT_CONFIG_VALUE_1="${autolithSystem}/.git"
    export GIT_OPTIONAL_LOCKS=0

    # Keep regenerable ASDF output under cache, separately for each package.
    # Every store file has the same timestamp, so ASDF cannot tell the FASLs
    # of one package version from those of another.
    asdf_cache="$cache_home/$directory_name/nix/asdf-cache/${builtins.baseNameOf (toString autolithSystem)}"
    (umask 077; mkdir -p "$data_home/$directory_name" "$cache_home/$directory_name" \
      "$asdf_cache")
    export AUTOLITH_ASDF_CACHE="$asdf_cache"
    export AUTOLITH_NIX_SOURCE_ROOT="${autolithSystem}/"
    export AUTOLITH_INSTALLATION_KIND=nix

    export AUTOLITH_ACTIVE_CORE="${activeImage}/autolith-active.core"
    export AUTOLITH_RECOVERY_CORE="${recoveryImage}/autolith-recovery.core"

    exec ${pkgs.bash}/bin/bash "${autolithSystem}/bin/autolith" "$@"
  '';

  meta = {
    description = "A live, self-modifying Common Lisp agent";
    homepage = "https://github.com/lambda-symbolics/autolith";
    license = lib.licenses.mit;
    mainProgram = launcherName;
    platforms = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ];
  };

  passthru = {
    inherit qlotGitSources;
    inherit defingerprinter defingerprinterNative defingerprinterSupported defingerprinterChecks;
    tests.defingerprinter = defingerprinterChecks;
    inherit autolithSystem clColorist clExecSandbox clifff clinedi clJobpond
      colorlisp colorlispNativeLibrary datalisp fffLibrary idsmall
      activeImage recoveryImage runtime sandboxHelper sbcl sbclGenerations sbclSource mcparen testRuntime
      sbclWorkers sexpConfig sexpStore;
  };
}
