# Circus passes the revision of the evaluated branch to the herculesCI output.
{ nixpkgs }:
{ ref, rev, ... }:
let
  linux = nixpkgs.legacyPackages.x86_64-linux;
  darwin = nixpkgs.legacyPackages.aarch64-darwin;
  effect = pkgs: target: tools: options:
    derivation ({
      name = "aui-${target}";
      system = pkgs.stdenv.hostPlatform.system;
      isEffect = true;
      builder = "${pkgs.bash}/bin/bash";
      args = [ ./qualify-aui.sh target rev ];
      effectPath = pkgs.lib.makeBinPath (with pkgs; [
        bash coreutils curl gitMinimal gnugrep gnutar gzip jq
      ] ++ tools);
      SSL_CERT_FILE = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
    } // options);
in {
  onPush = nixpkgs.lib.optionalAttrs (ref == "refs/heads/master") {
    aui.outputs = {
      linux-x86_64 = effect linux "linux-x86_64" [ linux.docker-client ] {
        __hci_effect_mounts = builtins.toJSON { "/var/run/docker.sock" = "docker"; };
      };
      darwin-arm64 = effect darwin "darwin-arm64" [] {
        requiredSystemFeatures = [ "xcode" ];
      };
      openbsd-x86_64 = effect linux "openbsd-x86_64" (with linux; [
        openssh qemu_kvm xz zstd
      ]) {
        requiredSystemFeatures = [ "kvm" ];
        __hci_effect_mounts = builtins.toJSON { "/dev/kvm" = "dev-kvm"; };
        # OpenSSH needs a passwd entry for the user in the effect namespace.
        __hci_effect_fsroot_copy = linux.writeTextDir "etc/passwd"
          "root:x:0:0:root:/build/home:/bin/sh\n";
        python = "${linux.python3}/bin/python";
        anyvm = import ./anyvm.nix { inherit (linux) fetchurl; };
      };
    };
  };
}
