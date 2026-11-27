{ config, lib, pkgs, ... }:

let
  directories = [
    "ginkgo" "personal" "Documents" ".dotfiles" ".ssh" ".gnupg"
    ".password-store" ".keepass" ".aws" ".kube" ".vpn" ".snowflake" ".dbt"
    ".pi" ".claude" ".codex" ".agents" ".gemini"
  ];
  vaultSource = config.fileSystems."/home/bchapman/.keepass".device;
  vaultMount = "home-bchapman-.keepass.mount";
in {
  # Require the backing mount: never silently write into an empty substitute.
  # .config and .local/share deliberately remain local to each OS.
  fileSystems = lib.genAttrs (map (dir: "/home/bchapman/${dir}") directories)
    (target: {
      device = "/mnt/ubuntu/home/bchapman/${baseNameOf target}";
      fsType = "none";
      options = [ "bind" "x-systemd.requires-mounts-for=/mnt/ubuntu" ];
      depends = [ "/mnt/ubuntu" ];
    });

  # Without this, the bind mount can create a missing source as root.
  systemd.services.keepass-mount-source = {
    description = "Create the private Vault directory on Ubuntu before binding it";
    requiredBy = [ vaultMount ];
    before = [ vaultMount ];
    unitConfig = {
      DefaultDependencies = false;
      RequiresMountsFor = [ "/mnt/ubuntu" ];
    };
    serviceConfig = { Type = "oneshot"; User = "bchapman"; UMask = "0077"; };
    script = ''
      set -eu
      source=${lib.escapeShellArg vaultSource}
      test "$(${pkgs.coreutils}/bin/realpath -m -- "$source")" = "$source"
      if ! test -d "$source"; then
        ${pkgs.coreutils}/bin/mkdir -m 0700 -- "$source"
      fi
    '';
  };
}
