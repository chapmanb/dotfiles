{ config, pkgs, ... }:

let
  # Brave exports unstable LD_LIBRARY_PATH and GIO/GDK variables that break
  # stable keepassxc-proxy's glibc RUNPATH resolution when spawned via native
  # messaging. Wrap keepassxc-proxy to clear those variables and point the
  # browser host manifests at the wrapper.
  keepassxcCleanProxy = pkgs.symlinkJoin {
    name = "keepassxc-${pkgs.keepassxc.version}-clean-proxy";
    paths = [ pkgs.keepassxc ];
    nativeBuildInputs = [ pkgs.makeBinaryWrapper ];
    postBuild = ''
      rm "$out/bin/keepassxc-proxy"
      makeWrapper "${pkgs.keepassxc}/bin/keepassxc-proxy" "$out/bin/keepassxc-proxy" \
        --unset LD_LIBRARY_PATH \
        --unset GIO_EXTRA_MODULES \
        --unset GDK_PIXBUF_MODULE_FILE \
        --unset QT_PLUGIN_PATH
      for manifest in \
        etc/chromium/native-messaging-hosts/org.keepassxc.keepassxc_browser.json \
        lib/mozilla/native-messaging-hosts/org.keepassxc.keepassxc_browser.json; do
        if [ -e "$out/$manifest" ]; then
          rm "$out/$manifest"
          substitute "${pkgs.keepassxc}/$manifest" "$out/$manifest" \
            --replace-fail "${pkgs.keepassxc}" "$out"
        fi
      done
    '';
    meta = removeAttrs pkgs.keepassxc.meta [ "outputsToInstall" ];
  };
  keepassxc = config.programs.keepassxc.package;
  keepassxcBin = "${keepassxc}/bin/keepassxc";
  vaultService = pkgs.runCommand "vault-service" { } ''
    install -Dm755 ${../bin/vault-service} "$out/bin/vault-service"
    install -Dm644 ${../lib/dotfiles_migrate/vault.py} "$out/lib/dotfiles_migrate/vault.py"
    install -Dm644 ${../lib/dotfiles_migrate/__init__.py} "$out/lib/dotfiles_migrate/__init__.py"
  '';
  runVaultService = "${pkgs.python3}/bin/python3 ${vaultService}/bin/vault-service";
  syncthingGui = "127.0.0.1:8384";
in {
  programs.keepassxc = {
    enable = true;
    package = keepassxcCleanProxy;
    # vault-prepare maintains the writable INI so KeePassXC can save preferences.
    settings = { };
  };

  xdg.configFile = {
    "google-chrome/NativeMessagingHosts/org.keepassxc.keepassxc_browser.json".source =
      "${keepassxc}/etc/chromium/native-messaging-hosts/org.keepassxc.keepassxc_browser.json";

    "autostart/org.keepassxc.KeePassXC.desktop".text = ''
      [Desktop Entry]
      Type=Application
      Name=KeePassXC
      Exec=${keepassxcBin}
      TryExec=${keepassxcBin}
      Terminal=false
      OnlyShowIn=GNOME;
      X-GNOME-Autostart-enabled=true
    '';
  };

  systemd.user.services.vault-prepare = {
    Unit = {
      Description = "Prepare the Vault directory and KeePassXC settings";
      Before = [ "syncthing.service" ];
    };
    Service = {
      Type = "oneshot";
      UMask = "0077";
      Environment = [ "XDG_CONFIG_HOME=${config.xdg.configHome}" ];
      ExecStart = "${runVaultService} prepare";
    };
    Install.WantedBy = [ "default.target" ];
  };

  services.syncthing = {
    enable = true;
    guiAddress = syncthingGui;
    overrideDevices = false;
    overrideFolders = false;
    # Declaring the folder here would replace its interactively paired devices.
    settings.options = {
      globalAnnounceEnabled = false;
      localAnnounceEnabled = true;
      natEnabled = false;
      relaysEnabled = false;
      urAccepted = -1;
      crashReportingEnabled = false;
      autoUpgradeIntervalH = 0;
    };
  };

  systemd.user.services.syncthing = {
    Unit.Requires = [ "vault-prepare.service" ];
    Service.UMask = "0077";
  };

  systemd.user.services.vault-syncthing-folder = {
    Unit = {
      Description = "Reconcile the Syncthing Vault folder without replacing device pairings";
      After = [ "syncthing-init.service" ];
      Requires = [ "syncthing-init.service" ];
      StartLimitIntervalSec = 60;
      StartLimitBurst = 4;
    };
    Service = {
      Type = "oneshot";
      UMask = "0077";
      ExecStart = "${runVaultService} syncthing-folder --gui-address ${syncthingGui}";
      # syncthing-init can request a restart just before this service runs.
      Restart = "on-failure";
      RestartSec = "2s";
    };
    Install.WantedBy = [ "default.target" ];
  };
}
