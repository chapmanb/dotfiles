{ config, lib, pkgs, ... }:

let
  dotfiles = "${config.home.homeDirectory}/.dotfiles";
  # Expose only keyring so its bundled interpreter cannot shadow the Python matrix.
  keyringWithGar = pkgs.runCommand "keyring-with-gar" {
    meta.mainProgram = "keyring";
  } ''
    mkdir -p "$out/bin"
    ln -s "${pkgs.python3.withPackages (ps: [ ps.keyring ps.keyrings-google-artifactregistry-auth ])}/bin/keyring" "$out/bin/keyring"
  '';
  # The upstream slow-log script has an unusable Perl shebang and needs my_print_defaults.
  mysql84 = pkgs.symlinkJoin {
    name = "mysql-${pkgs.mysql84.version}-slowlog-runtime";
    paths = [ pkgs.mysql84 ];
    nativeBuildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      rm "$out/bin/mysqldumpslow"
      makeWrapper ${pkgs.perl}/bin/perl "$out/bin/mysqldumpslow" \
        --add-flags "${pkgs.mysql84}/bin/mysqldumpslow" \
        --prefix PATH : "${pkgs.mysql84}/bin"
    '';
  };
  google-cloud-sdk = pkgs.google-cloud-sdk.withExtraComponents [
    pkgs.google-cloud-sdk.components.gke-gcloud-auth-plugin
  ];
  kubernetes-helm = pkgs.wrapHelm pkgs.kubernetes-helm {
    plugins = [ pkgs.kubernetes-helmPlugins.helm-diff ];
  };
  openshell = pkgs.stdenvNoCC.mkDerivation rec {
    pname = "openshell";
    version = "0.1.7";
    src = pkgs.fetchurl {
      url = "https://github.com/NVIDIA/OpenShell/releases/download/v${version}/openshell_${version}-1_amd64.deb";
      sha256 = "c0bbac200db9a4cf691b0bc6dd23e1cf03c0e8156dd71f368ae6bf8e48405fe6";
    };
    nativeBuildInputs = [ pkgs.dpkg pkgs.autoPatchelfHook ];
    buildInputs = [ pkgs.stdenv.cc.cc.lib ];
    dontStrip = true;
    unpackPhase = ''
      dpkg-deb -x "$src" .
    '';
    installPhase = ''
      mkdir -p "$out/bin" "$out/libexec/openshell" "$out/share/doc/openshell"
      install -m 0755 usr/bin/openshell "$out/bin/openshell"
      install -m 0755 usr/bin/openshell-gateway "$out/bin/openshell-gateway"
      install -m 0755 usr/bin/openshell-prover "$out/bin/openshell-prover"
      install -m 0755 usr/libexec/openshell/openshell-driver-vm "$out/libexec/openshell/openshell-driver-vm"
      cp -r usr/share/doc/openshell/* "$out/share/doc/openshell/"
    '';
    meta.mainProgram = "openshell";
  };
in {
  home.username = "bchapman";
  home.homeDirectory = "/home/bchapman";
  home.stateVersion = "24.11";
  programs.home-manager.enable = true;

  # Nix owns tools and base runtimes; project environments and agents stay mutable.
  home.packages = with pkgs; [
    ripgrep fd bat fzf jq rclone restic pkgs.unstable.zstd git glab neovim ghostty tmux
    awscli2 snowflake-cli babashka clojure leiningen ruff pyright tree-sitter
    xclip wl-clipboard pass gnupg
    pkgs.unstable.nodejs_24 python315
    (lib.setPrio 6 python314) (lib.setPrio 7 python313)
    (lib.setPrio 8 python312) (lib.setPrio 9 python311)
    keyringWithGar uv pixi bun deno pnpm
    brave libreoffice inkscape
    gh go-task glow lazygit gitu mdbook pandoc pkgs.unstable.harper clj-kondo clojure-lsp
    kubectl kubernetes-helm k9s argo-workflows terraform terraform-docs google-cloud-sdk crane pkgs.unstable.gcx openshell pre-commit pkgs.unstable.prek
    ffmpeg graphviz imagemagick qpdf sqlite ncdu parallel datamash tree fx jetbrains-mono
    bubblewrap gnupatch curl xdg-utils socat yt-dlp gitleaks semgrep trivy
    mysql84
  ];

  fonts.fontconfig.enable = true;

  home.file = {
    ".bashrc".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/bashrc";
    ".gitconfig".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/gitconfig";
    ".inputrc".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/inputrc";
    ".tmux.conf".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/tmux.conf";
    ".vimrc".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/vimrc";
    ".config/pip/pip.conf".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/pip.conf";
    ".config/msmtp/config".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/msmtprc";
    ".config/nvim/init.lua".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/config/nvim/init.lua";
    ".config/nvim/nvim-pack-lock.json".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/config/nvim/nvim-pack-lock.json";
    # Ubuntu's /run/opengl-driver bridge follows this ABI-matching Mesa link.
    ".local/state/nix-opengl-driver".source = pkgs.unstable.mesa;
    ".config/herdr/config.toml".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/config/herdr/config.toml";
    ".config/home-manager".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}";
    ".config/nix/nix.conf".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/config/nix/nix.conf";
    ".datomic/dev-local.edn".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/datomic/dev-local.edn";
    ".lein/profiles.clj".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/lein/profiles.clj";
    ".tmux".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/tmux";
    ".w3m".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/w3m";
  };

  home.sessionVariables = {
    SSL_CERT_FILE = "/etc/ssl/certs/ca-certificates.crt";
    REQUESTS_CA_BUNDLE = "/etc/ssl/certs/ca-certificates.crt";
    CURL_CA_BUNDLE = "/etc/ssl/certs/ca-certificates.crt";
    NODE_EXTRA_CA_CERTS = "/etc/ssl/certs/ca-certificates.crt";
    GIT_SSL_CAINFO = "/etc/ssl/certs/ca-certificates.crt";
  };

  systemd.user.services.dotfiles-daily-backup = {
    Unit = {
      Description = "Daily dotfiles snapshot backup and browsable sync";
      Wants = [ "network-online.target" ];
      After = [ "network-online.target" ];
      # ExecStartPost invokes home-manager switch via system-update; prevent
      # sd-switch from stopping this oneshot unit while it is still activating.
      X-SwitchMethod = "keep-old";
    };
    Service = {
      Type = "oneshot";
      ExecStart = "/home/bchapman/.dotfiles/bin/daily-backup run";
      ExecStartPost = "/home/bchapman/.dotfiles/bin/nightly-maintenance";
      # User services do not read bashrc or Home Manager's shell session script.
      Environment = lib.mapAttrsToList (name: value: "${name}=${value}")
        (config.home.sessionVariables // {
          PATH = "${lib.makeBinPath config.home.packages}:/usr/bin:/bin";
        });
      UMask = "0077";
    };
  };

  systemd.user.timers.dotfiles-daily-backup = {
    Unit.Description = "Run the hybrid backup and nightly maintenance at 10pm Eastern";
    Timer = {
      OnCalendar = "*-*-* 22:00:00 America/New_York";
      Persistent = true;
      Unit = "dotfiles-daily-backup.service";
    };
    Install.WantedBy = [ "timers.target" ];
  };

  systemd.user.services.openshell-gateway = {
    Unit = {
      Description = "OpenShell Gateway";
      Documentation = "https://github.com/NVIDIA/OpenShell";
      After = [ "default.target" ];
    };
    Service = {
      Type = "simple";
      StateDirectory = "openshell/gateway";
      Environment = [
        "OPENSHELL_LOCAL_TLS_DIR=%h/.local/state/openshell/tls"
        "PATH=${openshell}/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"
        "SSL_CERT_FILE=/etc/ssl/certs/ca-certificates.crt"
      ];
      EnvironmentFile = "-%E/openshell/gateway.env";
      ExecStartPre = [
        "${openshell}/bin/openshell-gateway config preflight"
        "${openshell}/bin/openshell-gateway generate-certs --output-dir \${OPENSHELL_LOCAL_TLS_DIR} --server-san host.openshell.internal"
      ];
      ExecStart = "${openshell}/bin/openshell-gateway";
      Restart = "on-failure";
      RestartSec = "5s";
      PrivateTmp = true;
      UMask = "0077";
    };
    Install.WantedBy = [ "default.target" ];
  };
}
