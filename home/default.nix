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
  # Prebuilt manylinux wheels expect C++/zlib/X11/GL shared libraries that Nix's
  # dynamic linker does not search in /usr/lib; embed GC-rooted DT_RPATH and
  # DT_NEEDED entries on the interpreter ELF so dlopen resolves them without
  # leaking LD_LIBRARY_PATH into child processes.
  manylinuxLibraryPath = lib.makeLibraryPath (with pkgs; [
    stdenv.cc.cc zlib bzip2 xz openssl expat libffi libuuid glib
    libGL libx11 libxext libxrender libice libsm
  ]);
  wrapManylinuxPython = python: pkgs.symlinkJoin {
    name = "${python.pname}-${python.version}-manylinux";
    paths = [ python ];
    nativeBuildInputs = [ pkgs.patchelf ];
    postBuild = ''
      interp="$out/bin/python${python.pythonVersion}"
      rm "$interp" "$out/bin/python" "$out/bin/python3"
      cp "${python}/bin/python${python.pythonVersion}" "$interp"
      chmod 0755 "$interp"
      existingRpath="$(patchelf --print-rpath "$interp")"
      patchelf \
        --add-needed libstdc++.so.6 \
        --add-needed libz.so.1 \
        --force-rpath \
        --set-rpath "${manylinuxLibraryPath}:$existingRpath" \
        "$interp"
      ln -s "python${python.pythonVersion}" "$out/bin/python"
      ln -s "python${python.pythonVersion}" "$out/bin/python3"
    '';
    passthru = python.passthru // { inherit (python) pythonVersion version pname; };
    meta = python.meta;
  };
  python315 = wrapManylinuxPython pkgs.python315;
  python314 = wrapManylinuxPython pkgs.python314;
  python313 = wrapManylinuxPython pkgs.python313;
  python312 = wrapManylinuxPython pkgs.python312;
  python311 = wrapManylinuxPython pkgs.python311;
  # uv.toml sets python-preference = "system" so --managed-python can override it.
  # The wrapper puts Python 3.14 ahead of 3.15 on PATH so projects without
  # .python-version can use prebuilt wheels instead of building from source.
  uv = pkgs.symlinkJoin {
    name = "uv-${pkgs.uv.version}-nix-python";
    paths = [ pkgs.uv ];
    nativeBuildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      mkdir -p "$out/libexec/uv-python"
      ln -s "${config.home.profileDirectory}/bin/python3.14" "$out/libexec/uv-python/python3"
      ln -s "${config.home.profileDirectory}/bin/python3.14" "$out/libexec/uv-python/python"
      for tool in uv uvx; do
        rm "$out/bin/$tool"
        makeWrapper "${pkgs.uv}/bin/$tool" "$out/bin/$tool" \
          --prefix PATH : "${config.home.profileDirectory}/libexec/uv-python:${python314}/bin"
      done
    '';
  };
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
  imports = [ ./bookmarks.nix ./vault.nix ];

  home.username = "bchapman";
  home.homeDirectory = "/home/bchapman";
  home.stateVersion = "24.11";
  programs.home-manager.enable = true;

  # Nix owns tools and base runtimes; project environments and agents stay mutable.
  home.packages = with pkgs; [
    ripgrep fd bat fzf jq gnutar rclone restic pkgs.unstable.zstd git glab neovim ghostty tmux
    awscli2 snowflake-cli babashka clojure leiningen ruff pyright tree-sitter
    xclip wl-clipboard pass gnupg libnotify
    pkgs.unstable.nodejs_24 python315
    (lib.setPrio 6 python314) (lib.setPrio 7 python313)
    (lib.setPrio 8 python312) (lib.setPrio 9 python311)
    keyringWithGar uv pixi bun deno pnpm
    brave libreoffice inkscape
    gh go-task glow pkgs.unstable.mdfried lazygit gitu mdbook pandoc pkgs.unstable.harper clj-kondo clojure-lsp
    kubectl kubernetes-helm k9s kind argo-workflows terraform terraform-docs google-cloud-sdk crane pkgs.unstable.gcx openshell pre-commit pkgs.unstable.prek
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
    ".config/uv/uv.toml".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/config/uv/uv.toml";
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
    GINKGO_SKILLS_WAREHOUSE_NO_INSTALL_UV = "1";
    AGENT_SKILLS_API = "https://catalyst-skills.prod.ginkgo.zone";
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

  systemd.user.services.todo-track-poll =
    let
      localBin = "${config.home.homeDirectory}/.local/bin";
      todoTrack = "${localBin}/todo-track";
    in {
      Unit = {
        Description = "Poll GitLab merge requests with todo-track";
        Wants = [ "network-online.target" ];
        After = [ "network-online.target" ];
        ConditionFileIsExecutable = todoTrack;
        X-SwitchMethod = "keep-old";
      };
      Service = {
        Type = "oneshot";
        ExecStart = "${todoTrack} poll";
        Environment = lib.mapAttrsToList (name: value: "${name}=${value}")
          (config.home.sessionVariables // {
            PATH = "${localBin}:${lib.makeBinPath config.home.packages}:/usr/bin:/bin";
          });
        TimeoutStartSec = "2m";
        UMask = "0077";
      };
    };

  systemd.user.timers.todo-track-poll = {
    Unit.Description = "Schedule GitLab merge request polling";
    Timer = {
      OnBootSec = "1m";
      OnUnitActiveSec = "3m";
      AccuracySec = "15s";
      Unit = "todo-track-poll.service";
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
