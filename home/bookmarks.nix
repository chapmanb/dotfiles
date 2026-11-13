{ config, lib, pkgs, ... }:

let
  linkding = pkgs.unstable.linkding;
  uwsgi = linkding.passthru.uwsgiWithPython;
  store = "${config.home.homeDirectory}/.local/share/linkding";
  static = "${linkding}/${linkding.passthru.python.sitePackages}/bookmarks/static";
  pythonPath = "${linkding.passthru.python.pkgs.makePythonPath linkding.passthru.dependencies}:${linkding}/${linkding.passthru.python.sitePackages}";
  bootstrap = pkgs.runCommand "bookmark-service" { } ''
    install -Dm755 ${../bin/bookmark-service} "$out/bin/bookmark-service"
    install -Dm644 ${../lib/dotfiles_migrate/bookmarks.py} "$out/lib/dotfiles_migrate/bookmarks.py"
    install -Dm644 ${../lib/dotfiles_migrate/__init__.py} "$out/lib/dotfiles_migrate/__init__.py"
  '';
  environment = (lib.filterAttrs (name: _: builtins.elem name [
    "SSL_CERT_FILE" "REQUESTS_CA_BUNDLE" "CURL_CA_BUNDLE"
    "NODE_EXTRA_CA_CERTS" "GIT_SSL_CAINFO"
  ]) config.home.sessionVariables) // {
    DJANGO_SETTINGS_MODULE = "bookmarks.settings.prod";
    _NIXOS_LINKDING_DATA_DIR = store;
    PYTHONPATH = pythonPath;
    LD_SERVER_PORT = "9990";
    LD_DISABLE_BACKGROUND_TASKS = "True";
    LD_DISABLE_URL_VALIDATION = "True";
    LD_REQUEST_TIMEOUT = "300";
    LD_SESSION_COOKIE_AGE = "315360000";
  };
in {
  systemd.user.services.linkding = {
    Unit.Description = "Local metadata-only bookmarks";
    Install.WantedBy = [ "default.target" ];
    Service = {
      Type = "simple";
      Restart = "on-failure";
      UMask = "0077";
      PrivateTmp = true;
      Environment = lib.mapAttrsToList (name: value: "${name}=${value}") environment;
      ExecStartPre = "${pkgs.python3}/bin/python3 ${bootstrap}/bin/bookmark-service bootstrap --store ${store} --linkding ${linkding}/bin/linkding";
      ExecStart = lib.concatStringsSep " " [
        "${uwsgi}/bin/uwsgi"
        "--plugins-dir ${uwsgi}/lib/uwsgi --plugin python3"
        "--module bookmarks.wsgi:application --master --need-app"
        "--http 127.0.0.1:9990 --processes 1 --threads 2 --die-on-term"
        "--buffer-size 8192 --mime-file ${pkgs.mailcap}/etc/mime.types"
        "--static-map /static=${static} --static-map /robots.txt=${static}/robots.txt"
        "--http-timeout 300 --socket-timeout 300 --harakiri 300"
        "--disable-logging --log-4xx --log-5xx"
      ];
    };
  };
}
