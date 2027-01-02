{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) getExe;

  port = 5000;
in
{
  config = {
    meow.server.services.cache = { inherit port; };

    sops.secrets.harmonia_key.restartUnits = [ "harmonia.service" ];

    services.harmonia.cache = {
      enable = true;
      signKeyPaths = [ config.sops.secrets.harmonia_key.path ];
      settings.bind = "127.0.0.1:${toString port}";
    };

    nix.settings = {
      secret-key-files = [ config.sops.secrets.harmonia_key.path ];
      min-free = 20 * 1024 * 1024 * 1024;
      max-free = 40 * 1024 * 1024 * 1024;
    };

    # ci uploads have no gc roots of their own
    systemd.services.ci-roots = {
      wantedBy = [ "nh-clean.service" ];
      before = [ "nh-clean.service" ];
      path = [ config.nix.package ];
      serviceConfig.Type = "oneshot";
      script = ''
        shopt -s nullglob
        roots=/nix/var/nix/gcroots/ci
        rm -rf "$roots"
        mkdir -p "$roots"
        for host in server2 vps; do
          systems=()
          for path in /nix/store/*-nixos-system-"$host"-*; do
            [[ "$path" == *.drv ]] || systems+=("$path")
          done
          (( ''${#systems[@]} )) || continue
          nix path-info --json --json-format 1 "''${systems[@]}" \
            | ${getExe pkgs.jq} -r 'to_entries | sort_by(-.value.registrationTime)[:2][].key' \
            | while read -r path; do ln -s "$path" "$roots/"; done
        done
      '';
    };
  };
}
