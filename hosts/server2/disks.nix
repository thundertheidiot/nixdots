{
  config,
  infra,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib)
    attrNames
    concatStringsSep
    genAttrs
    getExe
    mapAttrs
    mapAttrsToList
    mkMerge
    ;

  drives = mapAttrs (_: disk: disk.device) config.disko.devices.disk // {
    "2tb" = "/dev/disk/by-id/ata-ST2000DM008-2FR102_ZFL3HRAQ";
  };
  devices = map (name: "/dev/${name}") (attrNames drives);

  notify = pkgs.writeShellApplication {
    name = "notify-matrix";
    runtimeInputs = [ pkgs.curl ];
    text = ''
      curl -sS --fail-with-body --max-time 30 --retry 5 --retry-connrefused \
        -H "Authorization: Bearer $(< ${config.sops.secrets.notify_system.path})" \
        --data-binary "$1" \
        http://127.0.0.1:${toString config.meow.server.services.meowbot.port}/notify
    '';
  };
in
{
  config = mkMerge [
    # sdX changes between boots, these names end up in metrics and alerts
    {
      systemd.services.drive-names = rec {
        script = concatStringsSep "\n" (mapAttrsToList (name: id: "ln -sfn ${id} /dev/${name}") drives);
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
        };
        requiredBy = [
          "smartd.service"
          "prometheus-smartctl-exporter.service"
        ];
        before = requiredBy;
      };
    }
    {
      services.btrfs.autoScrub = {
        enable = true;
        fileSystems = config.fileSystems."/mnt/storage".depends;
      };
    }
    {
      meow.impermanence.directories = [ "/var/lib/smartmontools" ];

      services.smartd = {
        enable = true;
        autodetect = false;
        devices = map (device: { inherit device; }) devices;
        # remember values across restarts
        extraOptions = [ "--savestates=/var/lib/smartmontools/smartd." ];
        notifications.wall.enable = false;
        defaults.monitored =
          let
            warn = pkgs.writeShellScript "smartd-matrix" ''
              exec ${getExe notify} "smartd: $SMARTD_DEVICESTRING: $SMARTD_MESSAGE"
            '';
          in
          # short test on sundays, long on the 15th, warn when reallocated or uncorrectable counts grow
          "-d removable -a -R 5! -R 187! -s (S/../../7/05|L/../15/./05) -m <nomailer> -M exec ${warn} -M diminishing";
      };
    }
    {
      meow.server.monitoring.exporters.smartctl.port = 9633;

      services.prometheus.exporters.smartctl = {
        enable = true;
        listenAddress = infra.hosts.server2.wg;
        inherit (config.meow.server.monitoring.exporters.smartctl) port;
        inherit devices;
        maxInterval = "5m";
      };
      systemd.services.prometheus-smartctl-exporter = {
        wants = [ "wg-quick-wg0.service" ];
        after = [ "wg-quick-wg0.service" ];
      };
    }
    {
      systemd.services = {
        "notify-failure@" = {
          scriptArgs = "%i";
          script = ''
            ${getExe notify} "$1 failed, check \`journalctl -u $1\`"
          '';
          serviceConfig.Type = "oneshot";
        };
      }
      // genAttrs [ "btrbk-vps" "btrfs-scrub@" ] (_: {
        onFailure = [ "notify-failure@%n.service" ];
      });
    }
  ];
}
