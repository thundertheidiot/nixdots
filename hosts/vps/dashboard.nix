{
  config,
  inputs,
  lib,
  ...
}:
let
  inherit (lib) head optionalAttrs;

  inherit (config.meow.dns) names;
  inherit (config.meow.server.cluster) services;
  port = 8090;
  prometheus = "http://127.0.0.1:${toString config.services.prometheus.port}";
  server2 = ''host="server2",job="node"'';

  # internal address first, public one as a secondary link when both exist
  link =
    name: title: icon:
    let
      service = services.${name};
      public = "https://${head service.expose}";
    in
    {
      inherit title icon;
      url = if service.internal != null then "https://${names.${name}}" else public;
    }
    // optionalAttrs (service.internal != null && service.expose != [ ]) {
      secondary = {
        title = "public";
        url = public;
      };
    };
in
{
  imports = [ inputs.dashboard.nixosModules.default ];

  config = {
    meow.server.services.dashboard.access = "wg";

    services.nginx.virtualHosts.${names.dashboard}.locations."/".proxyPass =
      "http://127.0.0.1:${toString port}";

    services.dashboard = {
      enable = true;
      environmentFile = config.sops.secrets.dashboard_env.path;
      settings = {
        server = { inherit port; };
        location = "\${DASHBOARD_LOCATION}";
        columns = [
          {
            size = "small";
            widgets = [
              { type = "calendar"; }
              {
                type = "server-stats";
                title = "vps";
                # / is a tmpfs
                disks = [ "/nix" ];
              }
              {
                type = "prometheus";
                title = "server2";
                url = prometheus;
                rows = [
                  {
                    title = "CPU";
                    query = ''100 * (1 - avg(rate(node_cpu_seconds_total{${server2},mode="idle"}[5m])))'';
                    unit = "percent";
                  }
                  {
                    title = "RAM";
                    query = "100 * (1 - node_memory_MemAvailable_bytes{${server2}} / node_memory_MemTotal_bytes{${server2}})";
                    unit = "percent";
                  }
                  {
                    title = "{disk}";
                    query =
                      let
                        disks = ''{${server2},mountpoint=~"/mnt/[^/]+"}'';
                      in
                      ''sort(label_replace(100 * (1 - node_filesystem_avail_bytes${disks} / node_filesystem_size_bytes${disks}), "disk", "$1", "mountpoint", "/mnt/(.*)"))'';
                    unit = "percent";
                  }
                  {
                    title = "CPU temperature";
                    query = ''max(node_thermal_zone_temp{${server2},type="x86_pkg_temp"})'';
                    unit = "celsius";
                  }
                  {
                    title = "Hottest drive";
                    query = ''max(smartctl_device_temperature{host="server2",temperature_type="current"})'';
                    unit = "celsius";
                  }
                  {
                    title = "Uptime";
                    query = "time() - node_boot_time_seconds{${server2}}";
                    unit = "seconds";
                  }
                ];
              }
            ];
          }
          {
            size = "full";
            widgets = [
              {
                type = "search";
                autofocus = true;
              }
              {
                # not shown when there's nothing wrong
                type = "prometheus";
                title = "Needs attention";
                title-url = "https://${names.grafana}";
                url = prometheus;
                problems = true;
                rows = map (row: row // { unit = "none"; }) [
                  {
                    title = "{name} failed on {host}";
                    query = ''node_systemd_unit_state{job="node",state="failed"} == 1'';
                  }
                  {
                    title = "comin {step} failed on {host}";
                    query = ''label_replace({__name__=~"comin_last_.*_failed"}, "step", "$1", "__name__", "comin_last_(.*)_failed") > 0'';
                  }
                  {
                    title = "comin is suspended on {host}";
                    query = "comin_is_suspended > 0";
                  }
                  {
                    title = "{host} needs a reboot";
                    query = "comin_need_to_reboot > 0";
                  }
                  {
                    title = "SMART is failing on {device}";
                    query = "smartctl_device_smart_status == 0";
                  }
                  {
                    title = "{device} has new bad sectors or read errors";
                    query = ''sum by (device) (delta(smartctl_device_attribute{attribute_id=~"5|187|197|198",attribute_value_type="raw"}[7d])) > 0'';
                  }
                  {
                    title = "btrfs {type} errors on {device}";
                    query = "node_btrfs_device_errors_total > 0";
                  }
                  {
                    title = "VPS backup hasn't run in a day";
                    query = ''time() - node_systemd_timer_last_trigger_seconds{name="btrbk-vps.timer"} > 26 * 3600'';
                  }
                  {
                    title = "Indexer {indexer} is unavailable";
                    query = "prowlarr_indexer_unavailable > 0";
                  }
                  {
                    title = "No metrics from {job} at {instance}";
                    query = "up == 0";
                  }
                ];
              }
              {
                type = "bookmarks";
                groups = [
                  {
                    title = "Media";
                    links = [
                      (link "jellyfin" "Jellyfin" "di:jellyfin")
                      (link "navidrome" "Navidrome" "di:navidrome")
                      (link "freshrss" "FreshRSS" "di:freshrss")
                      (link "kavita" "Kavita" "di:kavita")
                    ];
                  }
                  {
                    title = "Downloads";
                    links = [
                      (link "radarr" "Radarr" "di:radarr")
                      (link "sonarr" "Sonarr" "di:sonarr")
                      (link "bazarr" "Bazarr" "di:bazarr")
                      (link "prowlarr" "Prowlarr" "di:prowlarr")
                      (link "qbittorrent" "qBittorrent" "di:qbittorrent")
                      (link "slskd" "Soulseek" "di:slskd")
                      (link "soulbeet" "Soulbeet" "mdi:music-box-multiple")
                      (link "metube" "MeTube" "di:metube")
                    ];
                  }
                  {
                    title = "Services";
                    links = [
                      {
                        title = "Mail";
                        url = "https://${config.mailserver.fqdn}";
                        icon = "mdi:email";
                      }
                      (link "albedo" "Albedo" "mdi:creation")
                      (link "japanese" "Japanese trainer" "mdi:ideogram-cjk")
                      (link "forgejo" "Forgejo" "di:forgejo")
                      (link "homeassistant" "Home Assistant" "di:home-assistant")
                      (link "syncthing" "Syncthing" "di:syncthing")
                      (link "grafana" "Grafana" "di:grafana")
                      (link "vaultwarden" "Vaultwarden" "di:vaultwarden")
                      (link "gatus" "Gatus" "di:gatus")
                    ];
                  }
                ];
              }
            ];
          }
          {
            size = "small";
            widgets = [
              { type = "weather"; }
              {
                type = "gatus";
                title-url = "https://${head services.gatus.expose}";
                url = "http://127.0.0.1:${toString services.gatus.port}";
              }
            ];
          }
        ];
      };
    };
  };
}
