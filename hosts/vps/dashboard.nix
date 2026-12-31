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
