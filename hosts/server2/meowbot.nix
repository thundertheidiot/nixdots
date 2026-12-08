{
  config,
  inputs,
  ...
}:
let
  inherit (config.vpnNamespaces.airvpn) namespaceAddress;
  creds = "/run/credentials/meowbot.service";
  arr = name: port: {
    url = "http://${namespaceAddress}:${toString port}";
    header_files."X-Api-Key" = "${creds}/${name}";
  };
in
{
  imports = [ inputs.meowbot.nixosModules.default ];

  config = {
    meow.impermanence.directories = [
      {
        path = "/var/lib/private/meowbot";
        permissions = "0700";
      }
    ];

    services.meowbot = {
      enable = true;
      accessTokenFile = config.sops.secrets.meowbot_token.path;

      settings = {
        matrix = {
          homeserver = "https://meowcloud.net";
          user = "meowbot";
          device_name = "meowbot";
        };

        bot = {
          prefixes = [
            "!"
            "/"
          ];
          allowed_users = [ ":meowcloud.net" ];
          admins = [ "@thunder:meowcloud.net" ];
          autojoin = true;
          advertise_commands = true;
        };

        services = {
          metube.url = "http://127.0.0.1:8081";
          radarr = arr "radarr" 7878;
          sonarr = arr "sonarr" 8989;
          prowlarr = arr "prowlarr" 9696;
          # bridge address is in qbit's auth whitelist
          qbittorrent.url = "http://${namespaceAddress}:8080";
          navidrome.url = "http://127.0.0.1:4533";
        };

        plugins = {
          metube.audio_format = "mp3";
          radarr = {
            minimum_availability = "released";
            web_url = "https://radarr.nya.meowcloud.net";
          };
          sonarr.web_url = "https://sonarr.nya.meowcloud.net";
          music.api_key_file = "${creds}/navidrome";
        };
      };
    };

    systemd.services.meowbot = {
      after = [
        "airvpn.service"
        "metube.service"
      ];
      serviceConfig.LoadCredential =
        (map (n: "${n}:/run/media-stack/secrets/${n}-api-key") [
          "radarr"
          "sonarr"
          "prowlarr"
        ])
        ++ [
          "navidrome:${config.sops.secrets.meowbot_navidrome_token.path}"
        ];
    };
  };
}
