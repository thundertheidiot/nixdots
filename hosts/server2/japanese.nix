{
  config,
  inputs,
  infra,
  lib,
  ...
}:
let
  inherit (lib) getExe';
  inherit (config.meow) user;
  inherit (config.sops) placeholder secrets templates;

  port = 8787;
  ankiPort = 27701;
  proxyPort = 4318;
  daemonPort = 4319;
  publicName = "jp.meowcloud.net";
  urls = [
    "https://${publicName}"
    "https://${config.meow.dns.names.japanese}"
  ];
  ankiUrl = "https://${config.meow.dns.names.anki}";
in
{
  imports = [ inputs.japanese-trainer.nixosModules.default ];

  config = {
    meow.server.services.japanese = {
      internal = "jp";
      expose = [ publicName ];
      inherit port;
      proxy = target: {
        locations."/" = {
          proxyPass = target;
          recommendedProxySettings = true;
        };
        locations."= /api/cards/import" = {
          proxyPass = target;
          recommendedProxySettings = true;
          extraConfig = ''
            client_max_body_size 2g;
            proxy_request_buffering off;
          '';
        };
      };
    };

    meow.server.services.anki.port = ankiPort;

    meow.impermanence.directories = [
      {
        path = "/var/lib/private/japanese-trainer";
        permissions = "0700";
      }
      {
        path = "/var/lib/private/anki-sync-server";
        permissions = "0700";
      }
    ];

    services.nginx.virtualHosts.${config.meow.dns.names.anki}.locations."/".extraConfig = ''
      client_max_body_size 100m;
    '';

    services.anki-sync-server = {
      enable = true;
      address = "127.0.0.1";
      port = ankiPort;
      users = [
        {
          username = "thunder";
          passwordFile = secrets.anki_sync_password.path;
        }
      ];
    };

    services.japanese-trainer = {
      enable = true;
      inherit port;
      address = "0.0.0.0";
      publicUrl = urls;
      ankiSyncUrl = ankiUrl;
      apiTokenFile = secrets.japanese_trainer_mcp.path;
      oidc = {
        issuer = "https://${infra.kanidm.nodes.server2.hostname}/oauth2/openid/japanese-trainer";
        clientSecretFile = secrets.japanese_trainer_oidc.path;
        owner = "thunder";
      };
      ai = {
        baseUrl = "http://127.0.0.1:${toString proxyPort}/v1";
        model = "claude/claude-sonnet-5-6";
        apiKeyFile = secrets.albedo_proxy_key.path;
      };
      albedo = {
        url = "http://127.0.0.1:${toString daemonPort}";
        tokenFile = secrets.albedo_daemon_token.path;
      };
      voicevox.enable = true;
    };

    services.kanidm.provision.systems.oauth2.japanese-trainer = {
      displayName = "Japanese trainer";
      originUrl = map (url: "${url}/auth/callback") urls;
      originLanding = "https://${publicName}/";
      basicSecretFile = secrets.japanese_trainer_oidc.path;
      preferShortUsername = true;
      scopeMaps.users = [
        "openid"
        "profile"
      ];
    };

    sops.templates."albedo.env" = {
      content = ''
        JAPANESE_TRAINER_TOKEN=${placeholder.japanese_trainer_mcp}
        ALBEDO_TOKEN=${placeholder.albedo_daemon_token}
      '';
      owner = user;
    };

    home-manager.sharedModules = [
      ({ config, ... }: {
        services.albedo.settings.extensions.enabled.proxy = true;

        mHome.ai.anki-mcp.enable = false;

        home.file.".albedo/proxy-key".source =
          config.lib.file.mkOutOfStoreSymlink secrets.albedo_proxy_key.path;

        systemd.user.services.albedo-proxy = {
          Unit = {
            Description = "albedo openai compatible proxy";
            After = [ "albedo.service" ];
            Requires = [ "albedo.service" ];
            StartLimitIntervalSec = 0;
          };

          Service = {
            ExecStart = "${getExe' config.programs.albedo.package "albedo"} proxy --foreground --quiet --port ${toString proxyPort}";
            StandardOutput = "null";
            Restart = "always";
            RestartSec = 5;
          };

          Install.WantedBy = [ "default.target" ];
        };

        programs.mcp.servers.japanese-trainer = {
          url = "http://127.0.0.1:${toString port}/mcp";
          headers.Authorization = "Bearer {env:JAPANESE_TRAINER_TOKEN}";
        };

        systemd.user.services.albedo.Service = {
          Environment = [ "ALBEDO_PORT=${toString daemonPort}" ];
          EnvironmentFile = templates."albedo.env".path;
        };
      })
    ];
  };
}
