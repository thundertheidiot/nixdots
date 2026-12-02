{
  config,
  lib,
  mlib,
  ...
}:
let
  inherit (mlib) mkOpt;
  inherit (lib) optional;
  inherit (lib.types) listOf attrs;
in
{
  options = {
    meow.server.gatus = mkOpt (listOf attrs) [ ] { };
  };

  config = {
    meow.server.services.gatus = {
      internal = null;
      port = 8081;
      expose = [ "meowcloud.net" ];
    };

    meow.impermanence.directories = [
      {
        path = "/var/lib/private/gatus";
        permissions = "0700";
      }
    ];

    services.gatus = {
      enable = true;
      settings = {
        web.port = config.meow.server.services.gatus.port;

        storage = {
          type = "sqlite";
          path = "/var/lib/gatus/data.db";
        };

        ui = {
          header = "MeowCloud";
          title = "Health Dashboard";
          description = "Status page for MeowCloud services, powered by Gatus";
          dashboard-subheading = "Real-time service status";
        };

        endpoints = [
          {
            name = "VaultWarden";
            group = "VPS";
            url = "http://127.0.0.1:${toString config.services.vaultwarden.config.ROCKET_PORT}/alive";
            interval = "30s";
            conditions = [
              "[STATUS] == 200"
            ];
          }
          {
            name = "Prosody (XMPP)";
            group = "VPS";
            url = "http://127.0.0.1:5280/health";
            interval = "30s";
            conditions = [
              "[STATUS] == 200"
            ];
          }
          {
            name = "Continuwuity (Matrix)";
            group = "VPS";
            url = "http://127.0.0.1:8008/_continuwuity/server_version";
            interval = "30s";
            conditions = [
              "[STATUS] == 200"
            ];
          }
        ]
        ++ optional config.services.ntfy-sh.enable {
          name = "ntfy (push)";
          group = "VPS";
          url = "http://${config.services.ntfy-sh.settings.listen-http}/v1/health";
          interval = "30s";
          conditions = [
            "[STATUS] == 200"
            "[BODY].healthy == true"
          ];
        }
        ++ config.meow.server.gatus;
      };
    };
  };
}
