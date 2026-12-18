{ config, ... }:
let
  inherit (config.meow.dns) names;

  port = 5066;
  dataDir = "${config.meow.impermanence.persist}/kavita";
  booksDir = "${config.meow.impermanence.persist}/books";
in
{
  config = {
    meow.server.services.kavita.internal = "books";

    services.nginx.virtualHosts.${names.kavita} = {
      locations."/" = {
        proxyPass = "http://127.0.0.1:${toString port}";
        recommendedProxySettings = true;
        proxyWebsockets = true;
      };
    };

    sops.secrets.kavita_token_key.restartUnits = [ "kavita.service" ];

    services.kavita = {
      enable = true;
      inherit dataDir;
      settings = {
        Port = port;
        IpAddresses = "127.0.0.1";
      };
      credentials.token_key = config.sops.secrets.kavita_token_key.path;
    };

    systemd.tmpfiles.rules = [
      "d ${booksDir} 0750 kavita kavita -"
    ];

    systemd.services.kavita = {
      unitConfig.RequiresMountsFor = [
        dataDir
        booksDir
      ];
      serviceConfig = {
        NoNewPrivileges = true;
        CapabilityBoundingSet = "";
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectKernelLogs = true;
        ProtectControlGroups = true;
        RestrictSUIDSGID = true;
        RestrictRealtime = true;
        LockPersonality = true;
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_INET"
          "AF_INET6"
        ];
        ReadWritePaths = [
          dataDir
          booksDir
        ];
      };
    };
  };
}
