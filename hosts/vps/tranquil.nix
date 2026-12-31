{ config, ... }:
let
  inherit (config.meow.server.services.tranquil) port;
  handleDomain = "meowcloud.net";
  domain = "pds.${handleDomain}";
  handleCert = "handles.${handleDomain}";
  pds = config.services.tranquil-pds;
in
{
  config = {
    meow.server.services.tranquil = {
      internal = null;
      port = 3010;
      expose = [ domain ];
      proxy = target: {
        locations."/" = {
          proxyPass = target;
          proxyWebsockets = true;
          recommendedProxySettings = true;
          extraConfig = ''
            proxy_buffering off;
            proxy_request_buffering off;
            proxy_send_timeout 1h;
            proxy_read_timeout 1h;
            client_max_body_size 100M;
          '';
        };
        locations."~* ^/metrics(/|$)".return = "404";
      };
    };

    meow.server.dnsCertificates = [ handleCert ];
    security.acme.certs.${handleCert}.domain = "*.${handleDomain}";

    # exact names win over the wildcard
    services.nginx.virtualHosts."*.${handleDomain}" = {
      forceSSL = true;
      useACMEHost = handleCert;
      locations."/".return = "404";
      locations."= /.well-known/atproto-did" = {
        proxyPass = "http://127.0.0.1:${toString port}";
        recommendedProxySettings = true;
      };
    };

    meow.server.gatus = [
      {
        name = "Tranquil (PDS)";
        group = "VPS";
        url = "http://127.0.0.1:${toString port}/xrpc/_health";
        interval = "30s";
        conditions = [ "[STATUS] == 200" ];
      }
    ];

    meow.impermanence.directories = [
      {
        path = pds.dataDir;
        inherit (pds) user group;
        permissions = "0750";
      }
    ];

    services.tranquil-pds = {
      enable = true;
      database.createLocally = true;
      environmentFiles = [ config.sops.secrets.tranquil_env.path ];

      settings = {
        server = {
          inherit port;
          hostname = domain;
          user_handle_domains = [ handleDomain ];
          max_blob_size = 100 * 1024 * 1024;
          invite_code_required = true;
          enable_caddy_on_demand_tls = false;
        };

        # upstream defaults to 100, all that postgres allows
        database = {
          max_connections = 10;
          min_connections = 1;
        };
        cache.ripple.cache_max_mb = 64;

        email = {
          from_address = "pds@meowcloud.net";
          smarthost = {
            host = "127.0.0.1";
            port = 25;
            tls = "none";
          };
        };
      };
    };

    systemd.services.tranquil-pds.serviceConfig = {
      MemoryMax = "768M";
      # tmpfiles can run before the persistence mount
      StateDirectory = [
        "tranquil-pds/blobs"
        "tranquil-pds/store"
      ];
      StateDirectoryMode = "0750";
    };
  };
}
