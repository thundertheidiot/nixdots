{
  config,
  infra,
  lib,
  mlib,
  ...
}:
let
  inherit (mlib) mkOpt mkEnOpt;
  inherit (lib)
    concatStringsSep
    head
    mkIf
    optionals
    ;
  inherit (lib.types) str;

  cfg = config.meow.server.ntfy;
  inherit (config.meow.server.services.ntfy) port;
  public = infra.hosts.${config.networking.hostName}.public or { };
in
{
  options.meow.server.ntfy = {
    enable = mkEnOpt "ntfy push server";
    domain = mkOpt str "ntfy.${config.meow.server.mainDomain}" { };
  };

  config = mkIf cfg.enable {
    meow.server.services.ntfy = {
      internal = null;
      port = 2586;
      expose = [ cfg.domain ];
      # subscribers hold websockets and json streams open for a long time
      proxy = target: {
        locations."/" = {
          proxyPass = target;
          proxyWebsockets = true;
          recommendedProxySettings = true;
          extraConfig = ''
            proxy_buffering off;
            proxy_request_buffering off;
            proxy_connect_timeout 3m;
            proxy_send_timeout 3m;
            proxy_read_timeout 3m;
            client_max_body_size 20M;

            access_log off;
          '';
        };
      };
    };

    meow.impermanence.directories = [
      {
        path = "/var/lib/private/ntfy-sh";
        permissions = "0700";
      }
    ];

    services.ntfy-sh = {
      enable = true;
      settings = {
        base-url = "https://${head config.meow.server.services.ntfy.expose}";
        listen-http = "127.0.0.1:${toString port}";
        behind-proxy = true;

        # anonymous unifiedpush, the up<random> topic names are the secret
        auth-default-access = "read-write";
        enable-signup = false;
        enable-login = false;

        # pushes for unifiedpush topics count against the phone that subscribed
        visitor-subscriber-rate-limiting = true;
        # the matrix server pushes for everyone from this host
        visitor-request-limit-exempt-hosts = concatStringsSep "," (
          [
            "127.0.0.1"
            "::1"
          ]
          ++ optionals (public ? v4) [ public.v4 ]
          ++ optionals (public ? v6) [ public.v6 ]
        );

        # lets the ios ntfy app get instant delivery through ntfy.sh's apns relay
        upstream-base-url = "https://ntfy.sh";
      };
    };
  };
}
