{ config, ... }:
let
  inherit (config.meow) user;

  port = 4317;
  url = "https://${config.meow.dns.names.albedo}";
in
{
  config = {
    meow.server.services.albedo.protect = [ "admins" ];

    services.nginx.virtualHosts.${config.meow.dns.names.albedo}.locations."/" = {
      proxyPass = "http://127.0.0.1:${toString port}";
      recommendedProxySettings = true;
      proxyWebsockets = true;
      extraConfig = ''
        proxy_buffering off;
        proxy_read_timeout 3600s;
        proxy_send_timeout 3600s;
        client_max_body_size 100m;
      '';
    };

    # no wheel, albedo runs commands as this user
    users.users.${user} = {
      isNormalUser = true;
      linger = true;
    };

    meow = {
      user = "ella";
      home.enable = true;
      ssh.key = true;

      # for the web mcp
      searx.enable = true;

      notify.enable = true;
    };

    home-manager.sharedModules = [
      {
        home.stateVersion = "26.11";

        mHome.desktop.common.media.enable = false;
        mHome.themeQt = false;
        mHome.themeGtk = false;

        mHome.tangled.enable = true;

        mHome.ai = {
          enable = true;
          claude-code.enable = false;
          ghidra-mcp.enable = false;
          playwright-mcp.enable = false;

          albedo = {
            enable = true;
            webFlags = [
              "--bind-url"
              "http://127.0.0.1:${toString port}"
              "--public-url"
              url
            ];
          };
        };
      }
    ];
  };
}
