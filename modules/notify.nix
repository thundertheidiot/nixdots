{
  config,
  lib,
  mlib,
  ...
}:
let
  inherit (lib) mkIf;
  inherit (mlib) mkEnOpt;

  cfg = config.meow.notify.enable;
  secret = "notify_${config.networking.hostName}";
in
{
  options = {
    meow.notify.enable = mkEnOpt "Matrix messages from albedo through meowbot";
  };

  config = mkIf cfg {
    sops.secrets.${secret} = {
      sopsFile = ../sops/notify + "/${config.networking.hostName}";
      format = "binary";
    };

    sops.templates."albedo.env" = {
      content = "MEOWBOT_NOTIFY_TOKEN=${config.sops.placeholder.${secret}}";
      owner = config.meow.user;
    };

    home-manager.sharedModules = [
      {
        services.albedo.settings.extensions.mcp.servers.meow = {
          type = "http";
          url = "https://${config.meow.dns.names.meowbot}/mcp";
          bearerTokenEnvVar = "MEOWBOT_NOTIFY_TOKEN";
        };

        systemd.user.services.albedo.Service.EnvironmentFile = config.sops.templates."albedo.env".path;
      }
    ];
  };
}
