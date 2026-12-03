{
  config,
  mlib,
  lib,
  ...
}:
let
  inherit (mlib) mkEnOpt;
  inherit (lib) mkIf;

  cfg = config.meow.server;
in
{
  options.meow.server.publicSSH = mkEnOpt "Public facing ssh server";

  config = mkIf cfg.publicSSH {
    services.openssh = {
      ports = [ 69 ];
      openFirewall = false;
    };

    # wg0 isn't trusted on the hub
    networking.firewall.interfaces.wg0.allowedTCPPorts = config.services.openssh.ports;

    services.endlessh-go = {
      enable = true;
      port = 22;
      listenAddress = "[::]";
      openFirewall = true;
    };
  };
}
