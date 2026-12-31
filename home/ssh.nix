{
  config,
  inputs,
  mlib,
  lib,
  ...
}:
let
  inherit (mlib) mkEnOptTrue;
  inherit (lib) mapAttrs mkIf;
  inherit (inputs.self.infra) dns hosts;

  cfg = config.mHome.ssh;
in
{
  options = {
    mHome.ssh.enable = mkEnOptTrue "Configure the ssh client.";
  };

  config = mkIf cfg.enable {
    programs.ssh = {
      enable = true;
      enableDefaultConfig = false;

      # untracked, first match wins so this overrides everything below
      includes = [ "~/.ssh/config.local" ];

      settings =
        mapAttrs (name: host: {
          # the name resolves to lan or wg depending on where we are
          HostName = if host ? lan then "${name}.${dns.devices}.${dns.internal}" else host.wg;
          User = host.ssh.user or config.home.username;
          Port = host.ssh.port or 22;
        }) hosts
        // {
          "github.com".IdentityFile = "~/.ssh/id_ed25519";

          "*" = {
            IdentityFile = "~/.ssh/id_mldsa44_ed25519";
            ControlMaster = "auto";
            ControlPath = "~/.ssh/master-%r@%h:%p";
            ControlPersist = 600;
            ServerAliveInterval = 30;
            ServerAliveCountMax = 3;
          };
        };
    };
  };
}
