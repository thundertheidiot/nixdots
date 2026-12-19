{
  config,
  mlib,
  lib,
  ...
}:
let
  inherit (mlib) mkOpt;
  inherit (lib) head mkForce mkIf;
  inherit (lib.types) listOf str;
in
{
  options.meow.server = {
    domains = mkOpt (listOf str) [ ] { };
    mainDomain = mkOpt str (head config.meow.server.domains) { };
  };

  imports = [
    ./acme.nix
    ./coturn.nix
    ./forgejo.nix
    ./matrix
    ./mumble.nix
    ./ntfy.nix
    ./prosody
    ./radio.nix
    ./services.nix
    ./ssh.nix
    ./vaultwarden.nix
    ./vhosts
    ./webserver.nix
  ];

  config = {
    nix.registry = mkIf (!config.meow.workstation.enable) (mkForce { });

    meow.impermanence.directories = mkIf config.services.postgresql.enable [
      {
        path = "/var/lib/postgresql";
        user = "postgres";
        group = "postgres";
        permissions = "0700";
      }
    ];
  };
}
