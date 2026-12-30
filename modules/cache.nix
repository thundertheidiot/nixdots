{
  config,
  lib,
  mlib,
  ...
}:
let
  inherit (mlib) mkEnOpt mkOpt;
  inherit (lib) mkIf;
  inherit (lib.types) str;

  cfg = config.meow.cache;
in
{
  options.meow.cache = {
    enable = mkEnOpt "Use the binary cache on server2";
    publicKey = mkOpt str "cache.nya.meowcloud.net-1:y3tP0hCGtfwD+dpB3dsK5qqvawBDKlpPTwswj4T18XM=" { };
  };

  config = mkIf cfg.enable {
    nix.settings = {
      substituters = [ "https://${config.meow.dns.names.cache}" ];
      trusted-public-keys = [ cfg.publicKey ];
      connect-timeout = 5;
      fallback = true;
    };
  };
}
