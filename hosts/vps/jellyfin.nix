{
  config,
  lib,
  infra,
  ...
}:
let
  inherit (config.meow.server.cluster.services) jellyfin;
  inherit (lib) genAttrs;
in
{
  config = {
    meow.server.gatus = [
      {
        name = "Jellyfin";
        group = "home";
        url = "http://${infra.hosts.${jellyfin.host}.wg}:${toString jellyfin.port}";
        interval = "30s";
        conditions = [
          "[STATUS] == 200"
        ];
      }
    ];

    security.acme.certs = genAttrs jellyfin.expose (_: {
      keyType = "rsa2048";
      extraLegoRunFlags = [ ];
      extraLegoRenewFlags = [ ];
    });
  };
}
