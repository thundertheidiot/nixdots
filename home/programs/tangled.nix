{
  config,
  inputs,
  lib,
  mlib,
  pkgs,
  ...
}:
let
  inherit (lib) mkIf;
  inherit (mlib) mkEnOpt;
in
{
  options.mHome.tangled.enable = mkEnOpt "Tangled CLI";

  config = mkIf config.mHome.tangled.enable {
    home.packages = [ inputs.tangled.packages.${pkgs.stdenv.hostPlatform.system}.cli ];
  };
}
