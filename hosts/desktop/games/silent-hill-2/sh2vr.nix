{ pkgs, lib, ... }:
let
  mkSh2vr = import ./common.nix { inherit pkgs lib; };
in
{
  config.environment.systemPackages = [
    (mkSh2vr {
      name = "sh2vr";
      renderingMethod = 0;
    })
  ];
}
