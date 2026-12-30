{ inputs, lib, ... }:
{
  imports = [
    inputs.flake-parts.flakeModules.modules
    inputs.actions.flakeModules.default

    ./actions.nix
    ./ci.nix
    ./mksystem.nix
    ./nixos-configurations.nix
    ./pkgs.nix
    ./lib
  ];

  flake.modules = { };
  flake.infra = import ../infra { inherit lib; };

  systems = [
    "x86_64-linux"
  ];

  perSystem =
    {
      config,
      pkgs,
      ...
    }:
    {
      devShells.default = pkgs.mkShell {
        shellHook = ''
          export SOPS_AGE_KEY_FILE="$HOME/.config/sops/age/admin.age"
        '';

        packages = with pkgs; [
          just
          cachix
          gh
          nix-update
          jq
          nh
          nixos-rebuild
        ];
      };

      devShells.genkeys = pkgs.mkShell {
        packages = with pkgs; [
          config.packages.wireguard-keys
          sops
          wireguard-tools
          age
          qrencode
          jq
        ];
      };

    };
}
