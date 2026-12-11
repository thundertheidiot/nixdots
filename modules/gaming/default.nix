{
  config,
  pkgs,
  lib,
  mlib,
  ...
}:
let
  inherit (mlib) mkOpt mkEnOpt;
  inherit (lib) mkForce;

  cfg = config.meow.gaming;
in
{
  options = {
    meow.gaming = {
      enable = mkEnOpt "Enable gaming module";
      games = mkOpt (lib.types.listOf (
        lib.types.enum [
          "duckgame"
          "minecraft"
        ]
      )) [ ] { };
      emulation = mkEnOpt "Enable configuration for emulation.";
    };
  };

  imports = [
    ./mangohud.nix
  ];

  config = lib.mkMerge [
    (lib.mkIf (cfg.enable) {
      environment.systemPackages =
        let
          inherit (builtins) elem;
        in
        with pkgs;
        [
          heroic
          mangohud

          (lib.mkIf (elem "minecraft" cfg.games) prismlauncher)
          (lib.mkIf (elem "duckgame" cfg.games) (mpkgs.dgr))
        ];

      programs.gamemode.enable = true;
      services.joycond.enable = true;
      programs.joycond-cemuhook.enable = true;
    })
    (lib.mkIf (cfg.enable && cfg.emulation) {
      environment.systemPackages = with pkgs; [
        (retroarch.withCores (
          cores: with cores; [
            mupen64plus
            parallel-n64
            snes9x
            bsnes
            swanstation
            twenty-fortyeight
          ]
        ))
        protontricks
      ];
    })
    (lib.mkIf (cfg.enable) {
      programs.steam = {
        enable = true;

        remotePlay.openFirewall = true;
        localNetworkGameTransfers.openFirewall = true;
        extest.enable = true;

        package = pkgs.steam.override {
          extraPkgs =
            pkgs: with pkgs; [
              # apex legends maybe   rip :(
              libkrb5
              keyutils

              # steamvr
              openvr
              gperftools # steamvr home symlink libtcmalloc_minimal.so.0

              # far cry mod installer
              libsm
            ];

          extraLibraries =
            pkgs: with pkgs; [
              gperftools
              libxcb
            ];

          extraEnv = {
            HOME = "${config.meow.home.stubbornHomeDirectory}"; # send steam to jail
          };
        };
      };

      programs.gamescope = {
        enable = true;
        capSysNice = false;
      };

      programs.gamemode = {
        enable = true;
        settings = {
          gpu = {
            amd_performance_level = "high";
          };
        };
      };

      services.ananicy = {
        enable = true;
        package = pkgs.ananicy-cpp;
        rulesProvider = pkgs.ananicy-rules-cachyos;
        extraRules = [
          {
            name = "GameThread";
            nice = -20;
          }
          {
            name = "pengvin";
            type = "Game";
          }
          {
            name = "larp";
            type = "Game";
          }
          {
            name = "victory";
            type = "Game";
          }
        ];
      };
    })
  ];
}
