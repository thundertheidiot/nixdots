{
  config,
  lib,
  pkgs,
  modulesPath,
  mlib,
  inputs,
  ...
}:
{
  imports = [
    ./disko.nix
    ./wireguard.nix
    inputs.nixos-hardware.nixosModules.framework-13-7040-amd
    ./kmod.nix # nixos-hardware workaround
  ];

  system.stateVersion = "25.05";

  time.timeZone = "Europe/Helsinki";
  networking.hostName = "framework";

  # networking.wireless.enable = false;
  # networking.networkmanager.wifi.backend = "iwd";

  users.users.thunder = {
    initialPassword = "password";
    extraGroups = [ "docker" ];
  };

  powerManagement.enable = true;
  powerManagement.powertop.enable = true;

  services.power-profiles-daemon.enable = lib.mkForce false;
  boot.kernelParams = [ "amd_pstate=active" ];

  services.tlp = {
    enable = true;
    pd.enable = true;
    settings = {
      CPU_MIN_PERF_ON_AC = 0;
      CPU_MAX_PERF_ON_AC = 100;

      CPU_MIN_PERF_ON_BAT = 0;
      CPU_MAX_PERF_ON_BAT = 100;

      CPU_BOOST_ON_AC = 1;
      CPU_BOOST_ON_BAT = 1;

      PLATFORM_PROFILE_ON_AC = "performance";
      PLATFORM_PROFILE_ON_BAT = "balanced";
      PLATFORM_PROFILE_ON_SAV = "low-power";

      CPU_DRIVER_OPMODE_ON_BAT = "active";

      CPU_SCALING_GOVERNOR_ON_AC = "performance";
      CPU_SCALING_GOVERNOR_ON_BAT = "powersave";
      CPU_ENERGY_PERF_POLICY_ON_AC = "performance";
      CPU_ENERGY_PERF_POLICY_ON_BAT = "balance_power";

      RUNTIME_PM_ON_AC = "";
      RUNTIME_PM_ON_BAT = "";
    };
  };

  services.fprintd = {
    enable = true;
  };

  virtualisation.docker.enable = true;

  swapDevices = [
    {
      device = "/mnt/storage/swapfile";
      size = 16 * 1024;
      options = [ "discard" ];
    }
  ];

  boot.kernel.sysctl."vm.swappiness" = 10;

  home-manager.sharedModules = [
    {
      home.stateVersion = "26.11";
      mHome.browser.firefox.enable = true;
      mHome.setup.fullLanguages = true;

      mHome.ai.enable = true;
      mHome.ai.albedo.enable = true;
      mHome.ai.opencode.enable = true;

      meowEmacs.package = "emacs-pwayl";

      home.packages = with pkgs; [
        distrobox

        mpkgs.glide
        mpkgs.helium
        mpkgs.photocraft

        python313Packages.python

        # electrum-ltc
        # monero-gui
      ];

      services.syncthing = {
        enable = true;
      };

      mHome.desktop.common.media.scrobbling = {
        usernameFile = config.sops.secrets."listenbrainz_username".path;
        tokenFile = config.sops.secrets."listenbrainz_token".path;
      };

      mHome.desktop.common.media.navidromeSync.passwordFile =
        config.sops.secrets."navidrome_password".path;
    }
  ];

  meow = {
    fullSetup = true;
    workstation.enable = true;
    workstation.environment = [ "niri" ];
    workstation.displayManager = "gdm";
    rice = "minimal";

    comin.enable = true;

    displaylink = true;

    impermanence.enable = true;
    impermanence.directories = [
      "/var/lib/fwupd"
      "/var/cache/fwupd"
    ];

    user = "thunder";

    gaming.enable = true;
    gaming.games = [ "minecraft" ];

    emacs.enable = true;
    # emacs.ewm.enable = true;
    shell.enable = true;

    school.enable = true;
    school.packetTracer = false;

    ssh.rootKey = true;

    virtualization.enable = true;

    keyboard = {
      enable = true;
      devices = [ "/dev/input/by-path/platform-i8042-serio-0-event-kbd" ];
    };

    boot.efi = true;
    # displaylink = true;

    monitors."eDP-1" = {
      width = 2880;
      height = 1920;
      refresh = 120.0;
      primary = true;
      scale = 1.8;
    };
  };

  meow.sops.enableSecrets = [
    "listenbrainz_username"
    "listenbrainz_token"
    "navidrome_password"
  ];

  boot.loader.grub.enable = true;

  networking.useDHCP = lib.mkDefault true;

  nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";
  hardware.cpu.amd.updateMicrocode = true;
}
