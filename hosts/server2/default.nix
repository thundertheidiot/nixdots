{
  pkgs,
  config,
  lib,
  ...
}:
{
  imports = [
    ./ai.nix
    ./cache.nix
    ./disko.nix
    ./dns.nix
    ./media
    ./forgejo.nix
    ./home-assistant
    ./homepage.nix
    ./japanese.nix
    ./jellyfin.nix
    ./kanidm.nix
    ./kavita.nix
    ./limits.nix
    ./meowbot.nix
    ./metube.nix
    ./monitoring
    ./navidrome.nix
    ./secrets
    ./soulbeet.nix
    ./spindle.nix
    ./syncthing.nix
    # ./urlwatch.nix
    ./voicevox.nix
    ./wireguard.nix
  ];

  config = {
    system.stateVersion = "26.05";
    time.timeZone = "Europe/Helsinki";
    networking.hostName = "server2";

    powerManagement.powertop.enable = true;

    hardware.graphics.enable = true;
    hardware.graphics.extraPackages = with pkgs; [
      intel-media-driver
      intel-vaapi-driver
      libvdpau-va-gl
    ];

    networking.networkmanager.enable = true;
    networking.firewall.trustedInterfaces = lib.mkForce [ "lo" ];
    networking.firewall.allowedTCPPorts = [
      80
      443
    ];

    systemd.targets.sleep.enable = false;
    systemd.targets.suspend.enable = false;
    systemd.targets.hibernate.enable = false;
    systemd.targets.hybrid-sleep.enable = false;

    services.nginx.enable = true;

    meow = {
      workstation.enable = false;

      comin.enable = true;

      boot.enable = false;

      impermanence.enable = true;
      impermanence.persist = "/nix/persist";

      gpu = "intel";

      ssh.rootKey = true;

      dns.enable = true;
    };

    boot.initrd.availableKernelModules = [
      "xhci_pci"
      "ehci_pci"
      "ahci"
      "usbhid"
      "usb_storage"
      "sd_mod"
    ];
    boot.initrd.kernelModules = [ "i915" ];
    boot.kernelModules = [ "kvm-intel" ];
    boot.extraModulePackages = [ ];
    boot.kernel.sysctl = {
      "fs.inotify.max_user_watches" = "1048576";
    };

    nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";
    hardware.cpu.intel.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;
  };
}
