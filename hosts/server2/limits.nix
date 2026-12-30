{ config, ... }:
{
  config = {
    zramSwap.enable = true;
    swapDevices = [
      {
        device = "${config.meow.impermanence.persist}/swapfile";
        size = 8 * 1024;
      }
    ];

    nix.settings = {
      max-jobs = 1;
      cores = 2;
    };

    # comin builds in its own cgroup, not the daemon's
    systemd.services =
      let
        limits.serviceConfig = {
          MemoryHigh = "6G";
          MemoryMax = "8G";
          OOMPolicy = "continue";
        };
      in
      {
        nix-daemon = limits;
        comin = limits;
      };

    home-manager.sharedModules = [
      {
        systemd.user.services.albedo.Service = {
          MemoryHigh = "3G";
          MemoryMax = "4G";
          OOMPolicy = "continue";
        };
      }
    ];
  };
}
