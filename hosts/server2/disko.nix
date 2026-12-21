{
  config,
  lib,
  pkgs,
  utils,
  ...
}:
let
  inherit (lib) concatMapStringsSep;
  inherit (utils) escapeSystemdPath;
  mediaOptions = [
    "nofail"
    "x-systemd.device-timeout=15s"
    "x-systemd.device-bound"
  ];
in
{
  boot.loader = {
    grub = {
      enable = true;
      efiSupport = true;
      devices = [ "/dev/disk/by-id/ata-SAMSUNG_MZHPV256HDGL-00000_S1X2NYAH700146" ];
    };

    efi.canTouchEfiVariables = true;
    efi.efiSysMountPoint = "/boot";
  };

  disko.devices = {
    nodev."/" = {
      fsType = "tmpfs";
      mountOptions = [
        "size=10M"
        "defaults"
        "mode=755"
      ];
    };
    disk."ssd2" = {
      device = "/dev/disk/by-id/ata-HFS256G39TND-N210A_EI73N07081120416G";
      type = "disk";
      content = {
        type = "gpt";
        partitions.main = {
          name = "ssd2";
          size = "100%";
          content = {
            type = "btrfs";
            subvolumes = {
              "/storage" = {
                mountOptions = [ "compress=zstd" ] ++ mediaOptions;
                mountpoint = "/mnt/ssd2";
              };
            };
          };
        };
      };
    };
    disk."ssd1" = {
      device = "/dev/disk/by-id/ata-SAMSUNG_MZHPV256HDGL-00000_S1X2NYAH700146";
      type = "disk";
      content = {
        type = "gpt";
        partitions = {
          boot = {
            name = "boot";
            size = "1M";
            type = "EF02";
          };
          efi = {
            size = "500M";
            type = "EF00";
            content = {
              type = "filesystem";
              format = "vfat";
              mountpoint = "/boot";
            };
          };
          main = {
            name = "os";
            size = "100%";
            content = {
              type = "btrfs";
              subvolumes = {
                "/home" = {
                  mountOptions = [ "compress=zstd" ];
                  mountpoint = "/home";
                };
                "/nix" = {
                  mountOptions = [
                    "compress=zstd"
                    "noatime"
                  ];
                  mountpoint = "/nix";
                };
                "/tmp" = {
                  mountpoint = "/tmp";
                };
                "/var/tmp" = {
                  mountpoint = "/var/tmp";
                };
                "/storage" = {
                  mountOptions = [
                    "compress=zstd"
                    "nofail"
                  ];
                  mountpoint = "/mnt/ssd1";
                };
              };
            };
          };
        };
      };
    };
    disk."4tb" = {
      device = "/dev/disk/by-id/ata-WDC_WD40EFPX-68C6CN0_WD-WX82D25N2NJ5";
      type = "disk";
      content = {
        type = "gpt";
        partitions.main = {
          name = "4tb";
          size = "100%";
          content = {
            type = "btrfs";
            subvolumes = {
              "/storage" = {
                mountOptions = [ "compress=zstd" ] ++ mediaOptions;
                mountpoint = "/mnt/4tb";
              };
            };
          };
        };
      };
    };
  };

  environment.systemPackages = with pkgs; [ mergerfs ];

  # optional for boot, but never start a partial pool
  systemd.units."mnt-storage.mount" =
    let
      branches = concatMapStringsSep " " (
        path: "${escapeSystemdPath path}.mount"
      ) config.fileSystems."/mnt/storage".depends;
    in
    {
      overrideStrategy = "asDropin";
      text = ''
        [Unit]
        BindsTo=${branches}
        After=${branches}
      '';
    };

  fileSystems = {
    "/nix".neededForBoot = true;
    "/tmp".neededForBoot = true;

    "/mnt/2tb" = {
      device = "/dev/disk/by-uuid/6c29f48d-d7de-4745-960e-8a241c638fee";
      fsType = "btrfs";
      # existing data lives in the top-level subvolume
      options = [ "subvolid=5" ] ++ mediaOptions;
    };

    "/mnt/storage" = {
      fsType = "fuse.mergerfs";
      # epff picks the first eligible branch with the destination directory
      device = "/mnt/ssd2=RW,20G:/mnt/ssd1=RW,50G:/mnt/4tb:/mnt/2tb";
      depends = [
        "/mnt/4tb"
        "/mnt/2tb"
        "/mnt/ssd1"
        "/mnt/ssd2"
      ];
      options = [
        # https://trapexit.github.io/mergerfs/latest/quickstart
        # > linux 6.6
        "nofail"
        "cache.files=off"
        "func.getattr=newest"
        "dropcacheonclose=false"
        "category.create=epff"
        "minfreespace=30G"
      ];
    };
  };
}
