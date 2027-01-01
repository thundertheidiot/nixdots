{
  config,
  infra,
  lib,
  ...
}:
let
  inherit (lib) genAttrs;
  inherit (infra.hosts) vps;
  # these will merge into one visible directory in mergerfs
  # the real files keep many copies
  targets = [
    "/mnt/4tb/backups/vps"
    "/mnt/2tb/backups/vps"
    "/mnt/ssd2/backups/vps"
  ];
in
{
  config = {
    sops.secrets.btrbk_key = {
      sopsFile = ./secrets/btrbk_key;
      format = "binary";
      owner = "btrbk";
    };

    programs.ssh.knownHosts."[${vps.wg}]:${toString vps.ssh.port}".publicKey =
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILOta4jXFqFMTIIpjgMwnx5HQFtXBj9xJxoB+/o5Z5BZ";

    systemd.tmpfiles.rules = map (path: "d ${path} 0700 root root -") targets;

    services.btrbk.instances.vps = {
      onCalendar = "03:00";
      settings = {
        ssh_user = "btrbk";
        ssh_identity = config.sops.secrets.btrbk_key.path;
        stream_compress = "zstd";

        snapshot_preserve_min = "latest";
        snapshot_preserve = "2d";
        target_preserve_min = "latest";
        target_preserve = "14d 8w 6m";

        volume."ssh://${vps.wg}:${toString vps.ssh.port}/nix/persist" = {
          snapshot_dir = ".snapshots";
          subvolume.".".snapshot_name = "persist";
          target = genAttrs targets (_: { });
        };
      };
    };

    systemd.services.btrbk-vps = {
      wants = [ "network-online.target" ];
      after = [
        "network-online.target"
        "mnt-4tb.mount"
        "mnt-2tb.mount"
      ];
    };
  };
}
