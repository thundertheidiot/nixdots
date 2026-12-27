{
  config,
  lib,
  ...
}:
let
  inherit (lib) mapAttrs;

  port = 51821;
in
{
  config = {
    sops.secrets =
      mapAttrs
        (_: sopsFile: {
          inherit sopsFile;
          format = "binary";
          restartUnits = [ "wg-quick-wg-friend.service" ];
        })
        {
          wg_friend_private = ./secrets/wg_friend_private;
          wg_friend_psk = ./secrets/wg_friend_psk;
        };

    # jump host for the agent on server2, it can only reach her ssh port
    users.groups.friend-jump = { };
    users.users.friend-jump = {
      isSystemUser = true;
      group = "friend-jump";
      openssh.authorizedKeys.keys = [
        ''restrict,port-forwarding,permitopen="10.200.0.2:22" ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICbg/gTNKVBQoTypq/BA+p4JOcxpl0wT/y/RgyZM3XiN agent@server2''
      ];
    };

    networking.wg-quick.interfaces.wg-friend = {
      address = [ "10.200.0.1/32" ];
      listenPort = port;
      privateKeyFile = config.sops.secrets.wg_friend_private.path;
      peers = [
        {
          publicKey = "41D0TCDfoDQjdUVD8p5X3+qq+QC59dQoDaDGEQzCEnc=";
          presharedKeyFile = config.sops.secrets.wg_friend_psk.path;
          allowedIPs = [ "10.200.0.2/32" ];
        }
      ];
    };

    networking.firewall.allowedUDPPorts = [ port ];

    # one way connection
    networking.nftables.tables.wg-friend-guard = {
      family = "inet";
      content = ''
        chain input {
          type filter hook input priority -10; policy accept;
          iifname "wg-friend" ct state established,related return
          iifname "wg-friend" counter drop
        }
        chain forward {
          type filter hook forward priority -10; policy accept;
          iifname "wg-friend" counter drop
        }
      '';
    };

    systemd.services.wg-quick-wg-friend = {
      requires = [ "nftables.service" ];
      after = [ "nftables.service" ];
      partOf = [ "nftables.service" ];
    };
  };
}
