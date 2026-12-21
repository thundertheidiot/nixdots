{
  config,
  lib,
  pkgs,
  infra,
  inputs,
  ...
}:
let
  inherit (lib)
    concatStringsSep
    elem
    escapeShellArg
    genAttrs
    getExe
    getExe'
    mapAttrs'
    mkForce
    mkIf
    mkMerge
    mkOverride
    nameValuePair
    optionalString
    ;
  stateDir = "/nix/persist/media-stack";
  mediaDir = "/mnt/storage/media";
  arrNames = [
    "radarr"
    "sonarr"
    "prowlarr"
  ];
  appNames = arrNames ++ [
    "qbittorrent"
    "slskd"
    "bazarr"
    "flaresolverr"
  ];
  storage = {
    bindsTo = [ "mnt-storage.mount" ];
    after = [ "mnt-storage.mount" ];
  };
  namespaceAddress = config.vpnNamespaces.airvpn.namespaceAddress;
  inherit (config.meow.dns) names;
  # web uis proxied into the vpn namespace
  uiPorts = {
    qbittorrent = 8080;
    slskd = 5030;
    radarr = 7878;
    sonarr = 8989;
    prowlarr = 9696;
    bazarr = 6767;
  };
  stateRule = user: path: {
    ${path}.d = {
      inherit user;
      group = "media";
      mode = "0700";
    };
  };
in
{
  imports = [
    inputs.nixflix.nixosModules.default
    ./settings.nix
  ];

  # Extend existing units, rather than inventing empty units for absent helpers.
  options.systemd.services = lib.mkOption {
    type = lib.types.attrsOf (
      lib.types.submodule (
        { name, ... }: {
          config = mkIf (lib.any (arr: lib.hasPrefix "${arr}-" name) arrNames) {
            inherit (storage) bindsTo after;
            vpnConfinement = {
              enable = true;
              vpnNamespace = "airvpn";
            };
            partOf = [ "airvpn.service" ];
            unitConfig.RequiresMountsFor = [
              stateDir
              mediaDir
            ];
            serviceConfig.BindPaths = [
              "${mediaDir}:/media"
              "${mediaDir}/downloads/torrents:/downloads"
            ];
          };
        }
      )
    );
  };

  config = mkMerge [
    {
      systemd.services = genAttrs (
        appNames
        ++ [
          "nixflix-setup-dirs"
          "jellyfin"
          "navidrome"
          "metube"
          "soulbeet"
        ]
      ) (_: storage);
    }
    {
      # ui vhosts are set up below, into the vpn namespace
      meow.server.services = {
        qbittorrent.internal = "torrent";
        slskd.internal = "soulseek";
        sonarr.protect = [ "admins" ];
        radarr.protect = [ "admins" ];
        bazarr.protect = [ "admins" ];
        prowlarr.protect = [ "admins" ];
      };

      nixflix = {
        enable = true;
        inherit stateDir mediaDir;
        downloadsDir = "${mediaDir}/downloads";
        # Keep the existing TLS endpoints, not nixflix's auto-generated vhosts.
        nginx.enable = false;
        caddy.enable = false;
        postgres.enable = false;
        recyclarr.enable = false;
        vpn =
          let
            # airvpn port forwards
            forwarded = [
              3865
              33493
            ];
          in
          {
            enable = true;
            namespace = "airvpn";
            wgConfFile = config.sops.secrets.media-stack-wireguard.path;
            accessibleFrom = [ infra.networks.lan ];
            allowedTCPPorts = forwarded;
            allowedUDPPorts = forwarded;
          };
        torrentClients.qbittorrent = {
          enable = true;
          vpn.enable = true;
          profileDir = "${stateDir}/qbittorrent";
          downloadsDir = "${mediaDir}/downloads/torrents";
          webuiPort = 8080;
          torrentingPort = 3865;
          # Preserve migrated category paths and torrent-management behavior.
          categories = mkForce { };
        };
        slskd = {
          enable = true;
          vpn.enable = true;
          downloadsDir = "${mediaDir}/downloads/soulseek";
          settings.directories = {
            downloads = "/app/downloads";
            incomplete = "/app/incomplete";
          };
        };
        flaresolverr.enable = true;

        # arrs live in the namespace, so jellyfin is reached through the host side of the veth
        notif.jellyfin.host = config.vpnNamespaces.airvpn.bridgeAddress;
      };

      networking.firewall.interfaces."veth-airvpn".allowedTCPPorts = [
        config.nixflix.jellyfin.network.internalHttpPort
      ];

      # No direct/LAN egress exception: every new outgoing connection uses WG.
      # nginx connects directly to the namespace; no broad host-port DNAT needed.
      vpnNamespaces.airvpn = {
        allowedEgress = mkForce [ ];
        portMappings = mkForce [ ];
      };
      systemd.services.airvpn.postStart =
        let
          inherit (lib)
            attrValues
            concatMapStringsSep
            unique
            ;
          ports = unique (attrValues uiPorts);

          ip = getExe' pkgs.iproute2 "ip";
          ipTables = getExe pkgs.iptables;
          ip6Tables = getExe' pkgs.iptables "ip6tables";

          firewall = tool: bridgeAddress: ''
            ${concatMapStringsSep "\n" (port: ''
              ${ip} netns exec airvpn ${tool} -A INPUT \
                -i veth-airvpn -s ${bridgeAddress} -p tcp --dport ${toString port} -j ACCEPT
            '') ports}
            ${ip} netns exec airvpn ${tool} -A OUTPUT -o lo -j ACCEPT
            ${ip} netns exec airvpn ${tool} -A OUTPUT -o airvpn0 -j ACCEPT
            ${ip} netns exec airvpn ${tool} -P OUTPUT DROP
          '';
        in
        ''
          ${ip} netns exec airvpn ${ipTables} -I OUTPUT 1 -o veth-airvpn \
            -d ${config.vpnNamespaces.airvpn.bridgeAddress} -p tcp \
            --dport ${toString config.nixflix.jellyfin.network.internalHttpPort} -j ACCEPT
        ''
        + firewall ipTables config.vpnNamespaces.airvpn.bridgeAddress
        + optionalString config.networking.enableIPv6 (
          firewall ip6Tables config.vpnNamespaces.airvpn.bridgeAddressIPv6
          # OUTPUT DROP also blocks neighbour discovery needed for host UI replies.
          # Permit only link-local control messages, not new application traffic.
          +
            concatMapStringsSep "\n"
              (icmpType: ''
                ${ip} netns exec airvpn ${ip6Tables} \
                  -I OUTPUT 1 -o veth-airvpn -p ipv6-icmp --icmpv6-type ${icmpType} \
                  -m hl --hl-eq 255 -j ACCEPT
              '')
              [
                "135"
                "136"
              ]
        );

      # Whole-record overrides are needed against the upstream account definitions.
      # Keep copied-state ownership and the service homes stable across activation.
      users.groups.media = mkForce { gid = config.nixflix.globals.gids.media; };
      users.users.qbittorrent = mkForce {
        uid = config.nixflix.globals.uids.qbittorrent;
        group = "media";
        home = "${stateDir}/qbittorrent";
        isSystemUser = true;
      };
      users.users.slskd = mkForce {
        uid = config.nixflix.globals.uids.slskd;
        group = "media";
        home = "${stateDir}/slskd/app";
        isSystemUser = true;
      };
      users.users.bazarr.uid = mkForce config.nixflix.globals.uids.bazarr;

      services.qbittorrent.serverConfig = mkForce {
        WebUI = {
          LocalHostAuth = false;
          AuthSubnetWhitelistEnabled = true;
          AuthSubnetWhitelist = concatStringsSep ", " [
            "${config.vpnNamespaces.airvpn.bridgeAddress}/32"
            infra.networks.lan
            infra.networks.wg.cidr
          ];
        };
      };
      # nixpkgs normally replaces the entire file. Merge our keys while stopped,
      # preserving the migrated profile, password hash, paths and torrent settings.
      systemd.services.qbittorrent.serviceConfig.ExecStartPre =
        let
          inherit (lib.generators) toINI;
          settings = pkgs.writeText "qbittorrent-webui.conf" (
            toINI { } config.services.qbittorrent.serverConfig
          );
        in
        mkForce "${pkgs.writeShellScript "qbittorrent-merge-config" ''
          set -eu
          profile=${escapeShellArg "${config.services.qbittorrent.profileDir}/qBittorrent/config/qBittorrent.conf"}
          test -f "$profile"
          ${getExe pkgs.crudini} --merge "$profile" < ${settings}
        ''}";
      services.bazarr = {
        enable = true;
        dataDir = "${stateDir}/bazarr";
        group = "media";
        settings.general.port = 6767;
        settings.auth.type = null;
      };

      systemd.services.nixflix-setup-dirs = {
        unitConfig.RequiresMountsFor = [
          stateDir
          mediaDir
        ];
      };
      systemd.services.slskd.serviceConfig = {
        # Upstream fixes app-dir at /var/lib/slskd. Bind only this service's view.
        StateDirectory = mkForce "";
        LoadCredential = [ "slskd-config:/run/media-stack/slskd.yml" ];
        ExecStart = mkForce "${config.services.slskd.package}/bin/slskd --app-dir /var/lib/slskd --config /run/credentials/slskd.service/slskd-config";
        BindPaths = [
          "${stateDir}/slskd/app:/var/lib/slskd"
          "${stateDir}/slskd/app:/app"
          "${mediaDir}/downloads/soulseek:/app/downloads"
          "${mediaDir}/downloads/soulseek/incomplete:/app/incomplete"
        ];
        ReadWritePaths = [ "${stateDir}/slskd/app" ];
      };

      # Do not let global tmpfiles create legacy aliases or chmod library roots.
      systemd.tmpfiles.settings = {
        "10-nixflix" = mkForce {
          ${stateDir}.d = {
            mode = "0755";
            user = "root";
            group = "root";
          };
        };
        "10-qbittorrent" = mkForce (stateRule "qbittorrent" "${stateDir}/qbittorrent");
        "10-slskd" = mkForce (
          (stateRule "slskd" "${stateDir}/slskd")
          // (stateRule "slskd" "${stateDir}/slskd/app")
          // {
            "/run/slskd".d = {
              mode = "0700";
              user = "slskd";
              group = "media";
            };
          }
        );
      };

      services.nginx.virtualHosts = mapAttrs' (
        name: port:
        nameValuePair names.${name} {
          locations."/" = {
            proxyPass = "http://${namespaceAddress}:${toString port}";
            recommendedProxySettings = true;
            proxyWebsockets = true;
            extraConfig = optionalString (name == "slskd") ''
              proxy_request_buffering off;
              client_max_body_size 0;
            '';
          };
          # arrs check the api key themselves
          locations."/api/" = mkIf (elem name arrNames) {
            proxyPass = "http://${namespaceAddress}:${toString port}";
            recommendedProxySettings = true;
            extraConfig = "auth_request off;";
          };
        }
      ) uiPorts;
    }
    {
      nixflix = genAttrs arrNames (
        name:
        {
          enable = true;
          vpn.enable = true;
          group = "media";
        }
        // lib.optionalAttrs (name != "prowlarr") {
          # Default rootfolder reconciliation deletes undeclared roots. Only run
          # when settings.nix explicitly provides the reviewed exported roots.
          config.rootFolders = mkOverride 900 [ ];
        }
      );
      systemd.tmpfiles.settings = builtins.listToAttrs (
        map (name: nameValuePair "10-${name}" (mkForce (stateRule name "${stateDir}/${name}"))) arrNames
      );
    }
    {
      systemd.services = genAttrs appNames (name: {
        # BindsTo + After supplied by VPN-Confinement stops services on teardown;
        # PartOf also propagates explicit namespace restarts without host fallback.
        partOf = [ "airvpn.service" ];
        vpnConfinement = {
          enable = true;
          vpnNamespace = "airvpn";
        };
        unitConfig.RequiresMountsFor = [
          stateDir
          mediaDir
        ];
        serviceConfig = {
          BindPaths = [
            "${mediaDir}:/media"
            "${mediaDir}/downloads/torrents:/downloads"
          ];
        };
      });
    }
  ];
}
