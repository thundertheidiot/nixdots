{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) getExe mkForce;
  inherit (inputs) tangled;

  hostname = "spindle.meowcloud.net";
  port = 6555;
  vsockPort = 10250;
  memory = 5120;
in
{
  imports = [ tangled.nixosModules.spindle ];

  config = {
    meow.server.services.spindle = {
      inherit port;
      expose = [ hostname ];
      proxy = target: {
        locations."/" = {
          proxyPass = target;
          recommendedProxySettings = true;
          proxyWebsockets = true;
        };
      };
    };

    meow.impermanence.directories = [
      {
        path = "/var/lib/spindle";
        permissions = "0700";
      }
    ];

    sops.secrets.spindle_key.restartUnits = [ "spindle.service" ];

    # only the container engine needs it
    virtualisation.docker.enable = mkForce false;

    services.tangled.spindle =
      let
        inherit (config.nix.settings) max-jobs cores;

        guest =
          { lib, pkgs, ... }:
          let
            inherit (lib) getExe mkForce;

            # unix:// would read paths from the vm's own filesystem
            connect = pkgs.writeShellScript "host-nix" ''
              exec ${getExe pkgs.socat} STDIO VSOCK-CONNECT:2:${toString vsockPort}
            '';
            store = "ssh-ng://localhost?remote-program=${connect}";
          in
          {
            microvm.mem = mkForce memory;

            environment.systemPackages = [
              pkgs.cachix
              tangled.packages.${pkgs.stdenv.hostPlatform.system}.cli
              # the daemon takes max-jobs and cores from its client
              (pkgs.writeShellApplication {
                name = "build";
                text = ''
                  nix build --no-link --print-out-paths --print-build-logs --no-accept-flake-config \
                    --store '${store}' --eval-store auto \
                    --option extra-substituters '${store}&trusted=true' \
                    --max-jobs ${toString max-jobs} --cores ${toString cores} \
                    "$@"
                '';
              })
              (pkgs.writeShellApplication {
                name = "host-store";
                text = ''
                  NIX_REMOTE='${store}' exec "$@"
                '';
              })
              (pkgs.writeShellApplication {
                name = "build-host";
                text = ''
                  build ".#nixosConfigurations.$1.config.system.build.toplevel"
                '';
              })
              (pkgs.writeShellApplication {
                name = "push-host";
                text = ''
                  path=$(build-host "$1")
                  # cachix packs files from the local store
                  nix copy --no-check-sigs --from '${store}' "$path"
                  cachix push meowos "$path"
                '';
              })
            ];
          };

        image = pkgs.callPackage "${tangled}/nix/pkgs/spindle-nixos-image.nix" {
          nixosSystem = tangled.inputs.nixpkgs.lib.nixosSystem {
            system = "x86_64-linux";
            modules = [
              tangled.nixosModules.spindle-nixos
              guest
            ];
          };
        };
      in
      {
        enable = true;
        keyPath = config.sops.secrets.spindle_key.path;
        contact.email = "thunder@meowcloud.net";

        server = {
          inherit hostname;
          listenAddr = "0.0.0.0:${toString port}";
          owner = "did:plc:jmnkug5wk5sjr6dhljfkjewu";
          maxJobCount = 1;
        };

        # empty keeps logs on disk
        artifactStores.s3.bucket = "";
        quota.user.cacheStorageMiB = 0;

        pipelines = {
          workflowTimeout = "8h";

          microvm = {
            imageDir = "${pkgs.linkFarm "spindle-images" { nixos = image; }}";
            overlayDir = "/var/lib/spindle/overlay";
            limits.total.memoryMiB = memory + 1024;
            cgroup.enable = true;
          };

          nixCache = {
            readUrls = [
              "http://127.0.0.1:${toString config.meow.server.services.cache.port}"
              "https://cache.nixos.org"
              "https://nix-community.cachix.org"
              "https://meowos.cachix.org"
            ];
            trustedPublicKeys = config.nix.settings.trusted-public-keys ++ [ config.meow.cache.publicKey ];
          };
        };
      };

    systemd.services.spindle-nix = {
      description = "nix daemon for ci vms";
      wantedBy = [ "multi-user.target" ];
      requires = [ "nix-daemon.socket" ];
      after = [ "nix-daemon.socket" ];
      serviceConfig = {
        ExecStart = "${getExe pkgs.socat} VSOCK-LISTEN:${toString vsockPort},fork,max-children=32 UNIX-CONNECT:/nix/var/nix/daemon-socket/socket";
        Restart = "on-failure";
        DynamicUser = true;
        NoNewPrivileges = true;
        CapabilityBoundingSet = "";
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateDevices = true;
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_VSOCK"
        ];
      };
    };

    systemd.tmpfiles.rules = [ "d /var/lib/spindle/overlay 0700 root root 2d" ];
  };
}
