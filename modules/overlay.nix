{
  inputs,
  ...
}:
{
  config = {
    nixpkgs.overlays = [
      inputs.nixwine.overlays.default

      (inputs.nixpkgs-multiverse.lib.pinOverlay {
        pins.opencode = "1.18.29";
      })

      (final: prev: rec {
        # TODO organize, break up
        nur = import inputs.nur {
          nurpkgs = prev;
          pkgs = prev;
        };
        firefox-addons = nur.repos.rycee.firefox-addons;

        unstable = import inputs.nixpkgs-unstable {
          inherit (final) config;
          system = final.stdenv.hostPlatform.system;
        };

        inherit (final.unstable)
          libreoffice
          kdenlive
          blender
          krita
          firefox
          ananicy-cpp
          flaresolverr
          ;

        sable = inputs.sable.packages.${final.stdenv.hostPlatform.system}.sable;
        sable-desktop =
          inputs.sable.packages.${final.stdenv.hostPlatform.system}.sable-desktop.overrideAttrs
            (old: {
              # upstream packaging misses these native deps
              buildInputs = old.buildInputs ++ [
                final.openssl
                final.sqlcipher
              ];
            });

        leptos-kotiboksi = inputs.leptos-kotiboksi.packages.${final.stdenv.hostPlatform.system}.default;

        mpkgs = (import "${inputs.self.outPath}/pkgs") { pkgs = final; };

        # no browser source, cef alone is ~440 MiB
        obs-studio = prev.obs-studio.override { browserSupport = false; };

        # functionality fixes
        voicevox-engine = prev.voicevox-engine.overrideAttrs { dontCheckPythonMetadata = true; };

        # removed in lz4 1.11, nixpkgs#607493
        basalt-monado = prev.basalt-monado.overrideAttrs (old: {
          postPatch = (old.postPatch or "") + ''
            substituteInPlace thirdparty/ros/ros_comm/utilities/roslz4/src/lz4s.c \
              --replace-fail LZ4_compress_limitedOutput LZ4_compress_default
          '';
        });

        tmc-cli = prev.tmc-cli.overrideAttrs (old: {
          nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ final.pkg-config ];
          buildInputs = (old.buildInputs or [ ]) ++ [ final.zstd ];
        });

        # fix gnome-keyring on kde
        gajim = final.symlinkJoin {
          inherit (prev.gajim) name meta;
          paths = [ prev.gajim ];
          nativeBuildInputs = [ final.makeWrapper ];
          postBuild = "wrapProgram $out/bin/gajim --set XDG_CURRENT_DESKTOP GNOME";
        };

        mumble = prev.mumble.overrideAttrs (old: {
          postFixup =
            builtins.replaceStrings
              [ "wrapProgram $out/bin/mumble" ]
              [ "wrapProgram $out/bin/mumble --set QT_QPA_PLATFORM xcb" ] # Run with xwayland to make keybindings work

              old.postFixup;
        });

        discord = prev.discord.override {
          unwrappedDiscord = prev.discord.unwrappedDiscord.overrideAttrs (old: {
            nativeBuildInputs = old.nativeBuildInputs ++ [ final.jq ];
            postInstall = (old.postInstall or "") + ''
              for app in $out/opt/*/; do
                jq --arg root "''${app}modules" '. + { disableUpdater: true, localModulesRoot: $root }' \
                  "$app/resources/build_info.json" > build_info.json
                install -m444 build_info.json "$app/resources/build_info.json"
              done
            '';
          });
        };
      })

      (
        final: prev:
        let
          wrapHome =
            pkg:
            {
              name ? pkg.meta.name or pkg.name,
              executable ? pkg.meta.mainProgram or pkg.name,
            }:
            final.symlinkJoin {
              name = "${name}-wrapped-home";
              paths = [ pkg ];
              buildInputs = [ final.makeWrapper ];

              postBuild = "wrapProgram $out/bin/${executable} --run 'export HOME=\"\${STUBBORN_HOME_DIRECTORY:-$HOME}\"'";
            };
        in
        {
          lmath = wrapHome prev.lmath { };
          cloudflared = wrapHome prev.cloudflared { };
          android-tools = wrapHome prev.android-tools { executable = "adb"; };
          signal-desktop = wrapHome prev.signal-desktop { };
        }
      )
    ];
  };
}
