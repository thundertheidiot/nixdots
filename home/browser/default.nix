{
  inputs,
  mlib,
  lib,
  config,
  osConfig,
  pkgs,
  ...
}:
let
  inherit (mlib) mkEnOpt mkEnOptTrue;
  inherit (lib)
    mkIf
    mkMerge
    mapAttrs
    recursiveUpdate
    ;

  cfg = config.mHome.browser;
in
{
  options = {
    mHome.browser = {
      firefox = {
        enable = mkEnOpt "Firefox";
        defaults = mkEnOptTrue "Default tweaks";
      };
    };
  };

  config =
    let
      defaultExtensions = import ./extensions.nix;
      engines = import ./search.nix;

      commonPolicies = {
        DisableAppUpdate = true;
        DisableTelemetry = true;
        DisableFirefoxStudies = true;
        DontCheckDefaultBrowser = true;

        FirefoxSuggest = {
          WebSuggestions = false;
          SponsoredSuggestions = false;
          ImproveSuggest = false;
        };
      };

      dashboard = "https://${osConfig.meow.dns.names.dashboard}";

      policies = {
        ExtensionSettings = mapAttrs (_: v: {
          installation_mode = "force_installed";
          install_url = v;
          private_browsing = true;
        }) defaultExtensions;

        # new tab override reads its settings from managed storage
        "3rdparty".Extensions."newtaboverride@agenedia.com" = {
          type = "custom_url";
          url = dashboard;
          # focus the page so the dashboard's search box takes typing
          focus_website = true;
        };

        Homepage.URL = dashboard;
      };

      search = {
        force = true;
        default = "ddg";
        privateDefault = "ddg";
        inherit engines;
      };
    in
    (mkMerge [
      (mkIf cfg.firefox.enable {
        programs.firefox = {
          enable = true;
          package = pkgs.firefox;

          policies = recursiveUpdate commonPolicies {
            # firefox color for style
            ExtensionSettings."FirefoxColor@mozilla.com" = {
              installation_mode = "force_installed";
              install_url = "https://addons.mozilla.org/firefox/downloads/latest/firefox-color/addon-4757633-latest.xpi";
              private_browsing = true;
            };
          };

          profiles."nix-managed" = {
            id = 0;

            settings = {
              "privacy.trackingprotection.enabled" = true;
              "privacy.trackingprotection.socialtracking.enabled" = true;
              "dom.webgpu.enabled" = true;
              "browser.contentblocking.category" = "strict";
            };

            extensions.force = true;
          };
        };
      })
      (mkIf cfg.firefox.defaults {
        xdg.mimeApps = {
          enable = true;
          defaultApplications = {
            "x-scheme-handler/http" = [ "firefox.desktop" ];
            "x-scheme-handler/https" = [ "firefox.desktop" ];
          };
        };

        programs.firefox = {
          inherit policies;

          profiles."nix-managed" = {
            inherit search;
          };
        };
      })
    ]);
}
