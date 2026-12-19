{ pkgs, lib, ... }:
let
  inherit (lib) getExe;
in
{
  config.environment.systemPackages = [
    (pkgs.writeShellApplication {
      name = "bettervr";
      runtimeInputs = [ pkgs.xmlstarlet ];
      text = ''
        wiiu="$HOME/Games/roms/wiiu"
        settings="''${XDG_CONFIG_HOME:-$HOME/.config}/Cemu/settings_bettervr.xml"

        # an existing settings file also skips the first start wizard
        if [ ! -f "$settings" ]; then
          mkdir -p "$(dirname "$settings")"
          echo '<?xml version="1.0" encoding="UTF-8"?><content/>' > "$settings"
        fi

        xmlstarlet ed -L \
          -d /content/mlc_path -d /content/GamePaths \
          -s /content -t elem -n mlc_path -v "$wiiu/mlc01" \
          -s /content -t elem -n GamePaths \
          -s /content/GamePaths -t elem -n Entry -v "$wiiu" \
          "$settings"

        exec ${getExe pkgs.mpkgs.bettervr} "$@"
      '';
    })
  ];
}
