{
  lib,
  buildFHSEnv,
  fetchzip,
  writeText,
  writeTextDir,
  writeShellScript,
  linkFarm,
  coreutils,
  dbus,
  xdg-desktop-portal,
  xdg-desktop-portal-gtk,
}:
let
  version = "0.24.6";

  photocraft = fetchzip {
    url = "https://github.com/storytold/photocraft/releases/download/v${version}/photocraft-${version}-linux-x86_64.tar.gz";
    hash = "sha256-CP8ulqBa3bk16ILu6sNMAKtPX0qTc/fI7kWvO+iAB0U=";
  };

  inherit (lib) getExe';

  # private bus + portal with the gtk filechooser, nautilus segfaults on x11 parent windows
  # photocraft has to stay on x11 for tablet input, winit falls back to it without the wayland vars
  portalServices = linkFarm "photocraft-portal-services" {
    "org.freedesktop.portal.Desktop.service" =
      "${xdg-desktop-portal}/share/dbus-1/services/org.freedesktop.portal.Desktop.service";
    "org.freedesktop.impl.portal.desktop.gtk.service" =
      "${xdg-desktop-portal-gtk}/share/dbus-1/services/org.freedesktop.impl.portal.desktop.gtk.service";
  };

  portalConf = writeTextDir "xdg-desktop-portal/portals.conf" ''
    [preferred]
    default=gtk
  '';

  busConf = writeText "photocraft-bus.conf" ''
    <!DOCTYPE busconfig PUBLIC "-//freedesktop//DTD D-Bus Bus Configuration 1.0//EN"
     "http://www.freedesktop.org/standards/dbus/1.0/busconfig.dtd">
    <busconfig>
      <type>session</type>
      <listen>unix:tmpdir=/tmp</listen>
      <auth>EXTERNAL</auth>
      <servicedir>${portalServices}</servicedir>
      <policy context="default">
        <allow send_destination="*" eavesdrop="true"/>
        <allow eavesdrop="true"/>
        <allow own="*"/>
      </policy>
    </busconfig>
  '';

  run = writeShellScript "photocraft-run" ''
    export XDG_CONFIG_DIRS=${portalConf}:''${XDG_CONFIG_DIRS:-/etc/xdg}
    exec ${getExe' dbus "dbus-run-session"} --config-file=${busConf} -- ${getExe' coreutils "env"} -u WAYLAND_DISPLAY -u WAYLAND_SOCKET ${photocraft}/bin/photocraft "$@"
  '';
in
buildFHSEnv {
  pname = "photocraft";
  inherit version;
  passthru.src = photocraft;

  targetPkgs =
    pkgs: with pkgs; [
      glibc.bin
      glib
      gtk3
      dbus
      libxkbcommon
      libGL
      wayland
      libx11
      libxcursor
      libxrandr
      libxi
      libxcb
    ];

  extraInstallCommands = ''
    cp -r ${photocraft}/share $out/
  '';

  runScript = run;
}
