{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) getExe mkForce;

  port = 50021;
  enginePort = 50022;
in
{
  config = {
    services.japanese-trainer.voicevox = {
      enable = true;
      port = enginePort;
    };

    systemd.services.japanese-trainer.environment.VOICE_URL =
      mkForce "http://127.0.0.1:${toString port}";

    systemd.services.japanese-trainer-voicevox = {
      wantedBy = mkForce [ ];
      unitConfig.StopWhenUnneeded = true;
      serviceConfig.OOMScoreAdjust = 1000;
    };

    systemd.sockets.japanese-trainer-voicevox-proxy = {
      wantedBy = [ "sockets.target" ];
      listenStreams = [ "127.0.0.1:${toString port}" ];
    };

    systemd.services.japanese-trainer-voicevox-proxy = {
      description = "Start VOICEVOX on demand";
      requires = [ "japanese-trainer-voicevox.service" ];
      after = [ "japanese-trainer-voicevox.service" ];
      serviceConfig = {
        Type = "notify";
        DynamicUser = true;
        ExecStartPre = "${getExe pkgs.curl} -sf -o /dev/null --retry 60 --retry-delay 1 --retry-connrefused http://127.0.0.1:${toString enginePort}/version";
        ExecStart = "${config.systemd.package}/lib/systemd/systemd-socket-proxyd --exit-idle-time=10min 127.0.0.1:${toString enginePort}";
      };
    };
  };
}
