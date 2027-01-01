{ config, ... }: {
  config = {
    sops.secrets = {
      homepage_env = {
        sopsFile = ./homepage.env;
        format = "dotenv";
      };

      navidrome_env = {
        sopsFile = ./navidrome.env;
        format = "dotenv";
      };

      kavita_token_key = {
        sopsFile = ./kavita_token_key;
        format = "binary";
      };

      soulbeet_env = {
        sopsFile = ./soulbeet.env;
        format = "dotenv";
      };

      home_assistant_secrets = {
        sopsFile = ./home-assistant.yaml;
        format = "yaml";
      };

      jellyfin_api_key = {
        sopsFile = ./jellyfin.yaml;
        format = "yaml";
        key = "api-key";
      };

      jellyfin_admin_password = {
        sopsFile = ./jellyfin.yaml;
        format = "yaml";
        key = "admin-password";
      };

      japanese_trainer_oidc = {
        sopsFile = ./japanese-trainer.yaml;
        format = "yaml";
        key = "oidc";
        owner = "kanidm";
        restartUnits = [ "japanese-trainer.service" ];
      };

      japanese_trainer_mcp = {
        sopsFile = ./japanese-trainer.yaml;
        format = "yaml";
        key = "mcp";
        restartUnits = [ "japanese-trainer.service" ];
      };

      # albedo proxy reads its key from here
      albedo_proxy_key = {
        sopsFile = ./japanese-trainer.yaml;
        format = "yaml";
        key = "albedo-proxy";
        owner = config.meow.user;
        restartUnits = [ "japanese-trainer.service" ];
      };

      albedo_daemon_token = {
        sopsFile = ./albedo_daemon_token;
        format = "binary";
        restartUnits = [ "japanese-trainer.service" ];
      };

      anki_sync_password = {
        sopsFile = ./anki_sync_password;
        format = "binary";
        restartUnits = [ "anki-sync-server.service" ];
      };

      harmonia_key = {
        sopsFile = ./harmonia_key;
        format = "binary";
      };

      spindle_key = {
        sopsFile = ./spindle_key;
        format = "binary";
      };

      meowbot_token = {
        sopsFile = ./meowbot_token;
        format = "binary";
      };

      notify_system = {
        sopsFile = ./notify_system;
        format = "binary";
        restartUnits = [ "meowbot.service" ];
      };

      meowbot_navidrome_token = {
        sopsFile = ./meowbot_navidrome_token;
        format = "binary";
      };
    };
  };
}
