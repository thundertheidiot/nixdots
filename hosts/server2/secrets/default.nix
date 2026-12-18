{ ... }: {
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

      meowbot_token = {
        sopsFile = ./meowbot_token;
        format = "binary";
      };

      meowbot_navidrome_token = {
        sopsFile = ./meowbot_navidrome_token;
        format = "binary";
      };
    };
  };
}
