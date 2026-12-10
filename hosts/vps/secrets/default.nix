{ ... }: {
  config = {
    sops.secrets = {
      root_passwd = {
        sopsFile = ./root_passwd;
        format = "binary";
        neededForUsers = true;
      };

      coturn_secret = {
        sopsFile = ./coturn-secret;
        owner = "turnserver";
        group = "turnserver";
        mode = "0440";
        format = "binary";
      };

      # forgejo_postgres = {
      #   sopsFile = ./forgejo-postgres;
      #   owner = "forgejo";
      #   group = "forgejo";
      #   mode = "0440";
      #   format = "binary";
      # };

      smtp2go = {
        sopsFile = ./smtp2go;
        format = "binary";
        owner = "postfix";
        restartUnits = [ "postfix.service" ];
      };

      glance_env = {
        sopsFile = ./glance.env;
        format = "dotenv";
      };

      freshrss_db_password = {
        sopsFile = ./freshrss;
        format = "binary";
      };

      matrix_registration_token = {
        sopsFile = ./matrix_registration_token;
        format = "binary";
      };

      mautrix_whatsapp_env = {
        sopsFile = ./mautrix_whatsapp.env;
        format = "dotenv";
      };

      vaultwarden_env = {
        sopsFile = ./vaultwarden.env;
        format = "dotenv";
      };

      kissasome_env = {
        sopsFile = ./kissasome.env;
        format = "dotenv";
      };

      urlwatch_urls = {
        sopsFile = ./urlwatch_urls.yaml;
        format = "yaml";
        key = "";
      };

      urlwatch_config = {
        sopsFile = ./urlwatch_config.yaml;
        format = "yaml";
        key = "";
      };
    };
  };
}
