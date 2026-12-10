{
  inputs,
  infra,
  lib,
  config,
  pkgs,
  ...
}:
let
  inherit (lib) concatMapStringsSep splitString mkAfter mkForce;

  basedn = concatMapStringsSep "," (dc: "dc=${dc}") (splitString "." infra.kanidm.domain);
in
{
  imports = [
    inputs.nixos-mailserver.nixosModules.default
  ];

  config = {
    meow.impermanence.directories = [
      { path = "/var/lib/postgresql"; }
      { path = "/var/lib/dovecot"; }
      { path = "/var/lib/postfix"; }
      { path = "/var/lib/opendkim"; }
      { path = "/var/spool/mail"; }
      { path = "/var/cache/knot-resolver"; }
      { path = "/var/lib/rspamd"; }
    ];

    mailserver =
      let
        p = dir: "${config.meow.impermanence.persist}/${dir}";
      in
      {
        enable = true;

        storage.path = p "mail/vmail";
        dkim.keyDirectory = p "mail/dkim";
        indexDir = p "mail/index";

        stateVersion = 4;

        fqdn = "mail.meowcloud.net";
        x509.useACMEHost = config.mailserver.fqdn;
        domains = [ "meowcloud.net" ];

        # kanidm ldap on this host, users log in with their kanidm name and an application password
        ldap =
          let
            gated = filter: "(&(class=person)(memberof=mail_users)${filter})";
          in
          {
            enable = true;
            uris = [ "ldaps://${infra.kanidm.domain}:3636" ];
            bind = {
              dn = "dn=token";
              passwordFile = config.sops.secrets.kanidm_mail_ldap.path;
            };
            base = basedn;
            attributes = {
              uuid = "uuid";
              username = "name";
              mail = "mail";
            };
            dovecot.userFilter = gated "(|(mail=%{user})(name=%{user}))";
            postfix.filter = gated "(mail=%s)";
          };
      };

    # kanidm only routes binds of the app dn to application passwords, the linked group gates access
    services.dovecot2.settings."passdb ldap".bind_userdn = "name=%{user | username},app=mail,${basedn}";

    # ldap only listens locally, the cert is for the public name
    networking.hosts."127.0.0.1" = [ infra.kanidm.domain ];

    meow.sops.enableSecrets = [ "kanidm_mail_ldap" ];
    # postfix-setup bakes the password into /run/postfix, it won't rerun on its own
    sops.secrets.kanidm_mail_ldap.restartUnits = [
      "postfix-setup.service"
      "postfix.service"
      "dovecot.service"
    ];
    meow.server.certificates = [ config.mailserver.fqdn ];

    # dovecot accepts both name and mail as the login, so both have to own the sender address
    systemd.services.postfix-setup.preStart = mkAfter ''
      sed -i 's/^result_attribute = name$/result_attribute = name, mail/' /run/postfix/ldap-sender-login-map.cf
    '';

    services.postfix.settings.main = {
      relayhost = [ "[mail.smtp2go.com]:587" ];
      smtp_sasl_auth_enable = true;
      smtp_sasl_password_maps = "texthash:${config.sops.secrets.smtp2go.path}";
      smtp_sasl_security_options = "noanonymous";
      smtp_sasl_tls_security_options = "noanonymous";
      # everything goes through the relay, dane from tlspol is pointless and would allow plaintext auth
      smtp_tls_security_level = mkForce "encrypt";
    };

    meow.server.reverseProxy.${config.mailserver.fqdn} = "http://127.0.0.1:1323";

    services.alps = {
      enable = true;
      # this is some stupid alps design, it doesn't look at the proxy headers
      package = pkgs.alps.overrideAttrs (old: {
        postPatch = (old.postPatch or "") + ''
          substituteInPlace context.go \
            --replace-fail 'return c.Request.TLS != nil' \
              'return c.Request.TLS != nil || c.Request.Header.Get("X-Forwarded-Proto") == "https"'
        '';
      });
      settings = {
        server = {
          addr = "127.0.0.1:1323";
          debug = false;
          trusted_proxies = [ "127.0.0.1/32" ];
        };
        logging.format = "json";
        provider = {
          type = "imap";
          imap.server = "imaps://${config.mailserver.fqdn}:993";
        };
        smtp.server = "smtps://${config.mailserver.fqdn}:465";
        plugin = {
          base.enabled = true;
          caldav.enabled = false;
          carddav.enabled = false;
          managesieve.enabled = false;
          gpg.enabled = false;
          password.enabled = false;
        };
      };
    };
  };
}
