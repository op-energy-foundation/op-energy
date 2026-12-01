{ GIT_COMMIT_HASH}:
args@{config, pkgs, options, lib, ...}:
let
  op-energy-overlay = (import ../../overlay.nix) { GIT_COMMIT_HASH = GIT_COMMIT_HASH; };
  initial_script = cfg:
    pkgs.writeText "initial_script.sql" ''
    do
    $$
    begin
      if not exists (select * from pg_user where usename = '${cfg.db_user}') then
        CREATE USER ${cfg.db_user} WITH PASSWORD 'DB_PASSWORD_SECRET';
      end if;
      ALTER USER ${cfg.db_user} WITH PASSWORD 'DB_PASSWORD_SECRET';
      GRANT ALL PRIVILEGES ON DATABASE ${cfg.db_name} TO ${cfg.db_user};
      ALTER DATABASE ${cfg.db_name} OWNER TO ${cfg.db_user};
    end
    $$
    ;
  '';
  # the config key, which a credential is written to: the name without its
  # _SECRET suffix, which is what credentials_locations below promises.
  #
  # The value is handed to jq with --rawfile rather than written into the
  # filter: a filter is an argument, and the arguments of a running process
  # are readable by any local user through /proc, so a secret substituted
  # into one -- the token of the telegram bot among them -- is a secret
  # every account on the host can read. --rawfile has jq open the file
  # itself, which systemd has already restricted to this unit. The trailing
  # newline a credential file ends with is dropped, as the value is the key
  credential_assignment = name:
    let key = lib.removeSuffix "_SECRET" name;
    in ".${key} = ($" + key + " | rtrimstr(\"\\n\"))";
  credential_rawfile = name:
    "--rawfile ${lib.removeSuffix "_SECRET" name} \"$CREDENTIALS_DIRECTORY/${name}\"";
  credentials_rawfiles = lib.concatStringsSep " "
    (map credential_rawfile (builtins.attrNames cfg.credentials_locations));
  # one assignment per credential of the set, rather than a list written out
  # here, so a deployment, which needs another credential -- the token of the
  # telegram bot, which mirrors the trade chat, say -- adds it to
  # credentials_locations instead of changing this module
  credentials_filter = lib.concatStringsSep " | "
    (map credential_assignment (builtins.attrNames cfg.credentials_locations));
  inject_credentials = src_file: file: pkgs.writeScriptBin "inject_credentials" ''
    jq ${credentials_rawfiles} '${credentials_filter}' < ${src_file} > ${file}
    '';

  cfg = config.services.op-energy-offer-service;
in
{
  options.services.op-energy-offer-service = {
    enable = lib.mkEnableOption "op-energy offer service";
    db_name = lib.mkOption {
      default = "openergyoffer";
      type = lib.types.str;
      example = "openergyoffer";
      description = "Database name of the instance";
    };
    db_user = lib.mkOption {
      default = null;
      type = lib.types.str;
      example = "openergyoffer";
      description = "Username to access instance's database";
    };
    credentials_locations = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = {
        DB_PASSWORD_SECRET = "/etc/nixos/private/OP_ENERGY_OFFER_DB_PASSWORD_SECRET";
        INTERNAL_SERVICE_SHARED_SECRET_SECRET = "/etc/nixos/private/INTERNAL_SERVICE_SHARED_SECRET";
      };
      description = ''
        A set of credentials (by it's name) and file path containing it.
        File path is expected to be only readable by the root user.
        In the usage example, DB_PASSWORD_SECRET will be replaced within config located at
        $OPENERGY_OFFER_SERVICE_CONFIG_FILE with a content of the /etc/nixos/private/DB_PASSWORD_SECRET
        '';
      example = {
        DB_PASSWORD_SECRET = "/etc/nixos/private/OP_ENERGY_OFFER_DB_PASSWORD_SECRET";
        INTERNAL_SERVICE_SHARED_SECRET_SECRET = "/etc/nixos/private/INTERNAL_SERVICE_SHARED_SECRET";
      };
    };
    extraConfig = lib.mkOption {
      type = lib.types.attrsOf (lib.types.oneOf [ lib.types.str lib.types.int ]);
      description = ''
        additional options to include into config file
      '';
      default = {
          DB_PORT = 5432;
          DB_HOST = "127.0.0.1";
          API_HTTP_PORT = 8909;
          PROMETHEUS_PORT = 7909;
          LOG_LEVEL_MIN = "Info";
          SCHEDULER_POLL_RATE_SECS = 10;
          ACCOUNT_SERVICE_API_URL = "http://127.0.0.1:8899";
      };
      example = {
          DB_PORT = 5432;
          DB_HOST = "127.0.0.1";
          API_HTTP_PORT = 8909;
          PROMETHEUS_PORT = 7909;
          LOG_LEVEL_MIN = "Info";
          SCHEDULER_POLL_RATE_SECS = 10;
          ACCOUNT_SERVICE_API_URL = "http://127.0.0.1:8899";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    nixpkgs.overlays = [
      op-energy-overlay
    ];
    environment.systemPackages = [ pkgs.op-energy-api pkgs.op-energy-offer-service ];
    services.postgresql = {
      enable = true;
      ensureDatabases = [ "${cfg.db_name}" ];
      ensureUsers =
        [ { name = "${cfg.db_user}"; }
        ];
    };
    users.users.op-energy-offer =
      {
        isNormalUser = true;
        group = "op-energy-offer";
        createHome = true;
      };
    users.groups.op-energy-offer =
      {
      };
    systemd.services = {
      postgresql-op-energy-offer-users = {
        wantedBy = [ "multi-user.target" ];
        after = [
          "postgresql.service"
        ];
        requires = [
          "postgresql.service"
        ];
        serviceConfig = {
          Type = "simple";
          LoadCredential =
            [ "DB_PASSWORD_SECRET:${cfg.credentials_locations.DB_PASSWORD_SECRET}"
            ];
          User = "postgres";
          Group = "postgres";
        };
        path = with pkgs; [
          gawk postgresql
        ];
        preStart = let
          iteration = pkgs.writeScriptBin "iteration" ''
          # create database if not exist. we can't use services.mysql.ensureDatabase/initialDatase here the latter
          # will not use schema and the former will only affects the very first start of mariadb service, which is not idemponent
          if [ ! "$(psql -l -x --csv | grep 'Name,${cfg.db_name}' --count)" == "1" ]; then
            ( echo 'CREATE DATABASE ${cfg.db_name};'
              echo '\c ${cfg.db_name};'
            ) | psql
          fi
          # the password is read with the shell's own read, which is a
          # builtin -- so it is not an argument of any process, for the
          # reason credential_assignment above gives: the arguments of a
          # running process are readable by any local user through /proc.
          # It is handed to awk in the environment, which only this user
          # and root can read
          IFS= read -r DB_PASSWORD_VALUE \
            < "$CREDENTIALS_DIRECTORY/DB_PASSWORD_SECRET"
          export DB_PASSWORD_VALUE
          # substituted by position and not by a pattern. A password is
          # whatever the deployment chose, and sed read it as part of its
          # own program: "p@ss|word" closed the s|| expression and an
          # ampersand or a backslash in it stood for something else again,
          # so the filter either failed or set a different password than
          # the one in the credential. index and substr give it no meaning
          # at all.
          #
          # The single quotes are doubled because the value lands inside a
          # quoted SQL string, where one quote would end it. The quote
          # itself is built with sprintf, as a literal pair of them cannot
          # be written in this nix string
          awk '
            BEGIN {
              pw = ENVIRON["DB_PASSWORD_VALUE"]
              q = sprintf("%c", 39)
              gsub(q, q q, pw)
              name = "DB_PASSWORD_SECRET"
            }
            {
              line = $0
              out = ""
              while ((i = index(line, name)) > 0) {
                out = out substr(line, 1, i - 1) pw
                line = substr(line, i + length(name))
              }
              print out line
            }
          ' "${initial_script cfg}" \
            | psql 2>/dev/null
          unset DB_PASSWORD_VALUE
          for tbl in `psql -qAt -c "select tablename from pg_tables where schemaname = 'public';" ${cfg.db_name}` ; do
            psql -c "alter table \"$tbl\" owner to ${cfg.db_user}" ${cfg.db_name}
          done
          for tbl in `psql -qAt -c "select sequence_name from information_schema.sequences where sequence_schema = 'public';" ${cfg.db_name}` ; do
            psql -c "alter sequence \"$tbl\" owner to ${cfg.db_user}" ${cfg.db_name}
          done
          for tbl in `psql -qAt -c "select table_name from information_schema.views where table_schema = 'public';" ${cfg.db_name}` ; do
            psql -c "alter view \"$tbl\" owner to ${cfg.db_user}" ${cfg.db_name}
          done
        '';
        in ''
          COUNT=0
          MAX_COUNT=10
          while [ "$COUNT" -lt "$MAX_COUNT" ]; do
            ${iteration}/bin/iteration && exit 0 || {
              sleep 1s
              COUNT=$(( $COUNT + 1 ))
            }
          done
          echo "was not able to update DB user and passwords"
          exit 1
        '';
        script = "exit 0";
      };
      op-energy-offer-service =
      let
        composed_config = cfg.extraConfig // {
          DB_USER = cfg.db_user;
          DB_NAME = cfg.db_name;
        };
        openergy_config = pkgs.writeText "op-energy-offer-service-config.json"
                            (builtins.toJSON composed_config);
      in {
        wantedBy = [ "multi-user.target" ];
        after = [
          "network-online.target"
          "postgresql.service"
          "postgresql-op-energy-offer-users.service"
        ];
        requires = [
          "postgresql.service"
          "network-online.target"
          "postgresql-op-energy-offer-users.service"
          ];
        serviceConfig = {
          Type = "simple";
          Restart = "always";
          RestartSec = "10s";
          # loaded from the same attrset the filter above is built from, so
          # a credential cannot be written into the config without systemd
          # having been asked for it
          LoadCredential =
            lib.mapAttrsToList (name: path: "${name}:${path}")
              cfg.credentials_locations;
          User =  "op-energy-offer";
          Group = "op-energy-offer";
        };
        path = with pkgs; [
          pkgs.op-energy-offer-service jq
        ];
        script = ''
          set -ex
          mkdir -p ~/.op-energy-offer || true
          rm -f ~/.op-energy-offer/config.json || true
          ${inject_credentials openergy_config "~/.op-energy-offer/config.json"}/bin/inject_credentials
          chmod og-rwx ~/.op-energy-offer/config.json
          OPENERGY_OFFER_SERVICE_CONFIG_FILE=~/.op-energy-offer/config.json \
            op-energy-offer-service +RTS -c -N -s
        '';
      };
    };
  };
}
