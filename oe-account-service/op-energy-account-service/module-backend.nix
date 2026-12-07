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
  # into one -- the key, which spends the wallet, among them -- is a secret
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
  # one assignment per credential of the set, rather than a list written
  # out here, so a deployment, which needs another credential -- the LNBits
  # keys of the lnbits wallet backend, say -- adds it to
  # credentials_locations instead of changing this module
  credentials_filter = lib.concatStringsSep " | "
    (map credential_assignment (builtins.attrNames cfg.credentials_locations));
  inject_credentials = src_file: file: pkgs.writeScriptBin "inject_credentials" ''
    jq ${credentials_rawfiles} '${credentials_filter}' < ${src_file} > ${file}
    '';

  cfg = config.services.op-energy-account-service;
in
{
  options.services.op-energy-account-service = {
    enable = lib.mkEnableOption "op-energy account service";
    db_name = lib.mkOption {
      default = "openergyacc";
      type = lib.types.str;
      example = "openergyacc";
      description = "Database name of the instance";
    };
    db_user = lib.mkOption {
      default = null;
      type = lib.types.str;
      example = "openergy";
      description = "Username to access instance's database";
    };
    credentials_locations = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = {
        DB_PASSWORD_SECRET =  "/etc/nixos/private/OP_ENERGY_ACCOUNT_DB_PASSWORD_SECRET";
        ACCOUNT_TOKEN_ENCRYPTION_PRIVATE_KEY_SECRET = "/etc/nixos/private/OP_ENERGY_ACCOUNT_TOKEN_ENCRYPTION_PRIVATE_KEY_SECRET";
        INTERNAL_SERVICE_SHARED_SECRET_SECRET = "/etc/nixos/private/INTERNAL_SERVICE_SHARED_SECRET";
        SECRET_SALT_SECRET =  "/etc/nixos/private/OP_ENERGY_ACCOUNT_SECRET_SALT_SECRET";
      };
      description = ''
        A set of credentials (by it's name) and file path containing it.
        File path is expected to be only readable by the root user.
        In the usage example, DB_PASSWORD_SECRET will be replaced within config located at
        $OPENERGY_ACCOUNT_SERVICE_CONFIG_FILE with a content of the /etc/nixos/private/DB_PASSWORD_SECRET
        Every name of the set is loaded and written this way, under the name
        without its _SECRET suffix, so a deployment, which needs another
        credential, adds it here. A value, which is not a secret, belongs in
        extraConfig instead, which lands in the world readable store.

        The LNBits keys are credentials and belong here rather than in
        extraConfig: LNBITS_ADMIN_KEY spends the wallet, and a wallet, whose
        spending key every local user can read out of the store, is not the
        service's to spend any more. They are left out of the default, as a
        deployment, which runs the mock wallet, has no such files to load.
        '';
      example = {
        DB_PASSWORD_SECRET =  "/etc/nixos/private/OP_ENERGY_ACCOUNT_DB_PASSWORD_SECRET";
        ACCOUNT_TOKEN_ENCRYPTION_PRIVATE_KEY_SECRET = "/etc/nixos/private/OP_ENERGY_ACCOUNT_TOKEN_ENCRYPTION_PRIVATE_KEY_SECRET";
        INTERNAL_SERVICE_SHARED_SECRET_SECRET = "/etc/nixos/private/INTERNAL_SERVICE_SHARED_SECRET";
        SECRET_SALT_SECRET =  "/etc/nixos/private/SECRET_SALT_SECRET";
        # only where WALLET_BACKEND is lnbits
        LNBITS_INVOICE_KEY_SECRET = "/etc/nixos/private/OP_ENERGY_ACCOUNT_LNBITS_INVOICE_KEY";
        LNBITS_ADMIN_KEY_SECRET = "/etc/nixos/private/OP_ENERGY_ACCOUNT_LNBITS_ADMIN_KEY";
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
        API_HTTP_PORT = 8899;
        PROMETHEUS_PORT = 7899;
        LOG_LEVEL_MIN = "Info";
        SCHEDULER_POLL_RATE_SECS = 10;
        # the service refuses a config, which does not name a wallet, so one
        # is named here. "mock" settles its own invoices and moves no real
        # sats; a deployment, which wants real ones, sets "lnbits" together
        # with the LNBITS_* credentials and STARTING_BALANCE_SATS = 0
        WALLET_BACKEND = "mock";
      };
      example = {
        DB_PORT = 5432;
        DB_HOST = "127.0.0.1";
        API_HTTP_PORT = 8899;
        PROMETHEUS_PORT = 7899;
        LOG_LEVEL_MIN = "Info";
        SCHEDULER_POLL_RATE_SECS = 10;
        # the service refuses a config, which does not name a wallet, so one
        # is named here. "mock" settles its own invoices and moves no real
        # sats; a deployment, which wants real ones, sets "lnbits" together
        # with the LNBITS_* credentials and STARTING_BALANCE_SATS = 0
        WALLET_BACKEND = "mock";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    services.nginx = {
      enable = true;
      appendConfig = lib.mkDefault ''
        worker_processes auto;
        worker_rlimit_nofile 100000;
      '';
      eventsConfig = lib.mkDefault ''
        worker_connections 9000;
        multi_accept on;
      '';
      serverTokens = lib.mkDefault false;
      clientMaxBodySize = lib.mkDefault "10m";
      commonHttpConfig = lib.mkDefault ''
        sendfile on;
        tcp_nopush on;
        tcp_nodelay on;

        server_name_in_redirect off;



        # reset timed out connections freeing ram
        reset_timedout_connection on;
        # maximum time between packets the client can pause when sending nginx any data
        client_body_timeout 10s;
        # maximum time the client has to send the entire header to nginx
        client_header_timeout 10s;
        # timeout which a single keep-alive client connection will stay open
        keepalive_timeout 69s;
        # maximum time between packets nginx is allowed to pause when sending the client data
        send_timeout 69s;

        # number of requests per connection, does not affect SPDY
        keepalive_requests 1337;

        # enable gzip compression
        gzip on;
        gzip_vary on;
        gzip_comp_level 6;
        gzip_min_length 1000;
        gzip_proxied expired no-cache no-store private auth;
        # text/html is always compressed by gzip module
        gzip_types application/javascript application/json application/ld+json application/manifest+json application/x-font-ttf application/x-web-app-manifest+json application/xhtml+xml application/xml font/opentype image/bmp image/svg+xml image/x-icon text/cache-manifest text/css text/plain text/vcard;

        # limit request body size

        # proxy cache
        proxy_cache off;
        proxy_cache_path /var/cache/nginx keys_zone=cache:20m levels=1:2 inactive=600s max_size=500m;

        # exempt localhost from rate limit
        geo $limited_ip {
                default         1;
                127.0.0.1       0;
        }
        map $limited_ip $limited_ip_key {
                1 $binary_remote_addr;
                0 \'\';
        }

        # rate limit requests
        limit_req_zone $limited_ip_key zone=api:5m rate=200r/m;
        limit_req_status 429;

        # rate limit connections
        limit_conn_zone $limited_ip_key zone=websocket:10m;
        limit_conn_status 429;

        # a secret link carries an account's permanent credential in its
        # query string, and the combined format nginx logs by default
        # records $request, which contains one. $uri is the path alone, so a
        # credential, which arrives in a query, is never written down.
        # Declared at the http level because log_format may not appear
        # inside a server block, and applied here so that no vhost built
        # from this config can log one by omission
        # the referer needs the same treatment as the request line. A
        # secret link's own URL is what the browser sends as the referer of
        # every request the page it opened goes on to make, and those are
        # same-origin: Referrer-Policy strict-origin-when-cross-origin
        # sends the full URL for a same-origin request, query and all. The
        # requests for the page's own bundle are made by the parser before
        # any script has run, so stripping the parameter from the address
        # bar does not come soon enough to stop it. Everything from the
        # first "?" onwards is dropped, which is categorical rather than a
        # list of parameter names to keep up to date
        map $http_referer $logged_referer {
                default        $http_referer;
                "~^([^?]*)[?]" $1;
        }

        log_format oe_no_query '$remote_addr - $remote_user [$time_local] '
                               '"$request_method $uri $server_protocol" '
                               '$status $body_bytes_sent '
                               '"$logged_referer" "$http_user_agent"';
        access_log /var/log/nginx/access.log oe_no_query;

        map $http_accept_language $header_lang {
                default en-US;
                ~*^en-US en-US;
                ~*^en en-US;
        }

        map $cookie_lang $lang {
                default $header_lang;
                ~*^en-US en-US;
                ~*^en en-US;
        }
      '';
      virtualHosts.op-energy = {
        extraConfig = ''
          location ^~ /api/v2/account/internal {
                  deny all;
                  return 403;
          }
          location /api/v2/account {
                  limit_req zone=api burst=10 nodelay;
                  proxy_pass http://127.0.0.1:${toString cfg.extraConfig.API_HTTP_PORT}/api/v2/account;
          }
          location /api/v1/account {
                  limit_req zone=api burst=10 nodelay;
                  proxy_pass http://127.0.0.1:${toString cfg.extraConfig.API_HTTP_PORT}/api/v1/account;
          }
          location /api/v1/blocktime {
                  limit_req zone=api burst=10 nodelay;
                  proxy_pass http://127.0.0.1:${toString cfg.extraConfig.API_HTTP_PORT}/api/v1/blocktime;
          }
          location /api/v2/strikes/blockrate {
                  limit_req zone=api burst=10 nodelay;
                  proxy_pass http://127.0.0.1:${toString cfg.extraConfig.API_HTTP_PORT}/api/v2/strikes/blockrate;
          }
        '';
      };
    };

    nixpkgs.overlays = [
      op-energy-overlay # add op-energy-backend into context
    ];
    environment.systemPackages = [ pkgs.op-energy-api pkgs.op-energy-account-service ];
    # enable postgresql and declare op-energy DB
    services.postgresql = {
      enable = true;
      ensureDatabases = [ "${cfg.db_name}" ];
      ensureUsers =
        [ { name = "${cfg.db_user}"; }
        ];
    };
    users.users.op-energy-account =
      {
        isNormalUser = true;
        group = "op-energy-account";
        createHome = true;
      };
    users.groups.op-energy-account =
      {
      };
    systemd.services = {
      postgresql-op-energy-account-users = {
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
          gnused postgresql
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
          cat "${initial_script cfg}" \
            | sed "s|DB_PASSWORD_SECRET|$(cat $CREDENTIALS_DIRECTORY/DB_PASSWORD_SECRET)|g" \
            | psql 2>/dev/null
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
      op-energy-account-service =
      let
        composed_config = cfg.extraConfig // {
          DB_USER = cfg.db_user;
          DB_NAME = cfg.db_name;
        };
        openergy_config = pkgs.writeText "op-energy-account-service-config.json"
                          (builtins.toJSON composed_config);
      in {
        wantedBy = [ "multi-user.target" ];
        after = [
          "network-online.target"
          "postgresql.service"
          "postgresql-op-energy-account-users.service"
        ];
        requires = [
          "postgresql.service"
          "network-online.target"
          "postgresql-op-energy-account-users.service"
          ];
        serviceConfig = {
          Type = "simple";
          Restart = "always"; # we want to keep service always running, especially, now development instance is relying on ssh tunnel which can restart as well leading to op-energy restart as well
          RestartSec = "10s";
          LoadCredential =
            lib.mapAttrsToList (name: path: "${name}:${path}")
              cfg.credentials_locations;
          User =  "op-energy-account";
          Group = "op-energy-account";
        };
        path = with pkgs; [
          pkgs.op-energy-account-service jq
        ];
        script = ''
          set -ex
          mkdir -p ~/.op-energy-account || true
          rm -f ~/.op-energy-account/config.json || true
          ${inject_credentials openergy_config "~/.op-energy-account/config.json"}/bin/inject_credentials
          chmod og-rwx ~/.op-energy-account/config.json
          OPENERGY_ACCOUNT_SERVICE_CONFIG_FILE=~/.op-energy-account/config.json \
            op-energy-account-service +RTS -c -N -s
        '';
      };
    };
  };
}
