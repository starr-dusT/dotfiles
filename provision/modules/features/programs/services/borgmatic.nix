{ ... }:
{
  flake.modules.nixos.borgmatic =
    {
      lib,
      pkgs,
      config,
      ...
    }:
    let
      user = "${config.preferences.user}";
      hostname = "${config.preferences.hostname}";
      common_sources = [
        "/home/${user}"
      ];
      common_excludes = [
        "home/*/Downloads"
        "home/*/Temp"
        # Common programming venvs
        "**/node_modules"
        "**/bower_components"
        "**/_build"
        "**/.tox"
        "**/venv"
        "**/.venv"
      ];
    in
    {
      environment.systemPackages = with pkgs; [
        xxhash # Extremely fast hash algorithm
        borgbackup # Deduplicating backup program
      ];

      # Password-less login for root
      programs.ssh.extraConfig = ''
        Host fm2120.rsync.net
          AddressFamily inet
          AddKeysToAgent yes
          IdentityFile /run/agenix/borg/rsync/id_rsa

        Host *
          AddKeysToAgent yes
          IdentityFile /run/agenix/ssh/${hostname}
      '';

      age.secrets."borg/password".file = ../../../../secrets/borg/password.age;
      age.secrets."borg/rsync/id_rsa" = {
        file = ../../../../secrets/borg/rsync/id_rsa.age;
        owner = "${user}";
        group = "users";
      };
      age.secrets."ssh/${hostname}" = {
        file = ../../../../secrets/ssh/${hostname}.age;
        owner = "${user}";
        group = "users";
      };

      services.borgmatic = {
        enable = true;
        configurations = lib.mapAttrs (
          repo: opts:
          {
            repositories = [
              {
                path = opts.path;
                label = opts.label;
              }
            ];
            ssh_command = "ssh -i /run/agenix/borg/rsync/id_rsa -o StrictHostKeyChecking=no";
            encryption_passcommand = "cat /run/agenix/borg/password";
            remote_path = opts.remote_path;

            source_directories = common_sources ++ (opts.additionalSources or [ ]);
            exclude_patterns = common_excludes ++ (opts.additionalExcludes or [ ]);
            patterns = (map (p: "+ fm:${p}") (opts.additionalSources or [ ])) ++ [
              "! fm:/home/*/.?*"
            ];

            archive_name_format = "${hostname}.borg-{now}";
            compression = "zstd,22";
            verbosity = 1;
            keep_daily = 7;
            keep_weekly = 4;
            keep_monthly = 6;

            loki = {
              url = "http://69.69.1.10:3030/loki/api/v1/push";
              labels = {
                job = "borgmatic";
                label = opts.label;
                host = "${hostname}";
              };
            };

            checks = [
              {
                name = "repository";
                frequency = "2 weeks";
              }
              {
                name = "spot";
                count_tolerance_percentage = 10;
                data_sample_percentage = 1;
                data_tolerance_percentage = 0.5;
                xxh64sum_command = "/run/current-system/sw/bin/xxhsum -H64";
              }
            ];
            relocated_repo_access_is_ok = true;
          }
          // lib.optionalAttrs (opts ? commands) { inherit (opts) commands; }
        ) config.preferences.backup-config;
      };

      systemd.timers.borgmatic = {
        timerConfig = {
          OnCalendar = "02:00";
          Persistent = true;
          RandomizedDelaySec = "30m";
        };
      };
    };
}
