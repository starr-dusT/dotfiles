{ ... }:
{
  flake.modules.nixos.kestrel =
    { config, ... }:
    let
      user = "${config.preferences.user}";
      additions = [
        "/home/*/.config/sops"
        # Emulator saves (dot-dirs are skipped by the common patterns)
        "/home/*/.es-de/states"
        "/home/*/.es-de/saves"
        "/home/*/.es-de/gamelists"
        "/home/*/.es-de/settings"
        "/home/*/.config/Ryujinx/bis/user"
        "/home/*/.config/Ryujinx/system"
      ];
      excludes = [
        "/home/*/Documents/20-29_hobbies/21_programming" # All code worth saving is version controlled
        "/home/*/Documents/40-49_media/41_video-games/41.01_roms"
        "/home/*/Documents/40-49_media/41_video-games/41.03_retrodeck-files"
      ];
    in
    {
      # Password-less logins for other hosts
      users.users."${user}".openssh.authorizedKeys.keyFiles = [
        ../../../../../secrets/ssh/pubs/torus.pub
        ../../../../../secrets/ssh/pubs/kestrel.pub
      ];

      systemd.tmpfiles.rules = [
        "d /store 0775 ${user} users -" # Directory for backups of other hosts
      ];

      preferences.backup-config = {
        "kestrel-atorus" = {
          path = "ssh://tstarr@torus//engi/store/kestrel.borg";
          remote_path = "borg";
          additionalSources = additions;
          label = "torus";
          additionalExcludes = excludes;
        };
        "kestrel-brsync" = {
          path = "ssh://fm2120@fm2120.rsync.net//data1/home/fm2120/store/kestrel.borg";
          remote_path = "borg1";
          additionalSources = additions;
          label = "rsync";
          additionalExcludes = excludes;
        };
      };
    };
}
