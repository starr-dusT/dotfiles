{ ... }:
{
  # Push every new store path to the attic cache on vortex k3s
  flake.modules.nixos.attic-watch-store =
    { config, pkgs, ... }:
    {
      age.secrets."attic/push-token".file = ../../../../secrets/attic/push-token.age;

      systemd.services.attic-watch-store = {
        wantedBy = [ "multi-user.target" ];
        wants = [ "network-online.target" ];
        after = [ "network-online.target" ];
        path = [ pkgs.attic-client ];
        environment.XDG_CONFIG_HOME = "/run/attic-watch-store";
        script = ''
          attic login vortex http://attic.vortex-1.lan "$(cat "$CREDENTIALS_DIRECTORY/token")"
          exec attic watch-store vortex:fleet
        '';
        serviceConfig = {
          DynamicUser = true;
          RuntimeDirectory = "attic-watch-store";
          LoadCredential = "token:${config.age.secrets."attic/push-token".path}";
          # Cluster may be down or still booting
          Restart = "always";
          RestartSec = 30;
        };
      };
    };
}
