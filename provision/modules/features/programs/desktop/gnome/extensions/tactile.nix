{ ... }:
{
  flake.modules.nixos.gnome-extension-tactile =
    { pkgs, config, ... }:
    {
      environment.systemPackages = with pkgs; [
        gnomeExtensions.tactile # Tile windows on a custom grid using your keyboard
      ];
      home-manager.users.${config.preferences.user} =
        { ... }:
        {
          dconf.settings = {
            "org/gnome/shell" = {
              enabled-extensions = [
                "tactile@lundal.io"
              ];
            };
            "org/gnome/shell/extensions/tactile" = {
              show-tiles = [ "<Super>i" ];
              next-monitor = [ "<Super><Shift>i" ];
              use-accent-color = true;
              gap-size = 0;
            };
          };
        };
    };
}
