{ ... }:
{
  flake.modules.nixos.gnome-extension-alphagrid =
    { pkgs, config, ... }:
    {
      environment.systemPackages = with pkgs; [
        gnomeExtensions.alphabetical-app-grid # Alphabetically order the app grid and folders
      ];
      home-manager.users.${config.preferences.user} =
        { ... }:
        {
          dconf.settings = {
            "org/gnome/shell" = {
              enabled-extensions = [
                "AlphabeticalAppGrid@stuarthayhurst"
              ];
            };
          };
        };
    };
}
