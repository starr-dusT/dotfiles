{ ... }:
{
  flake.modules.nixos.gnome-extension-appindicator =
    { pkgs, config, ... }:
    {
      environment.systemPackages = with pkgs; [
        gnomeExtensions.appindicator # Adds AppIndicator, KStatusNotifierItem and legacy Tray icons support to the Shell
      ];
      home-manager.users.${config.preferences.user} =
        { ... }:
        {
          dconf.settings = {
            "org/gnome/shell" = {
              enabled-extensions = [
                "appindicatorsupport@rgcjonas.gmail.com"
              ];
            };
            "org/gnome/shell/extensions/appindicator" = {
              tray-pos = "left";
            };
          };
        };
    };
}
