{ ... }:
{
  flake.modules.nixos.gnome-extension-setpanelmonitor =
    { pkgs, config, ... }:
    {
      environment.systemPackages = with pkgs; [
        gnome-set-panel-monitor # Set monitor for panel to appear on
      ];
      home-manager.users.${config.preferences.user} =
        { ... }:
        {
          dconf.settings = {
            "org/gnome/shell" = {
              enabled-extensions = [
                "gnome-shell-extension-set-panel-monitor@tstarr.us"
              ];
            };
          };
        };
    };
}
