{ ... }:
{
  flake.modules.nixos.gnome-keybinds =
    { config, lib, ... }:
    let
      inherit (builtins) attrNames map;
      inherit (lib.attrsets) mapAttrs' nameValuePair;
      generate_custom_keybindings =
        binds:
        {
          "org/gnome/settings-daemon/plugins/media-keys" = {
            custom-keybindings = map (
              name: "/org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/${name}/"
            ) (attrNames binds);
          };
        }
        // mapAttrs' (
          name: nameValuePair "org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/${name}"
        ) binds;
    in
    {
      services.keyd = {
        enable = true;
        keyboards.true = {
          ids = [ "*" ];
          settings = {
            main = {
              capslock = "f12";
            };
            alt = {
              # Use hjkl for arrow keys with alt
              h = "left";
              j = "down";
              k = "up";
              l = "right";
            };
          };
        };
      };

      home-manager.users.${config.preferences.user} =
        { lib, ... }:
        {
          dconf.settings =
            lib.recursiveUpdate
              {

                "org/gnome/mutter/keybindings" = {
                  switch-monitor = [ ];
                  toggle-tiled-left = [ ];
                  toggle-tiled-right = [ ];
                };
                "org/gnome/desktop/wm/preferences" = {
                  focus-mode = "click";
                  num-workspaces = 5;
                };
                "org/gnome/shell/keybindings" = {
                  switch-to-application-1 = [ ];
                  switch-to-application-2 = [ ];
                  switch-to-application-3 = [ ];
                  switch-to-application-4 = [ ];
                  switch-to-application-5 = [ ];
                  switch-to-application-6 = [ ];
                  switch-to-application-7 = [ ];
                  switch-to-application-8 = [ ];
                  switch-to-application-9 = [ ];
                  open-new-window-application-1 = [ "<Shift>F1" ];
                  open-new-window-application-2 = [ "<Shift>F2" ];
                  open-new-window-application-3 = [ "<Shift>F3" ];
                  open-new-window-application-4 = [ "<Shift>F4" ];
                  open-new-window-application-5 = [ "<Shift>F5" ];
                  open-new-window-application-6 = [ ];
                  open-new-window-application-7 = [ ];
                  open-new-window-application-8 = [ ];
                  open-new-window-application-9 = [ ];
                  toggle-application-view = [ ];
                  toggle-quick-settings = [ "<Super>v" ];
                  toggle-message-tray = [ ];
                };
                "org/gnome/settings-daemon/plugins/media-keys" = {
                  play = [ "<Super>p" ];
                  screensaver = [ ];
                  rotate-video-lock-static = [ ];
                };
                "org/gnome/desktop/wm/keybindings" = {
                  switch-to-workspace-1 = [ "<Super>1" ];
                  switch-to-workspace-2 = [ "<Super>2" ];
                  switch-to-workspace-3 = [ "<Super>3" ];
                  switch-to-workspace-4 = [ "<Super>4" ];
                  switch-to-workspace-5 = [ "<Super>5" ];
                  move-to-workspace-1 = [ "<Shift><Super>1" ];
                  move-to-workspace-2 = [ "<Shift><Super>2" ];
                  move-to-workspace-3 = [ "<Shift><Super>3" ];
                  move-to-workspace-4 = [ "<Shift><Super>4" ];
                  move-to-workspace-5 = [ "<Shift><Super>5" ];
                  close = [ "<Super>d" ];
                  toggle-fullscreen = [ "<Super>f" ];
                  toggle-maximized = [ "<Super>t" ];
                  move-to-side-n = [ "<Super>k" ];
                  move-to-side-s = [ "<Super>j" ];
                  move-to-side-e = [ "<Super>l" ];
                  move-to-side-w = [ "<Super>h" ];
                  move-to-center = [ "<Super>c" ];
                  move-to-monitor-left = [ "<Super><Shift>h" ];
                  move-to-monitor-right = [ "<Super><Shift>l" ];
                  panel-run-dialog = [ "<Super>r" ];
                  toggle-on-all-workspaces = [ "<Super>s" ];
                  toggle-above = [ "<Super>a" ];
                  switch-windows = [
                    "<Super>Tab"
                    "<Alt>Tab"
                  ];
                  switch-windows-backward = [
                    "<Super><Shift>Tab"
                    "<Alt><Shift>Tab"
                  ];
                  switch-applications = [ ];
                  switch-applications-backward = [ ];
                  switch-group = [ ];
                  switch-group-backward = [ ];
                  minimize = [ ];
                };
              }
              (generate_custom_keybindings {
                "1" = {
                  binding = "<Super><Control>d";
                  command = "display-switch -p kestrel-desktop";
                  name = "Kestrel display at Desk";
                };
                "2" = {
                  binding = "<Super><Control>l";
                  command = "display-switch -p kestrel-living";
                  name = "Kestrel display in Living Room";
                };
                "3" = {
                  binding = "<Super>o";
                  command = "loginctl lock-session";
                  name = "Lock screen";
                };
              });
        };
    };
}
