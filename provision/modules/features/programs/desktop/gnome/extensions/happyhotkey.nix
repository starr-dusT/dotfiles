{ ... }:
{
  flake.modules.nixos.gnome-extension-happyhotkey =
    { pkgs, config, ... }:
    {
      environment.systemPackages = with pkgs; [
        gnomeExtensions.happy-appy-hotkey # Assign hotkeys to applications to give them focus or launch them
      ];
      home-manager.users.${config.preferences.user} =
        { ... }:
        {
          dconf.settings = {
            "org/gnome/shell" = {
              enabled-extensions = [
                "happy-appy-hotkey@jqno.nl"
              ];
            };
            "org/gnome/shell/extensions/happy-appy-hotkey" = {
              app-0 = "Chromium";
              hotkey-0 = [ "F1" ];
              app-1 = "Ghostty";
              hotkey-1 = [ "F2" ];
              app-2 = "Files";
              hotkey-2 = [ "F3" ];
              app-3 = "Planify";
              hotkey-3 = [ "F4" ];
              app-4 = "Obsidian";
              hotkey-4 = [ "F5" ];
              app-5 = "Discord";
              hotkey-5 = [ "F6" ];
              app-6 = "Mattermost";
              hotkey-6 = [ "F7" ];
              hotkey-unbound-cycle = [ "F12" ];
              number = 7;
              restrict-to-current-workspace = true;
            };
          };
        };
    };
}
