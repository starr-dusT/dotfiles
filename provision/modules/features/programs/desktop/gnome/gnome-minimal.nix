{ ... }:
{
  flake.modules.nixos.gnome-minimal =
    { ... }:
    {
      services = {
        gvfs.enable = true;
        displayManager.gdm.enable = true;
        desktopManager.gnome.enable = true;
      };
    };
}
