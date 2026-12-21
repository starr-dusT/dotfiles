{ ... }:
{
  flake.modules.nixos.virt-manager =
    { pkgs, config, ... }:
    {
      environment.systemPackages = with pkgs; [
        virt-manager # Desktop application for managing virtual machines through libvirt
      ];

      virtualisation.libvirtd.enable = true;
      virtualisation.libvirtd.qemu.swtpm.enable = true;
      programs.dconf.enable = true;

      # Installs the setuid spice-client-glib-usb-acl-helper wrapper so
      # virt-manager can pass host USB devices through to guests
      virtualisation.spiceUSBRedirection.enable = true;

      # VMs need DHCP/DNS from libvirt's dnsmasq on the host
      networking.firewall.trustedInterfaces = [ "virbr0" ];

      users.users.${config.preferences.user} = {
        extraGroups = [ "libvirtd" ];
      };
    };
}
