{ inputs, self, ... }:
{
  flake.nixosConfigurations.hermes = inputs.nixpkgs.lib.nixosSystem {
    modules = [
      self.modules.nixos.hermes
    ];
  };

  flake.modules.nixos.hermes =
    { lib, ... }:
    {
      imports = [
        self.modules.nixos.core
        self.modules.nixos.gnome-minimal
      ];

      preferences.hostname = "hermes";
      preferences.user = "hermes";

      # Use performance governor for sweet gaming performance!
      powerManagement.cpuFreqGovernor = "performance";

      # Set networking options
      networking.hostName = "hermes";
      networking.firewall.checkReversePath = "loose";

      # Use bios for hermes
      boot.loader.systemd-boot.enable = lib.mkForce false;
      boot.loader.efi.canTouchEfiVariables = lib.mkForce false;
      boot.loader.grub = { enable = true; device = "/dev/vda"; };
    };
}
