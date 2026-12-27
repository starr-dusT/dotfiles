{ inputs, self, ... }:
{
  flake.nixosConfigurations.hermes = inputs.nixpkgs.lib.nixosSystem {
    modules = [
      self.modules.nixos.hermes
    ];
  };

  flake.modules.nixos.hermes =
    { ... }:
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
    };
}
