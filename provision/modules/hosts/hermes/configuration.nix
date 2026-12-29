{ inputs, self, ... }:
{
  flake.nixosConfigurations.hermes = inputs.nixpkgs.lib.nixosSystem {
    modules = [
      self.modules.nixos.hermes
    ];
  };

  flake.modules.nixos.hermes =
    { lib, ... }:
    let
      interface = "enp1s0";
    in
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
      networking = {
        hostName = "hermes";
        useDHCP = false;
        defaultGateway = {
          address = "192.168.122.1";
          interface = "${interface}";
        };
        nameservers = [
          "69.69.1.10"
        ];
        interfaces = {
          "${interface}" = {
            useDHCP = false;
            ipv4.addresses = [
              {
                address = "192.168.122.58";
                prefixLength = 24;
              }
            ];
          };
        };
      };

      # Use bios for hermes
      boot.loader.systemd-boot.enable = lib.mkForce false;
      boot.loader.efi.canTouchEfiVariables = lib.mkForce false;
      boot.loader.grub = { enable = true; device = "/dev/vda"; };
    };
}
