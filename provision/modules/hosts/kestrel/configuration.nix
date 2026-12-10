{ inputs, self, ... }:
{
  flake.nixosConfigurations.kestrel = inputs.nixpkgs.lib.nixosSystem {
    modules = [
      self.modules.nixos.kestrel
    ];
  };

  flake.modules.nixos.kestrel =
    { config, pkgs, ... }:
    let
      user = "${config.preferences.user}";
    in
    {
      imports = [
        self.modules.nixos.core
        self.modules.nixos.scripts
        self.modules.nixos.cachyos-kernel

        self.modules.nixos.gnome
        self.modules.nixos.kestrelGnome

        self.modules.nixos.engineering
        self.modules.nixos.notes
        self.modules.nixos.programming

        self.modules.nixos.emulation
        self.modules.nixos.retro
        self.modules.nixos.pc

        self.modules.nixos.docker
        self.modules.nixos.virt-manager

        self.modules.nixos.syncthing
        self.modules.nixos.borgmatic
        self.modules.nixos.node-exporter
        self.modules.nixos.attic-watch-store
      ];

      preferences.hostname = "kestrel";

      # Use performance governor for sweet gaming performance!
      powerManagement.cpuFreqGovernor = "performance";

      # For https://github.com/dcog989/Ryzen-5800x3d-linux-undervolting
      hardware.cpu.amd.ryzen-smu.enable = true;
      environment.systemPackages = with pkgs; [ ruv ];
      #systemd.services.ruv = {
      #  description = "Ryzen undervolting service";
      #  wantedBy = [ "multi-user.target" ];
      #  serviceConfig = {
      #    ExecStart = "${pkgs.ruv}/bin/ruv -c 8 -o -30";
      #    Restart = "on-failure";
      #    RestartSec = 5;
      #  };
      #};

      # Set networking options
      networking.hostName = "kestrel";
      networking.firewall.checkReversePath = "loose";
      networking.firewall.enable = false;

      # Needed for home-assistant commands to control kestrel
      users.users."${user}".openssh.authorizedKeys.keyFiles = [
        ../../../secrets/ssh/pubs/hass.pub
      ];

      # Nvidia options
      services.xserver.videoDrivers = [ "nvidia" ];
      hardware = {
        nvidia-container-toolkit.enable = true;
        nvidia = {
          modesetting.enable = true;
          powerManagement.enable = false;
          nvidiaSettings = true;
          open = true;
          package = config.boot.kernelPackages.nvidiaPackages.stable;
        };
      };

      # Wireguard clients
      age.secrets."wireguard/kestrel".file = ../../../secrets/wireguard/kestrel.age;
      environment.etc."NetworkManager/system-connections/kestrel.nmconnection" = {
        mode = "0600";
        source = config.age.secrets."wireguard/kestrel".path;
      };
    };
}
