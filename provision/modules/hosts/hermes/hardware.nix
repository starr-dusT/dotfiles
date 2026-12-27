{
  flake.modules.nixos.hermes = 
    { 
      config, 
      lib, 
      pkgs, 
      modulesPath, 
      ... 
    }:
    {
      imports = [ 
        (modulesPath + "/profiles/qemu-guest.nix")
       ];

       boot.initrd.availableKernelModules = [ "ahci" "xhci_pci" "virtio_pci" "sr_mod" "virtio_blk" ];
       boot.initrd.kernelModules = [ ];
       boot.kernelModules = [ "kvm-amd" ];
       boot.extraModulePackages = [ ];

       fileSystems."/" =
         { device = "/dev/disk/by-uuid/63221bf4-609c-4ff1-a6f5-f91f688fdac3";
           fsType = "ext4";
         };

       swapDevices =
         [ { device = "/dev/disk/by-uuid/6671af6d-4011-41d2-bd03-d326cb50de4c"; }
         ];

       nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";
       };
}
