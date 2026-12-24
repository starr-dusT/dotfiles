{ self, ... }:
{
  flake.modules.nixos.vortex =
    { config, pkgs, ... }:
    {
      imports = [
        self.modules.nixos.core
        self.modules.nixos.programming
        self.modules.nixos.node-exporter
      ];

      # Use normal kernel
      boot.kernelPackages = pkgs.linuxPackages_6_6;

      networking = {
        tempAddresses = "disabled";
        useDHCP = false;
        defaultGateway = {
          address = "69.69.1.1";
        };
        defaultGateway6 = {
          address = "fe80::1";
        };
        nameservers = [
          "69.69.1.10"
        ];
      };

      users.users."${config.preferences.user}".openssh.authorizedKeys.keyFiles = [
        ../../../secrets/ssh/pubs/kestrel.pub
      ];

      # k3s setup
      networking.firewall.allowedTCPPorts = [
        6443 # Kubernetes API
        10250 # Kubelet API
        2379 # etcd client
        2380 # etcd peer
        80 # Traefik (svclb hostPort)
        443 # Traefik (svclb hostPort)
      ];
      networking.firewall.allowedTCPPortRanges = [
        {
          # NodePorts (database services used by scripts and databasus)
          from = 30000;
          to = 32767;
        }
      ];
      networking.firewall.allowedUDPPorts = [
        8472 # Flannel VXLAN
      ];
      # Pod traffic to the host (local pods and other nodes' pods)
      networking.firewall.trustedInterfaces = [
        "cni0"
        "flannel.1"
      ];

      environment.systemPackages = with pkgs; [
        age
        sops
        kubernetes-helm
        fluxcd
        jq
      ];

      age.secrets."kube/token".file = ../../../secrets/kube/token.age;

      # Needed for flux
      environment.variables.KUBECONFIG = "/etc/rancher/k3s/k3s.yaml";

      services.k3s = {
        enable = true;
        role = "server";
        tokenFile = config.age.secrets."kube/token".path;
        # Let the user (group users) read k3s.yaml; k3s rewrites it on every start,
        # so a tmpfiles rule can't keep the permissions
        extraFlags = [
          "--write-kubeconfig-mode=0640"
          "--write-kubeconfig-group=users"
        ];
      };
    };
}
