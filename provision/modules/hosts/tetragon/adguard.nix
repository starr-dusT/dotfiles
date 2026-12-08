{ ... }:
{
  flake.modules.nixos.tetragon =
    { ... }:
    {
      networking.firewall.allowedTCPPorts = [
        3003
        53
      ];
      networking.firewall.allowedUDPPorts = [
        3003
        53
      ];

      services.adguardhome = {
        enable = true;
        settings = {
          http.address = "0.0.0.0:3003";
          dns = {
            upstream_dns = [
              "127.0.0.1:5353"
            ];
          };
          filtering = {
            protection_enabled = true;
            filtering_enabled = true;
          };
        };
      };
    };
}
