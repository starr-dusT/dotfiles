{ ... }:
{
  flake.modules.nixos.nix =
    { config, pkgs, ... }:
    {
      nix = {
        package = pkgs.nixVersions.stable;
        extraOptions = "experimental-features = nix-command flakes";
        settings = {
          auto-optimise-store = true;
          # Needed for devenv and for remote deploys (nixos-rebuild --target-host)
          trusted-users = [
            "root"
            "${config.preferences.user}"
          ];
          substituters = [ "http://attic.vortex-1.lan/fleet" ];
          trusted-public-keys = [ "fleet:ljx/ga7a2Av6reZBusP6EVEvMzPDwWO/ytRt9FSCQ04=" ];
          connect-timeout = 5;
          fallback = true;
        };
        gc = {
          automatic = true;
          dates = "weekly";
          options = "--delete-older-than 7d";
        };
      };

      nixpkgs.config.allowUnfree = true;
      nixpkgs.overlays = import ../../../lib/overlays.nix;
    };
}
