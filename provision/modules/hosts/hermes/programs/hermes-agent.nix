{ inputs, ... }:
{
  flake.modules.nixos.hermes =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      user = config.preferences.user;
    in
    {
      # Keep the user's systemd manager (and the gateway) running without a login
      users.users.${user}.linger = true;

      # Webapp (served by the gateway)
      networking.firewall.allowedTCPPorts = [ 9120 ];

      # dotenv file with MATTERMOST_URL, MATTERMOST_TOKEN, MATTERMOST_ALLOWED_USERS,
      # HERMES_DASHBOARD_BASIC_AUTH_USERNAME, HERMES_DASHBOARD_BASIC_AUTH_PASSWORD[_HASH]
      age.secrets."hermes/env" = {
        file = ../../../../secrets/hermes/env.age;
        owner = user;
        mode = "0400";
      };

      # The Chromium Hermes downloads is a generic Linux build that NixOS can't run,
      # so use the nixpkgs one. This lives in the machine-wide config because
      # services.hermes-agent.settings only reaches the default profile, not named agents.
      environment.etc."hermes/config.yaml".source = (pkgs.formats.yaml { }).generate "hermes-managed.yaml" {
        browser.executable_path = lib.getExe pkgs.chromium;
      };

      home-manager.users.${user} = {
        imports = [ inputs.hermes-agent.homeManagerModules.default ];

        # hermes CLI on PATH, sharing state with the service
        programs.hermes-agent.enable = true;

        # The .env merge reads the secret by runtime path, so a secret-only edit
        # leaves the HM generation unchanged and activation never re-runs. Hashing
        # the encrypted file into the unit changes the generation on every secret
        # edit: activation re-merges .env and sd-switch restarts the gateway.
        systemd.user.services.hermes-agent.Unit.X-Restart-Triggers = [
          (builtins.hashFile "sha256" config.age.secrets."hermes/env".file)
        ];

        services.hermes-agent = {
          enable = true;
          gateway.enable = true;

          settings = {
            model = {
              provider = "custom"; # llama.cpp (OpenAI-compatible)
              base_url = "http://192.168.122.1:8080/v1"; # kestrel via libvirt bridge
              default = "qwen3.8-27b"; # llama-cpp alias in llm.nix
              context_length = 65536; # llama-cpp ctx-size in llm.nix
            };

            # Keep each person's context separate in shared channels
            group_sessions_per_user = true;

            # Hermes Desktop in a browser; non-loopback bind requires sign-in
            # (basic auth credentials come from the agenix env file)
            webapp = {
              enabled = true;
              host = "0.0.0.0";
              port = 9120;
            };
          };

          # Non-secret Mattermost behavior (ends up in the Nix store)
          environment = {
            MATTERMOST_REPLY_MODE = "thread"; # reply in a thread under the message
            MATTERMOST_REQUIRE_MENTION = "true"; # channels need @mention; DMs always work
          };

          # Secrets: merged into ~/.hermes/.env at activation
          environmentFiles = [ config.age.secrets."hermes/env".path ];
        };
      };
    };
}
