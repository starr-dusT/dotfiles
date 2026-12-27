{ ... }:
{
  flake.modules.nixos.llm =
    { pkgs, ... }:
    {
      services.llama-cpp = {
        enable = true;
        package = pkgs.llama-cpp.override { cudaSupport = true; };
        settings = {
          host = "0.0.0.0"; # Reachable from libvirt VMs (virbr0 is trusted; LAN still firewalled)
          port = 8080;

          hf-repo = "ISTA-DASLab/Qwen3.8-27B-GSQ-RCO-GGUF";
          hf-file = "Qwen3.8-27B-GSQ-RCO-IQ3_S.gguf";
          no-mmproj = true; # Skip vision projector to save VRAM
          alias = "qwen3.8-27b";

          ctx-size = 65536; # Hermes needs >= 64K
          parallel = 1;
          n-gpu-layers = 99;
          flash-attn = "on";
          cache-type-k = "q8_0";
          cache-type-v = "q8_0";
          jinja = true; # Needed for tool calling

          # Qwen3 recommended sampling
          temp = 0.6;
          top-p = 0.95;
          top-k = 20;
          min-p = 0;
        };
      };

      # Prebuilt CUDA packages
      nix.settings = {
        substituters = [ "https://cache.nixos-cuda.org" ];
        trusted-public-keys = [ "cache.nixos-cuda.org:74DUi4Ye579gUqzH4ziL9IyiJBlDpMRn9MBN8oNan9M=" ];
      };
    };
}
