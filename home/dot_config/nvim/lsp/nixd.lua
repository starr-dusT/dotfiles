-- Merged over nvim-lspconfig's lsp/nixd.lua by vim.lsp.enable("nixd")
local flake = 'builtins.getFlake "' .. vim.fn.expand("~/.local/share/chezmoi/provision") .. '"'
local nixos = "(" .. flake .. ").nixosConfigurations.kestrel.options"

return {
    settings = {
        nixd = {
            nixpkgs = {
                expr = "import (" .. flake .. ").inputs.nixpkgs { }",
            },
            formatting = {
                command = { "nixfmt" },
            },
            options = {
                nixos = {
                    expr = nixos,
                },
                home_manager = {
                    -- Home Manager runs as a NixOS module, so its options hang off kestrel
                    expr = "(" .. nixos .. ").home-manager.users.type.getSubOptions [ ]",
                },
            },
        },
    },
}
