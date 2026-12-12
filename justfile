[working-directory: 'provision']
update:
    cd ~/.local/share/chezmoi/provision
    just push "$(hostname)"
    sudo nixos-rebuild switch --flake .#$(hostname)

[working-directory: 'provision']
ship ships="kestrel,vortex-1,vortex-2,vortex-3,tetragon,torus,stormwalker" user="tstarr":
    cd ~/.local/share/chezmoi/provision
    IFS=','; \
    ships={{ships}}; \
    for ship in $ships; do \
        just push "${ship}"; \
        nixos-rebuild switch --flake ".#${ship}" --target-host "{{user}}@${ship}.lan" --use-substitutes --ask-sudo-password; \
    done

# Build a host's system closure and push it to the attic cache (non-fatal if attic is down)
[working-directory: 'provision']
push host:
    cd ~/.local/share/chezmoi/provision
    out=$(nix build ".#nixosConfigurations.{{host}}.config.system.build.toplevel" --no-link --print-out-paths) && \
    { nix run --inputs-from . nixpkgs#attic-client -- push vortex:fleet "$out" || echo "warning: attic push failed for {{host}}, continuing"; }

[working-directory: 'provision']
install hostname:
    cd ~/.local/share/chezmoi/provision
    sudo nixos-rebuild switch --flake .#{{hostname}}

[working-directory: 'provision']
format-nix:
    cd ~/.local/share/chezmoi/provision
    treefmt .

[working-directory: 'provision/secrets']
rekey-secrets:
    cd ~/.local/share/chezmoi/provision/secrets
    sudo agenix -r -i /etc/ssh/ssh_host_ed25519_key

[working-directory: 'resources']
ftw-wallpapers:
    cd ~/.local/share/chezmoi/resources
    ftw ./img/wallpapers "#1D1D20"
