[working-directory: 'provision']
update:
    cd ~/.local/share/chezmoi/provision
    sudo nixos-rebuild switch --flake .#$(hostname)

[working-directory: 'provision']
ship ships="kestrel,vortex-1,vortex-2,vortex-3,tetragon,torus,stormwalker" user="tstarr":
    #!/usr/bin/env bash
    set -euo pipefail
    IFS=',' read -ra ships <<< "{{ships}}"

    # One shared ssh connection per host, so ssh auth is only asked for once
    ctl=$(mktemp -d)
    ssh_opts=(-o ControlPath="$ctl/%h")
    export NIX_SSHOPTS="-o ControlPath=$ctl/%h"
    trap 'for s in "${ships[@]}"; do ssh "${ssh_opts[@]}" -O exit "{{user}}@$s.lan" 2>/dev/null || true; done; rm -rf "$ctl"' EXIT
    for s in "${ships[@]}"; do
        echo "== connecting to $s"
        ssh "${ssh_opts[@]}" -o ControlMaster=yes -o ControlPersist=yes -fN "{{user}}@$s.lan"
    done

    # Try one sudo password everywhere, only ask again for hosts where it's wrong
    declare -A pw out
    read -rsp "sudo password: " default; echo
    for s in "${ships[@]}"; do
        p=$default
        until ssh "${ssh_opts[@]}" "{{user}}@$s.lan" "sudo -S -k -p '' true" <<< "$p" 2>/dev/null; do
            read -rsp "sudo password for $s: " p; echo
        done
        pw[$s]=$p
    done

    # Build everything before touching any host
    for s in "${ships[@]}"; do
        echo "== building $s"
        out[$s]=$(nix build ".#nixosConfigurations.$s.config.system.build.toplevel" --no-link --print-out-paths)
    done

    # Same steps as nixos-rebuild switch --target-host
    for s in "${ships[@]}"; do
        echo "== deploying $s"
        nix copy --to "ssh://{{user}}@$s.lan" "${out[$s]}"
        ssh "${ssh_opts[@]}" "{{user}}@$s.lan" "sudo -S -p '' sh -c ' \
            nix-env -p /nix/var/nix/profiles/system --set ${out[$s]} && \
            systemd-run --collect --no-ask-password --pipe --quiet --service-type=exec \
                --unit=nixos-rebuild-switch-to-configuration ${out[$s]}/bin/switch-to-configuration switch'" <<< "${pw[$s]}"
    done

[working-directory: 'provision']
install hostname:
    cd ~/.local/share/chezmoi/provision
    sudo nixos-rebuild switch --flake .#{{hostname}}

[working-directory: 'provision']
format-nix:
    cd ~/.local/share/chezmoi/provision
    treefmt .

[working-directory: 'provision/secrets']
edit-secret secret:
    cd ~/.local/share/chezmoi/provision/secrets
    sudo EDITOR=nvim agenix -i /etc/ssh/ssh_host_ed25519_key -e {{secret}}

[working-directory: 'provision/secrets']
rekey-secrets:
    cd ~/.local/share/chezmoi/provision/secrets
    sudo agenix -r -i /etc/ssh/ssh_host_ed25519_key

[working-directory: 'resources']
ftw-wallpapers:
    cd ~/.local/share/chezmoi/resources
    ftw ./img/wallpapers "#1D1D20"
