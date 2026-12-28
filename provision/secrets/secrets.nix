let
  kestrel = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIH/DEVsIsXfy06ZTGBpJvKtFitoBugBy3Ue7oVB0BxkY";
  hermes = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJ8ZOgSH4OXgiUGDelUCCFYLBVBqvocaEHHpFsTLgn6n";
  nesario = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIN/RZUPnA2h/DVCrxYHXa/QGv9w99T1jPGJ49bBgBBT1";
  shivan = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMo2VKfITJn+noaGhah1O7JvH0oRl11YbZprwdISKtMe";
  stormwalker = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHvAGrh01zvH8dbj8NdrNxkRcQ/pRt27WjK6uHNNoG4n";
  tetragon = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIKAUEk/LRycmNstE6RhC7I7Ca8AgbK973ReVvGvcZwQP";
  torus = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIN71z5g6QyCn5Go0Wm+NOSF4f22xOOCvtIA3IM4KzSpG";
  vortex-1 = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJTiqwFJbjHx9WQY8V0YSK2cKwgUU3aPf8d7FX8a1h3P";
  vortex-2 = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIPEuih/qir6ygAEb8orN0AO4V8P1jmYQx6HmBF5IGbp4";
  vortex-3 = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIIC4fM5OTEHibyAO0P9b6MdYR8pD0cwQ7t4L6X5YDKd4";
  systems = [
    kestrel
    hermes
    nesario
    shivan
    stormwalker
    tetragon
    torus
    vortex-1
    vortex-2
    vortex-3
  ];
  admin = [ kestrel ];
  desktops = [
    kestrel
    nesario
    shivan
    stormwalker
  ];
  vortex = [
    vortex-1
    vortex-2
    vortex-3
  ];
in
{
  "git/github_personal.age".publicKeys = systems;

  "ssh/rdp.age".publicKeys = desktops;
  "smb/torus.age".publicKeys = desktops;
  "kube/homedb_pass.age".publicKeys = desktops;

  "borg/password.age".publicKeys = admin ++ [ torus ];
  "borg/rsync/id_rsa.age".publicKeys = admin ++ [ torus ];
  "borg/rsync/id_rsa.pub.age".publicKeys = admin ++ [ torus ];
  "ssh/kestrel.age".publicKeys = admin;
  "ssh/torus.age".publicKeys = admin ++ [ torus ];

  "kube/token.age".publicKeys = admin ++ vortex;

  "cloudflared/tstarr.json.age".publicKeys = admin ++ [ tetragon ];
  "ssh/hass.age".publicKeys = admin ++ [ tetragon ];
  "wireguard/torus.age".publicKeys = admin ++ [ tetragon ];

  "wireguard/kestrel.age".publicKeys = admin;
  "syncthing/kestrel/key.pem.age".publicKeys = admin;
  "syncthing/kestrel/cert.pem.age".publicKeys = admin;
  "syncthing/torus/key.pem.age".publicKeys = admin ++ [ torus ];
  "syncthing/torus/cert.pem.age".publicKeys = admin ++ [ torus ];
  "syncthing/stormwalker/key.pem.age".publicKeys = admin ++ [ stormwalker ];
  "syncthing/stormwalker/cert.pem.age".publicKeys = admin ++ [ stormwalker ];

  "hermes/env.age".publicKeys = admin ++ [ hermes ];
}
