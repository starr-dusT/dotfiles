{
  lib,
  appimageTools,
  fetchurl,
  # Where ES-DE keeps settings, gamelists, media and themes, relative to $HOME
  appDataDir ? "ES-DE",
}:

let
  pname = "es-de";
  version = "3.5.0";

  src = fetchurl {
    url = "https://packages.es-de.org/release/${version}/ES-DE_x64.AppImage";
    hash = "sha256-q8KZmhI4X4V3W9P5hvqJHHa2nfN5H3wS5MeDzzw2MPU=";
  };

  appimageContents = appimageTools.extract { inherit pname version src; };
in
appimageTools.wrapType2 {
  inherit pname version src;

  # Libraries the AppImage needs that appimageTools doesn't provide by default
  extraPkgs =
    pkgs: with pkgs; [
      alsa-lib
      libgpg-error
    ];

  profile = ''
    export ESDE_APPDATA_DIR="$HOME/${appDataDir}"
  '';

  extraInstallCommands = ''
    install -Dm444 ${appimageContents}/org.es_de.frontend.desktop -t $out/share/applications
    install -Dm444 ${appimageContents}/org.es_de.frontend.svg -t $out/share/icons/hicolor/scalable/apps
  '';

  # Bundled system definitions, used to generate custom_systems overrides
  passthru.resources = "${appimageContents}/usr/share/es-de/resources";

  meta = with lib; {
    homepage = "https://es-de.org";
    description = "EmulationStation Desktop Edition, a frontend for browsing and launching games";
    license = licenses.mit;
    mainProgram = "es-de";
    platforms = [ "x86_64-linux" ];
    sourceProvenance = with sourceTypes; [ binaryNativeCode ];
  };
}
