{
  lib,
  appimageTools,
  fetchurl,
}:

let
  pname = "es-de";
  version = "3.5.0";

  src = fetchurl {
    url = "https://packages.es-de.org/release/${version}/ES-DE_x64.AppImage";
    hash = "sha256-q8KZmhI4X4V3W9P5hvqJHHa2nfN5H3wS5MeDzzw2MPU=";
  };

  appimageContents = appimageTools.extractType2 { inherit pname version src; };
in
appimageTools.wrapType2 {
  inherit pname version src;

  # Libraries the AppImage expects from the host system
  extraPkgs =
    pkgs: with pkgs; [
      alsa-lib
      e2fsprogs # libcom_err
      fontconfig
      freetype
      fribidi
      gmp
      harfbuzz
      libdrm
      libgpg-error
      libx11
      libxcb
      wayland
      zlib
    ];

  extraInstallCommands = ''
    install -Dm444 ${appimageContents}/org.es_de.frontend.desktop -t $out/share/applications
    install -Dm444 ${appimageContents}/org.es_de.frontend.svg -t $out/share/icons/hicolor/scalable/apps
  '';

  meta = with lib; {
    homepage = "https://es-de.org";
    description = "EmulationStation Desktop Edition, a frontend for browsing and launching games";
    license = licenses.mit;
    mainProgram = "es-de";
    platforms = [ "x86_64-linux" ];
    sourceProvenance = with sourceTypes; [ binaryNativeCode ];
  };
}
