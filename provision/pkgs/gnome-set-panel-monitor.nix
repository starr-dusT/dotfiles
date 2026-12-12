{
  lib,
  stdenv,
  fetchFromGitHub,
}:

stdenv.mkDerivation {
  pname = "gnome-set-panel-monitor";
  version = "git-2026-12-11";

  src = fetchFromGitHub {
    owner = "starr-dusT";
    repo = "gnome-set-panel-monitor";
    rev = "9629c034a7bd67b8f00b30ef4a30eeee9f5a4c48";
    hash = "sha256-ARLyHZhcH5AFdZV0Y02PCEvLt/LkQloytE+VPE9OaYU=";
  };

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/share/gnome-shell/extensions/gnome-shell-extension-set-panel-monitor@tstarr.us"
    cp -r * "$out/share/gnome-shell/extensions/gnome-shell-extension-set-panel-monitor@tstarr.us"
    runHook postInstall
  '';

  passthru = {
    extensionUuid = "gnome-shell-extension-set-panel-monitor@tstarr.us";
    extensionPortalSlug = "gnome-shell-extension-set-panel-monitor@tstarr.us";
  };

  meta = with lib; {
    description = "Set monitor for panel to appear on.";
    maintainers = with maintainers; [ starr-dusT ];
    homepage = "https://github.com/starr-dusT/gnome-set-panel-monitor";
  };
}
