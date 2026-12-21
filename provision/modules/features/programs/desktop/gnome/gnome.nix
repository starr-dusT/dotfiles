{ inputs, ... }:
{
  flake.modules.nixos.gnome =
    {
      pkgs,
      config,
      lib,
      ...
    }:
    {
      imports = with inputs.self.modules.nixos; [
        desktop
        gnome-keybinds
        kde-connect
        samba-client
        syncthing-tray

        # Extensions
        gnome-extension-alphagrid
        gnome-extension-appindicator
        gnome-extension-executor
        gnome-extension-happyhotkey
        gnome-extension-setpanelmonitor
        gnome-extension-tactile
      ];

      environment.systemPackages = with pkgs; [
        dconf-editor # Graphical tool for editing settings stored in the dconf database of GNOME
        evolution # Personal information management application that provides email, calendar, and contact management features
        planify # Task manager with Todoist support designed for GNU/Linux
        ftw # Build custom ftl wallpapers in a complicated way for no reason
        playerctl # Command-line utility and library for controlling media players that implement MPRIS
        mutter # Window manager for GNOME
      ];

      environment.gnome.excludePackages = with pkgs; [
        baobab # Disk usage analyzer for the GNOME desktop environment
        cheese # Webcam application for taking photos and videos
        epiphany # Web browser for the GNOME desktop environment
        gedit # Text editor for the GNOME desktop environment
        simple-scan # Simple scanning utility for scanning documents and images
        totem # Movie player for the GNOME desktop environment
        yelp # Help viewer application for the GNOME desktop environment
        evince # Document viewer for the GNOME desktop environment
        geary # Email client for the GNOME desktop environment
        seahorse # GNOME application for managing encryption keys and passwords
        gnome-tour # Guided tour application for introducing users to GNOME desktop environment features
        snapshot # Utility for taking and managing system snapshots in the GNOME desktop environment
        gnome-connections # GNOME application for accessing remote machines and services
        gnome-font-viewer # Utility for previewing and managing fonts in the GNOME desktop environment
        gnome-logs # Log viewer application for GNOME
        gnome-maps # Map application for the GNOME desktop environment
        gnome-music # Music player and management application for GNOME
        gnome-shell-extensions # Extensions for enhancing functionality and customization in the GNOME
      ];

      # Enable gnome
      services = {
        gvfs.enable = true;
        displayManager.gdm.enable = true;
        desktopManager.gnome.enable = true;
      };

      # Gnome remote desktop setup
      age.secrets."ssh/rdp" = {
        file = ../../../../../secrets/ssh/rdp.age;
        owner = "gnome-remote-desktop";
        group = "gnome-remote-desktop";
      };
      services.gnome.gnome-remote-desktop = {
        enable = true;
        headless = {
          enable = true;
          username = "remote";
          passwordFile = "/var/run/agenix/ssh/rdp";
        };
      };

      # Disable autologin to avoid session conflicts
      services.displayManager.autoLogin.enable = false;
      services.getty.autologinUser = null;
      systemd.targets.sleep.enable = lib.mkDefault false;
      systemd.targets.suspend.enable = lib.mkDefault false;
      systemd.targets.hibernate.enable = lib.mkDefault false;
      systemd.targets.hybrid-sleep.enable = lib.mkDefault false;

      # Set default gnome applications for file types
      xdg.mime = {
        enable = true;
        defaultApplications = {
          "text/plain" = "org.gnome.TextEditor.desktop";
          "image/bmp" = "org.gnome.Loupe.desktop";
          "image/gif" = "org.gnome.Loupe.desktop";
          "image/jpg" = "org.gnome.Loupe.desktop";
          "image/pjpeg" = "org.gnome.Loupe.desktop";
          "image/png" = "org.gnome.Loupe.desktop";
          "image/tiff" = "org.gnome.Loupe.desktop";
          "image/webp" = "org.gnome.Loupe.desktop";
          "image/x-bmp" = "org.gnome.Loupe.desktop";
          "image/x-gray" = "org.gnome.Loupe.desktop";
          "image/x-icb" = "org.gnome.Loupe.desktop";
          "image/x-ico" = "org.gnome.Loupe.desktop";
          "image/x-png" = "org.gnome.Loupe.desktop";
          "image/x-portable-anymap" = "org.gnome.Loupe.desktop";
          "image/x-portable-bitmap" = "org.gnome.Loupe.desktop";
          "image/x-portable-graymap" = "org.gnome.Loupe.desktop";
          "image/x-portable-pixmap" = "org.gnome.Loupe.desktop";
          "image/x-xbitmap" = "org.gnome.Loupe.desktop";
          "image/x-xpixmap" = "org.gnome.Loupe.desktop";
          "image/x-pcx" = "org.gnome.Loupe.desktop";
          "image/svg+xml" = "org.gnome.Loupe.desktop";
          "image/svg+xml-compressed" = "org.gnome.Loupe.desktop";
          "image/vnd.wap.wbmp" = "org.gnome.Loupe.desktop";
          "image/x-icns" = "org.gnome.Loupe.desktop";
        };
      };

      home-manager.users.${config.preferences.user} =
        { lib, ... }:
        {
          # Remove unwanted desktop entries
          xdg.desktopEntries =
            lib.genAttrs
              [
                "cups"
                "math"
                "calc"
                "draw"
                "base"
                "xterm"
                "writer"
                "impress"
              ]
              (_: {
                name = "";
                exec = null;
                settings.Hidden = "true";
              });

          dconf.settings =
            let
              inherit (lib.hm.gvariant) mkTuple mkUint32 mkVariant;
              bakersfield = (
                mkVariant (mkTuple [
                  (mkUint32 2)
                  (mkVariant (mkTuple [
                    "Bakersfield"
                    "KBFL"
                    true
                    [
                      (mkTuple [
                        0.61843317782088048
                        (-2.0779308356004798)
                      ])
                    ]
                    [
                      (mkTuple [
                        0.61738041266937005
                        (-2.0772684133361778)
                      ])
                    ]
                  ]))
                ])
              );
              tehran = (
                mkVariant (mkTuple [
                  (mkUint32 2)
                  (mkVariant (mkTuple [
                    "Tehran"
                    "OIII"
                    true
                    [
                      (mkTuple [
                        0.62279164893554573
                        0.8962265708990883
                      ])
                    ]
                    [
                      (mkTuple [
                        0.62316980942457534
                        0.89747622664351612
                      ])
                    ]
                  ]))
                ])
              );
              moscow = (
                mkVariant (mkTuple [
                  (mkUint32 2)
                  (mkVariant (mkTuple [
                    "Moscow"
                    "UUWW"
                    true
                    [
                      (mkTuple [
                        0.97127572873484425
                        0.65042604039431762
                      ])
                    ]
                    [
                      (mkTuple [
                        0.97305983920281813
                        0.65651530216830811
                      ])
                    ]
                  ]))
                ])
              );
              beijing = (
                mkVariant (mkTuple [
                  (mkUint32 2)
                  (mkVariant (mkTuple [
                    "Beijing"
                    "ZBAA"
                    true
                    [
                      (mkTuple [
                        0.69696814214530467
                        2.0295270260429752
                      ])
                    ]
                    [
                      (mkTuple [
                        0.69689057971334611
                        2.0313596217575696
                      ])
                    ]
                  ]))
                ])
              );
            in
            {
              # Settings for gnome and default applications
              "org/gnome/desktop/interface" = {
                color-scheme = "prefer-dark";
                accent-color = "blue";
                enable-animations = true;
                enable-hot-corners = false;
              };
              "org/gnome/desktop/background" = {
                picture-uri = "file:///home/${config.preferences.user}/.local/share/chezmoi/resources/img/wallpapers/${config.preferences.hostname}.png";
                picture-uri-dark = "file:///home/${config.preferences.user}/.local/share/chezmoi/resources/img/wallpapers/${config.preferences.hostname}.png";
              };
              "org/gnome/shell" = {
                favorite-apps = [
                  "chromium-browser.desktop"
                  "com.mitchellh.ghostty.desktop"
                  "org.gnome.Nautilus.desktop"
                  "io.github.alainm23.planify.desktop"
                  "md.obsidian.Obsidian.desktop"
                ];
                disable-user-extensions = false;
              };
              "org/gnome/shell/app-switcher" = {
                current-workspace-only = true;
              };
              "org/gnome/mutter" = {
                overlay-key = "Super";
                center-new-windows = true;
                workspaces-only-on-primary = true;
                dynamic-workspaces = false;
                experimental-features = [
                  "scale-monitor-framebuffer"
                  "xwayland-native-scaling"
                  "variable-refresh-rate"
                ];
              };
              "org/gnome/settings-daemon/plugins/power" = {
                sleep-inactive-ac-type = "nothing";
                sleep-inactive-battery-type = "suspend";
                sleep-inactive-ac-timeout = 0;
                sleep-inactive-battery-timeout = 15;
              };
              # Blank and lock after 15 minutes idle
              "org/gnome/desktop/session" = {
                idle-delay = mkUint32 900;
              };
              "org/gnome/desktop/screensaver" = {
                lock-enabled = true;
                lock-delay = mkUint32 0;
              };
              "org/gnome/nautilus/preferences" = {
                "default-folder-viewer" = "list-view";
              };
              "org/gnome/Weather" = {
                locations = [ bakersfield ];
              };
              "org/gnome/shell/weather" = {
                locations = [ bakersfield ];
              };
              "org/gnome/shell/world-clocks" = {
                locations = [
                  tehran
                  moscow
                  beijing
                ];
              };
              "org/gnome/clocks" = {
                world-clocks = [
                  [
                    (lib.hm.gvariant.mkDictionaryEntry [
                      "location"
                      tehran
                    ])
                  ]
                  [
                    (lib.hm.gvariant.mkDictionaryEntry [
                      "location"
                      moscow
                    ])
                  ]
                  [
                    (lib.hm.gvariant.mkDictionaryEntry [
                      "location"
                      beijing
                    ])
                  ]
                ];
              };
            };
        };
    };
}
