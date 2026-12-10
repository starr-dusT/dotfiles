# RetroArch + ES-DE set up to behave like ROCKNIX (AMD64), with everything kept
# under ~/.es-de instead of /storage:
#
#   ~/.es-de/roms/<system>   ROMs and battery saves (saves sit next to the ROM, as on ROCKNIX)
#   ~/.es-de/roms/bios       BIOS files (PS2: roms/bios/pcsx2/bios)
#   ~/.es-de/roms/screenshots
#   ~/.es-de/states          save states (ROCKNIX: ~/.config/retroarch/states)
#   ~/.es-de/...             ES-DE settings, gamelists, scraped media and themes
#
# RetroArch settings come from ROCKNIX's retroarch.cfg:
# https://github.com/ROCKNIX/distribution/blob/next/projects/ROCKNIX/packages/emulators/libretro/retroarch/sources/AMD64/retroarch.cfg
{ ... }:
{
  flake.modules.nixos.retro =
    { pkgs, config, ... }:
    let
      dataDir = ".es-de";
      home = "~/${dataDir}";

      # ROCKNIX default core for each system. Where ROCKNIX defaults to a standalone
      # emulator, or the core isn't packaged, its RetroArch alternative is used.
      cores = with pkgs.libretro; [
        # Nintendo
        nestopia # nes, famicom, fds
        snes9x # snes, sfc, satellaview, sufami
        gambatte # gb, gbc
        mgba # gba
        mupen64plus # n64 (mupen64plus_next)
        melondsds # nds (ROCKNIX: drastic standalone)
        beetle-vb # virtualboy
        gw # gameandwatch

        # Sega
        genesis-plus-gx # genesis, megadrive, segacd, mastersystem, gamegear, sg-1000
        picodrive # sega32x
        beetle-saturn # saturn (ROCKNIX: yabasanshiro)
        flycast # dreamcast, naomi, atomiswave

        # Sony
        pcsx-rearmed # psx
        ppsspp # psp (ROCKNIX: ppsspp standalone)
        pcsx2 # ps2 (LRPS2)

        # NEC
        beetle-pce-fast # pcengine, pcenginecd, tg16, tg-cd
        beetle-supergrafx # supergrafx
        beetle-pcfx # pcfx
        np2kai # pc98

        # SNK / Bandai
        beetle-ngp # ngp, ngpc
        beetle-wswan # wonderswan, wonderswancolor
        neocd # neogeocd

        # Arcade
        mame2003-plus # arcade, mame
        fbneo # fbneo, neogeo, cps1, cps2, cps3

        # Atari
        stella # atari2600
        atari800 # atari800, atari5200
        prosystem # atari7800
        handy # atarilynx
        virtualjaguar # atarijaguar
        hatari # atarist

        # Computers
        dosbox-pure # dos
        puae # amiga, amigacd32
        vice-x64 # c64
        bluemsx # msx, msx2
        fuse # zxspectrum
        eightyone # zx81

        # Other
        opera # 3do
        same_cdi # cdi
        freeintv # intellivision
        o2em # odyssey2, videopac
        vecx # vectrex
        scummvm # scummvm
        prboom # doom
        easyrpg # easyrpg
        tic80 # tic80
      ];

      # Systems where ES-DE's default emulator differs from ROCKNIX's.
      # Values are command labels from ES-DE's bundled es_systems.xml.
      esdeDefaults = {
        arcade = "MAME 2003-Plus";
        mame = "MAME 2003-Plus";
        cps1 = "FinalBurn Neo";
        cps2 = "FinalBurn Neo";
        cps3 = "FinalBurn Neo";
        nes = "Nestopia UE";
        famicom = "Nestopia UE";
        fds = "Nestopia UE";
        gameandwatch = "Handheld Electronic (GW)";
        psx = "PCSX ReARMed";
        ps2 = "LRPS2";
        pcengine = "Beetle PCE FAST";
        pcenginecd = "Beetle PCE FAST";
        tg16 = "Beetle PCE FAST";
        tg-cd = "Beetle PCE FAST";
        atari5200 = "Atari800";
        c64 = "VICE x64 Fast";
        switch = "Ryujinx (Standalone)";
      };

      retroarch = pkgs.retroarch-bare.wrapper {
        inherit cores;

        # Applied with --appendconfig on every launch, so these always win over
        # ~/.config/retroarch/retroarch.cfg
        settings = {
          # Directories
          system_directory = "${home}/roms/bios";
          screenshot_directory = "${home}/roms/screenshots";
          rgui_browser_directory = "${home}/roms";
          savefile_directory = "${home}/saves"; # Only used for content with no ROM folder
          savestate_directory = "${home}/states";
          savefiles_in_content_dir = "true";
          savestates_in_content_dir = "false";
          sort_savefiles_enable = "false";
          sort_savestates_enable = "false";
          sort_savefiles_by_content_enable = "false";
          sort_savestates_by_content_enable = "false";

          # ROCKNIX core options, read-only. Edit retroarch-core-options.cfg to change them
          # globally, or use per-game options from the quick menu.
          global_core_options = "true";
          core_options_path = "${./retroarch-core-options.cfg}";
          game_specific_options = "true";
          config_save_on_exit = "false";

          # Video
          video_driver = "glcore";
          video_fullscreen = "true";
          video_threaded = "true";
          video_vsync = "true";
          video_smooth = "false";
          video_scale_integer = "false";
          video_aspect_ratio_auto = "true";
          video_crop_overscan = "true";
          video_shader_enable = "true";
          video_font_size = "32.000000";

          # Audio
          audio_enable_menu = "false";
          audio_latency = "64";
          audio_out_rate = "48000";

          # Menu
          menu_driver = "ozone";
          menu_scale_factor = "0.740000";
          menu_show_core_updater = "false"; # Cores are managed by nix
          pause_nonactive = "true";
          notification_show_autoconfig = "false";

          # Input
          input_autodetect_enable = "true";
          input_max_users = "5";
          auto_overrides_enable = "true";
          auto_remaps_enable = "true";

          # Hotkeys (Select + button, xpad layout): Start exit, Y menu, X fps, LB load state,
          # RB save state, LT rewind, RT fast forward
          input_enable_hotkey_btn = "6";
          input_exit_emulator_btn = "7";
          input_menu_toggle_btn = "3";
          input_fps_toggle_btn = "2";
          input_load_state_btn = "4";
          input_save_state_btn = "5";
          input_rewind_axis = "+2";
          input_toggle_fast_forward_axis = "+5";
          input_menu_toggle_gamepad_combo = "0";
          input_quit_gamepad_combo = "0";

          # Rewind / fast forward
          rewind_enable = "false";
          fastforward_ratio = "0.000000";

          # Save states. ROCKNIX defaults these off; these match the osprey settings
          # (Auto Save/Load on, Increment Slot).
          savestate_auto_save = "true";
          savestate_auto_load = "true";
          savestate_auto_index = "true";
          savestate_thumbnail_enable = "true";
          savestate_file_compression = "true";

          # Misc
          cheevos_enable = "false";
        };
      };

      esde = pkgs.es-de.override { appDataDir = dataDir; };

      esSystems =
        pkgs.runCommand "es_systems.xml"
          {
            nativeBuildInputs = [ pkgs.python3 ];
            overrides = builtins.toJSON esdeDefaults;
            passAsFile = [ "overrides" ];
          }
          ''
            python3 ${./es-systems.py} ${esde.resources}/systems/linux/es_systems.xml $overridesPath $out
          '';

      # Point ES-DE at the nix-managed cores instead of ~/.config/retroarch/cores
      esFindRules = pkgs.writeText "es_find_rules.xml" ''
        <?xml version="1.0"?>
        <ruleList>
            <core name="RETROARCH">
                <rule type="corepath">
                    <entry>${retroarch}/lib/retroarch/cores</entry>
                </rule>
            </core>
        </ruleList>
      '';

      # ES-DE rewrites es_settings.xml whenever settings change in its menu, so this is
      # only written when the file doesn't exist yet. Delete it to reapply.
      esSettings = pkgs.writeText "es_settings.xml" ''
        <?xml version="1.0"?>
        <string name="ROMDirectory" value="${home}/roms" />
        <string name="StartupSystem" value="favorites" />
        <bool name="FavoritesFirst" value="true" />
        <string name="ApplicationUpdaterFrequency" value="never" />
        <string name="Theme" value="techdweeb-es-de" />
        <string name="ThemeColorScheme" value="purple" />
        <string name="ThemeVariant" value="gamelist-list-metadata-screenshot-marquee" />
      '';

      theme = pkgs.fetchFromGitHub {
        owner = "anthonycaccese";
        repo = "techdweeb-es-de";
        rev = "3f4bcc47da90a9f8e4caa30eae008870258e296a";
        hash = "sha256-hprxDDJIzImeEJ09voqjzOcX2Sd1OF/jWRaPUcLCyLE=";
      };
    in
    {
      environment.systemPackages = [
        retroarch
        esde
        pkgs.ryubing # switch (no RetroArch core; keys, firmware and saves live in ~/.config/Ryujinx)
      ];

      home-manager.users.${config.preferences.user} =
        { lib, ... }:
        {
          home.file = {
            "${dataDir}/custom_systems/es_systems.xml".source = esSystems;
            "${dataDir}/custom_systems/es_find_rules.xml".source = esFindRules;
            "${dataDir}/themes/techdweeb-es-de".source = theme;
          };

          home.activation.esde = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
            run mkdir -p $HOME/${dataDir}/{roms/bios,roms/screenshots,saves,states,settings}
            if [ ! -e $HOME/${dataDir}/settings/es_settings.xml ]; then
              run install -m644 ${esSettings} $HOME/${dataDir}/settings/es_settings.xml
            fi
          '';
        };
    };
}
