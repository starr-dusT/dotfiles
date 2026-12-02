{ ... }:
{
  flake.modules.nixos.retroarch =
    { pkgs, config, ... }:
    let
      esdeDir = ".es-de";
      romDir = "~/${esdeDir}/roms";
    in
    {
      environment.sessionVariables.ESDE_APPDATA_DIR = "/home/${config.preferences.user}/${esdeDir}";
      # RetroArch ignores directory settings that don't exist and falls back to defaults
      systemd.tmpfiles.rules =
        map
          (
            dir: "d /home/${config.preferences.user}/${esdeDir}/${dir} 0755 ${config.preferences.user} users -"
          )
          [
            ""
            "roms"
            "roms/bios"
            "roms/screenshots"
            "saves"
            "states"
          ];

      environment.systemPackages = [
        pkgs.es-de
        (pkgs.retroarch-bare.wrapper {
          # ROCKNIX default core for each system on AMD64. Where ROCKNIX defaults to a
          # standalone emulator, or the core isn't packaged, its RetroArch alternative is used.
          cores = with pkgs.libretro; [
            # Nintendo
            nestopia # nes, famicom, fds
            snes9x # snes, sfc, satellaview, sufami
            gambatte # gb, gbc
            mgba # gba
            mupen64plus # n64 (mupen64plus_next)
            melondsds # nds (ROCKNIX default: drastic/melonds standalone)
            beetle-vb # virtualboy
            gw # gameandwatch

            # Sega
            genesis-plus-gx # genesis, megadrive, segacd, mastersystem, gamegear, sg-1000 (ROCKNIX: gearsystem for sms/gg/sg)
            picodrive # sega32x
            beetle-saturn # saturn (ROCKNIX: yabasanshiro)
            flycast # dreamcast, naomi, atomiswave

            # Sony
            pcsx-rearmed # psx
            ppsspp # psp (ROCKNIX default: ppsspp standalone)

            # NEC
            beetle-pce-fast # pcengine, pcenginecd, tg16, tg16cd
            beetle-supergrafx # supergrafx
            beetle-pcfx # pcfx
            np2kai # pc-9800

            # SNK / Bandai
            beetle-ngp # ngp, ngpc
            beetle-wswan # wonderswan, wonderswancolor
            neocd # neocd

            # Arcade
            mame2003-plus # arcade, mame
            fbneo # fbn, neogeo, cps1, cps2, cps3

            # Atari
            stella # atari2600
            atari800 # atari800, atari5200 (ROCKNIX: a5200)
            prosystem # atari7800
            handy # atarilynx
            virtualjaguar # atarijaguar
            hatari # atarist

            # Computers
            dosbox-pure # pc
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
            tic80 # tic-80
          ];

          # Applied with --appendconfig on every launch, so these always win over
          # ~/.config/retroarch/retroarch.cfg
          settings = {
            # Directories
            system_directory = "${romDir}/bios";
            rgui_browser_directory = romDir;
            screenshot_directory = "${romDir}/screenshots";
            core_options_path = "${./retroarch-core-options.cfg}";
            global_core_options = "false";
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
            video_allow_rotate = "true";
            video_shader_enable = "true";
            video_font_size = "32.000000";
            auto_shaders_enable = "true";

            # Audio
            audio_enable_menu = "false";
            audio_latency = "64";
            audio_out_rate = "48000";
            audio_resampler_quality = "2";

            # Menu
            menu_driver = "ozone";
            menu_scale_factor = "0.740000";
            menu_show_advanced_settings = "true";
            menu_show_core_updater = "false"; # Cores are managed by nix
            menu_show_legacy_thumbnail_updater = "false";
            menu_show_load_content_animation = "false";
            content_show_images = "false";
            content_show_music = "false";
            content_show_video = "false";
            pause_nonactive = "true";

            # Notifications
            notification_show_autoconfig = "false";
            notification_show_config_override_load = "false";
            notification_show_remap_load = "false";
            notification_show_screenshot = "false";

            # Input
            input_joypad_driver = "udev";
            input_autodetect_enable = "true";
            input_max_users = "5";
            input_remap_binds_enable = "true";
            auto_remaps_enable = "true";
            auto_overrides_enable = "true";

            # Hotkeys (Select + button, xpad layout): Start exit, Y menu, X fps,
            # LB load state, RB save state, LT rewind, RT fast forward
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
            rewind_buffer_size = "20971520";
            fastforward_ratio = "0.000000";
            fastforward_frameskip = "true";
            run_ahead_enabled = "false";

            # Saves synced with syncthing, sorted by core name per
            # https://retrogamecorps.com/2024/08/11/guide-using-syncthing-with-retro-handhelds/
            savefile_directory = "~/${esdeDir}/saves";
            savestate_directory = "~/${esdeDir}/states";
            savefiles_in_content_dir = "false";
            savestates_in_content_dir = "false";
            sort_savefiles_enable = "true";
            sort_savestates_enable = "true";
            sort_savefiles_by_content_enable = "false";
            sort_savestates_by_content_enable = "false";

            # Save states (with my osprey tweaks: auto save/load and increment slot)
            savestate_auto_save = "true";
            savestate_auto_load = "true";
            savestate_auto_index = "true";
            savestate_max_keep = "10";
            savestate_thumbnail_enable = "true";
            savestate_file_compression = "true";
            quick_menu_show_savestate_submenu = "true";
            block_sram_overwrite = "false";

            # Misc
            cheevos_enable = "false";
            content_runtime_log = "true";
            suspend_screensaver_enable = "true";
          };
        })
      ];
    };
}
