{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.dotfiles.desktop;

  wayland-configs =
    pkgs.runCommand "wayland-configs" {
      nativeBuildInputs = [pkgs.dart-sass];
    } ''
      sass ${./waybar-style.scss} waybar-style.css

      install -Dm644 ${./waybar-config} $out/etc/xdg/configctl/waybar-config
      install -Dm644 waybar-style.css $out/etc/xdg/configctl/waybar-style.css
      install -Dm644 ${./fuzzel.ini} $out/etc/xdg/fuzzel/fuzzel.ini
    '';

  swayPkg = config.programs.sway.package;
  start-session = pkgs.writeShellScript "start-start-session" ''
    mkdir -p ~/.log
    ${pkgs.rustybox}/bin/configctl init 2>&1 | tee /home/ooesili/.log/configctl.log

    ${swayPkg}/bin/${swayPkg.meta.mainProgram} --unsupported-gpu 2>&1 | tee /home/ooesili/.log/sway.log

    /run/current-system/systemd/bin/systemctl --user stop graphical-session.target
  '';

  lock-now = pkgs.writeShellApplication {
    name = "lock-now";
    runtimeInputs = [pkgs.swaylock-effects];
    text = "exec swaylock -f -C ${./swaylock.conf}";
  };
in {
  options.dotfiles.desktop = {
    autoLoginUser = lib.mkOption {
      default = null;
      description = "Automatically login as this user on startup.";
      type = lib.types.nullOr lib.types.str;
    };

    enableNvidia = lib.mkOption {
      default = false;
      description = "Whether to enable NVIDIA graphics drivers.";
      type = lib.types.bool;
    };
  };

  config = {
    environment.systemPackages = [
      lock-now
      wayland-configs
      pkgs.adwaita-icon-theme
      pkgs.dunst
      pkgs.fuzzel
      pkgs.glib # for gsettings
      pkgs.gnome-themes-extra
      pkgs.grim
      pkgs.kdePackages.polkit-kde-agent-1
      pkgs.lxappearance
      pkgs.slurp
      pkgs.swayidle
      pkgs.swaylock-effects
      pkgs.waybar
      pkgs.wev
      pkgs.wl-clipboard
      pkgs.wlogout
      pkgs.wlogout
      pkgs.wlopm
      pkgs.wlr-randr
    ];

    environment.etc."sway/config".source = ./sway.conf;
    environment.etc."sway/config.d/theme.conf".source = ./sway-theme-base16-default-dark.conf;

    boot.extraModprobeConfig = lib.mkIf cfg.enableNvidia ''
      options nvidia_drm modeset=1 fbdev=1
    '';

    security.pam.services.swaylock = {};

    environment.sessionVariables =
      {
        XCURSOR_THEME = "Adwaita";
        XCURSOR_SIZE = "40";
        MOZ_ENABLE_WAYLAND = "1";
        NIXOS_OZONE_WL = "1";
        QT_AUTO_SCREEN_SCALE_FACTOR = "1";
        QT_QPA_PLATFORM = "wayland;xcb";
        QT_QPA_PLATFORMTHEME = "qt5ct";
        QT_WAYLAND_DISABLE_WINDOWDECORATION = "1";
        GDK_BACKEND = "wayland,x11";
        SDL_VIDEO_DRIVER = "wayland";
        CLUTTER_BACKEND = "wayland";
        GTK_THEME = "Adwaita:dark";

        XDG_CACHE_HOME = "$HOME/.local/cache";
        XDG_CONFIG_HOME = "$HOME/.config";
        XDG_DATA_HOME = "$HOME/.local/share";
        XDG_DESKTOP_DIR = "$HOME/desktop";
        XDG_DOCUMENTS_DIR = "$HOME/documents";
        XDG_DOWNLOAD_DIR = "$HOME/downloads";
        XDG_MUSIC_DIR = "$HOME/media/music";
        XDG_PICTURES_DIR = "$HOME/media/img";
        XDG_PUBLICSHARE_DIR = "$HOME/.share";
        XDG_STATE_HOME = "$HOME/.local/state";
        XDG_TEMPLATES_DIR = "$HOME/.templates";
        XDG_VIDEOS_DIR = "$HOME/media/videos";
        XDG_SESSION_TYPE = "wayland";
      }
      // lib.attrsets.optionalAttrs cfg.enableNvidia {
        LIBVA_DRIVER_NAME = "nvidia";
        WLR_NO_HARDWARE_CURSORS = "1";
        GBM_BACKEND = "nvidia-drm";
        NVD_BACKEND = "direct";
        __GLX_VENDOR_LIBRARY_NAME = "nvidia";
        ELECTRON_OZONE_PLATFORM_HINT = "auto";
      };

    programs = {
      sway = {
        enable = true;
        package = pkgs.swayfx;
        wrapperFeatures.gtk = true;
      };
    };

    systemd.user.services = {
      gammastep = {
        inherit (pkgs.waybar.meta) description;
        wantedBy = ["sway-session.target"];
        serviceConfig.ExecStart = "${pkgs.gammastep}/bin/gammastep";
      };

      waybar = {
        inherit (pkgs.waybar.meta) description;
        wantedBy = ["sway-session.target"];
        serviceConfig.ExecStart = pkgs.writeShellScript "start-waybar" ''
          exec ${pkgs.waybar}/bin/waybar \
            --config $XDG_RUNTIME_DIR/configctl/waybar-config \
            --style $XDG_RUNTIME_DIR/configctl/waybar-style.css
        '';
      };

      swayidle = {
        inherit (pkgs.swayidle.meta) description;
        wantedBy = ["sway-session.target"];
        serviceConfig.ExecStart = "${pkgs.swayidle}/bin/swayidle -w -C ${./swayidle.conf}";
        path = [
          lock-now
          config.programs.sway.package
        ];
      };

      xwayland-satellite = {
        inherit (pkgs.xwayland-satellite.meta) description;
        wantedBy = ["sway-session.target"];
        serviceConfig.ExecStart = "${pkgs.xwayland-satellite}/bin/xwayland-satellite :1";
      };
    };

    # https://github.com/danth/stylix

    services.greetd = {
      enable = true;
      settings = {
        vt = 1;
        default_session = {
          command = start-session;
          user = cfg.autoLoginUser;
        };
      };
    };

    services.geoclue2.enable = true;

    services.keyd = {
      enable = true;

      keyboards = {
        framework = {
          ids = ["0001:0001:09b4e68d"];
          settings = {
            main = {
              capslock = "overload(control, esc)";
              leftmeta = "layer(alt)";
              leftalt = "layer(meta)";
              rightalt = "layer(meta)";
              leftcontrol = "layer(overlay)";
            };

            overlay = {
              # nav
              h = "left";
              j = "down";
              k = "up";
              l = "right";
              y = "home";
              u = "pagedown";
              i = "pageup";
              o = "end";

              # media
              z = "previoussong";
              x = "playpause";
              c = "nextsong";
            };
          };
        };
      };
    };

    xdg.portal = {
      enable = true;
      extraPortals =
        [
          pkgs.xdg-desktop-portal
          pkgs.xdg-desktop-portal-wlr
          pkgs.xdg-desktop-portal-gtk
        ]
        # the nvidia patches automatically enable the hyprland desktop portal
        # ++ lib.optional (!cfg.enableNvidia) pkgs.xdg-desktop-portal-hyprland
        ;
    };

    xdg.mime.defaultApplications = {
      "text/html" = "firefox.desktop";
      "x-scheme-handler/http" = "firefox.desktop";
      "x-scheme-handler/https" = "firefox.desktop";
    };
  };
}
