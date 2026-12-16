(define-module (daviwil home-services desktop)
  #:use-module (daviwil packages fonts)
  #:use-module (gnu)
  #:use-module (gnu home services)
  #:use-module (gnu packages)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:export (home-desktop-service-type))

(use-package-modules admin bash compression curl fonts freedesktop gimp glib gnome gnome-xyz
                     gstreamer image image-viewers kde-frameworks linux lsof music package-management
                     password-utils pdf pulseaudio shellutils ssh terminals tmux
                     video vim web-browsers wget wm xdisorg xorg)

(define (home-desktop-profile-service config)
  (list sway
        swayidle
        swaylock
        fuzzel
        wl-clipboard
        mako
        foot
        gammastep
        grimshot ;; grimshot --notify copy area
        grim      ;; Tessera's screenshot script calls grim, slurp and
        slurp     ;; notify-send by name
        libnotify
        network-manager-applet
        swaybg ;; Tessera runs it for the wallpaper (Sway brings its own copy)
        wlopm  ;; output power on/off, for swayidle under Tessera

        ;; Compatibility for older Xorg applications
        xorg-server-xwayland

        ;; Flatpak and XDG utilities
        flatpak
        xdg-desktop-portal
        xdg-desktop-portal-gtk
        xdg-desktop-portal-wlr
        xdg-utils ;; For xdg-open, etc
        xdg-dbus-proxy
        shared-mime-info
        (list glib "bin")

        ;; Appearance
        matcha-theme
        papirus-icon-theme
        breeze-icons ;; For KDE apps
        gnome-themes-extra
        adwaita-icon-theme

        ;; Fonts
        font-jost
        font-iosevka-ss08
        font-iosevka-aile
        font-microsoft-cascadia
        font-jetbrains-mono
        font-google-noto
        font-google-noto-emoji
        font-liberation
        font-awesome

        ;; Remote terminal access
        tmux
        mosh
        fzf

        ;; Browsers
        (specification->package "qtwayland@5")
        ;qutebrowser
        ;vimb

        ;; Authentication
        password-store

        ;; Audio devices and media playback
        mpv
        mpv-mpris
        yt-dlp
        playerctl
        gstreamer
        gst-plugins-base
        gst-plugins-good
        gst-plugins-bad
        gst-plugins-ugly
        gst-libav
        alsa-utils
        pavucontrol

        ;; Graphics
        swayimg
        gimp

        ;; PDF reader
        zathura
        zathura-pdf-mupdf

        ;; Terminal editor
        neovim

        ;; Shell completions, for Bash and Shale
        bash-completion

        ;; General utilities
        curl
        wget
        openssh
        zip
        unzip
        trash-cli

        ;; System monitoring and network tools
        btop
        lsof
        netcat
        (specification->package+output "bind" "utils")))

(define (home-desktop-environment-variables config)
  '(("_JAVA_AWT_WM_NONREPARENTING" . "1")))

(define home-desktop-service-type
  (service-type (name 'home-desktop)
                (description "My desktop environment service.")
                (extensions
                 (list (service-extension
                        home-profile-service-type
                        home-desktop-profile-service)
                       (service-extension
                        home-environment-variables-service-type
                        home-desktop-environment-variables)))
                (default-value #f)))
