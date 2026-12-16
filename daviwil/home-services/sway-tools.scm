(define-module (daviwil home-services sway-tools)
  #:use-module (gnu home services)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages image)
  #:use-module (gnu packages wm)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu services)
  #:export (home-sway-tools-service-type))

;; Sway and the programs around it, for machines that don't run Tessera.
;; Tessera has its own lock screen, idle handling, notifications, night light
;; and wallpaper.
(define (home-sway-tools-profile-service config)
  (list sway
        swayidle
        swaylock
        swaybg
        fuzzel
        mako
        gammastep
        grimshot ;; grimshot --notify copy area
        network-manager-applet
        wlopm))

(define home-sway-tools-service-type
  (service-type (name 'home-sway-tools)
                (description "Sway and the desktop tools that go with it.")
                (extensions
                 (list (service-extension
                        home-profile-service-type
                        home-sway-tools-profile-service)))
                (default-value #f)))
