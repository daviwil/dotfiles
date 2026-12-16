(define-module (daviwil home-services emacs)
  #:use-module (daviwil packages emacs)
  #:use-module (gnu packages)
  #:use-module (gnu packages emacs)
  #:use-module (gnu packages emacs-xyz)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages rust-apps)
  #:use-module (gnu packages imagemagick)
  #:use-module (gnu home services)
  #:use-module (gnu services)
  #:use-module (gnu services configuration)
  #:use-module (guix gexp)
  #:use-module (guix transformations)

  #:export (home-emacs-config-service-type))

(define (home-emacs-config-profile-service config)
  (list
   emacs-next-pgtk

   ;; Controlling the system, mostly through autoloaded commands
   emacs-bluetooth
   emacs-daemons
   emacs-pulseaudio-control
   emacs-docker
   emacs-mpv

   emacs-janet-mode

   emacs-pinentry
   pinentry-emacs

   imagemagick  ;; for image-dired

   emacs-consult
   emacs-wgrep

   emacs-default-text-scale

   emacs-password-store
   emacs-auth-source-pass

   emacs-xclip

   emacs-org
   emacs-denote
   emacs-consult-notes
   emacs-logos
   emacs-howm

   emacs-magit

   git
   (list git "send-email")

   ripgrep ;; For consult-ripgrep

   emacs-typescript-mode

   emacs-geiser

   emacs-orgalist
   emacs-markdown-mode

   emacs-eat
   emacs-xterm-color
   emacs-exec-path-from-shell

   emacs-pcmpl-args

   emacs-tracking

   emacs-telega
   emacs-jabber

   emacs-guix))

(define home-emacs-config-service-type
  (service-type (name 'home-emacs-config)
                (description "Applies my personal Emacs configuration.")
                (extensions
                 (list (service-extension
                        home-profile-service-type
                        home-emacs-config-profile-service)))
                (default-value #f)))
