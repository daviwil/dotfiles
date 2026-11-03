(define-module (daviwil systems phantom)
  #:use-module (gnu)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services sound)
  #:use-module (gnu services ssh)
  #:use-module (gnu packages file-systems)
  #:use-module (gnu packages glib)
  #:use-module (nongnu packages linux)
  #:use-module (nongnu packages nvidia)
  #:use-module (nongnu services nvidia)
  #:use-module (daviwil utils)
  #:use-module (daviwil systems base)
  #:use-module (daviwil systems common)
  #:use-module (daviwil services vpn)
  #:use-module (daviwil services proton)
  #:use-module (daviwil home-services slate)
  #:use-module (daviwil home-services video)
  #:use-module (daviwil home-services streaming)
  #:use-module (daviwil packages tessera)
  #:use-module (daviwil home phantom))

;; Build proof is permitted, but a 0.3.0 graphical login must never deploy.
;; Once the single executable hash in packages/tessera.scm names 0.4.0,
;; this guard no longer needs the explicit build-only opt-in.
(when (and (string=? tessera-executable-sha256
                    "465623ac6c4ae2b47984c05c1ba18a32338a50aadd97296a83a6193cc378ee21")
           (not (equal? (getenv "TESSERA_PACKAGE_PROOF") "1")))
  (error "Tessera 0.3.0 is build-proof only; pin the reviewed 0.4.0 executable before reconfiguring"))

(define tessera-session
  (program-file
   "tessera-session"
   #~(begin
       (use-modules (ice-9 ftw))
       (let* ((state (or (getenv "XDG_STATE_HOME")
                         (string-append (getenv "HOME") "/.local/state")))
              (directory (string-append state "/tessera")))
         (unless (file-exists? directory)
           (system* #$(file-append (@ (gnu packages base) coreutils) "/bin/mkdir")
                    "-p" directory))
         (let ((log (open-file (string-append directory "/session-"
                                  (strftime "%Y%m%d-%H%M%S" (localtime (current-time)))
                                  ".log") "a")))
           (dup2 (fileno log) 1)
           (dup2 (fileno log) 2)))
       ;; greetd gives the user no tty on stdin. Keep the same stable socket
       ;; as the old tty1 login, and force matching locker/helper executables.
       (setenv "TESSERA_LOGIN_SESSION" "1")
       (setenv "TESSERA_SOCKET" "wayland-tessera")
       ;; No TESSERA_CONFIG: Tessera reads ~/.config/tessera/config.sgl, the
       ;; dotfiles symlink, so edits and `tessera theme apply` reloads take
       ;; effect without a reconfigure.
       (setenv "PATH" (string-append #$tessera "/bin:" (or (getenv "PATH") "")))
       (execl #$(file-append tessera "/bin/tessera") "tessera"))))

(define tessera-terminals
  (list
   (greetd-terminal-configuration
    (terminal-vt "1")
    (terminal-switch #t)
    (default-session-user "greeter")
    (default-session-command
     (greetd-user-session
      (command (file-append tessera "/bin/tessera"))
      (command-args
       (list "greet" "--palette" "orpiment" "--wallpaper" "drift"
             ;; Preserve the try-out's branding/4K handoff geometry, with the
             ;; small logo tracked here and copied into the store as well.
             "--logo" (local-file "../files/vessel-logo.png")
             "--logo-width" "352" "--logo-height" "112"
             "--handoff-line" "862" "--handoff-line-height" "4"
             "--session"
             #~(string-append "Tessera=" #$tessera-session)))
      (xdg-session-type "wayland"))))
   ;; Recovery: Ctrl+Alt+F2 gives agreety and a shell, without auto-starting
   ;; Tessera. VT3 is a second text login. No VT7 try-out or second compositor.
   (greetd-terminal-configuration (terminal-vt "2")
                                  (default-session-command (greetd-agreety-session)))
   (greetd-terminal-configuration (terminal-vt "3")
                                  (default-session-command (greetd-agreety-session)))))

(operating-system
 (inherit base-operating-system)
 (host-name "phantom")

 (firmware (list linux-firmware))

 ;; (kernel-arguments
 ;;  (append
 ;;   '("modprobe.blacklist=nouveau"
 ;;     "nvidia_drm.modeset=1")
 ;;   %default-kernel-arguments))

 (mapped-devices
  (list (mapped-device
         (source (uuid "cee84d1e-3918-4148-9aac-ecd4dd1fd04f"))
         (target "system-root")
         (type luks-device-mapping))))

 (file-systems (cons*
                (file-system
                 (device (file-system-label "system-root"))
                 (mount-point "/")
                 (type "ext4")
                 (dependencies mapped-devices))
                (file-system
                 (device "/dev/nvme0n1p1")
                 (mount-point "/boot/efi")
                 (type "vfat"))
                %base-file-systems))

 ;; (packages
 ;;  (cons* nvidia-exec
 ;;         %base-packages))

 (services
  (append
   ;; sshd without PAM, so SSH logins don't create elogind sessions: here they
   ;; leak as "closing" and eventually block every login (2026-10-15).
   (modify-services (operating-system-user-services base-operating-system)
     (openssh-service-type config =>
                           (openssh-configuration
                            (inherit config)
                            (use-pam? #f)))
     ;; Replace the inherited terminals: graphical VT1 and text recovery VT2/3.
     (greetd-service-type config =>
                          (greetd-configuration
                           (inherit config)
                           (terminals tessera-terminals))))
    (list
    ;; WireGuard VPN to 0x11.run server
    (wireguard-0x11-client-service "10.11.0.3/24")

    ;; Split-tunnel ProtonVPN for AWS us-west-2 only
    (wireguard-proton-split-service)
    (guix-home-config phantom-home-environment)))))

;; System-specific services
;; (service nvidia-service-type)))))
