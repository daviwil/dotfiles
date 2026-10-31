(define-module (daviwil systems phantom)
  #:use-module (gnu)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services sound)
  #:use-module (gnu services ssh)
  #:use-module (gnu packages file-systems)
  #:use-module (nongnu packages linux)
  #:use-module (nongnu packages nvidia)
  #:use-module (nongnu services nvidia)
  #:use-module (daviwil utils)
  #:use-module (daviwil systems base)
  #:use-module (daviwil systems common)
  #:use-module (daviwil services vpn)
  #:use-module (daviwil home-services slate)
  #:use-module (daviwil home-services video)
  #:use-module (daviwil home-services streaming))

;; Experimental Tessera greeter on VT7, for testing `tessera greet` beside the
;; normal agreety login on VT1-3 (which stays untouched as the way back in).
;;
;; greetd runs the greeter as the `greeter` account, which can't read /home/daviwil
;; (mode 700). Tessera's portable builds load their libraries through a runtime
;; profile under ~/.local/share/tessera (runtime-profile-030 for the 0.3.0
;; candidate, from its docs/examples/guix/manifest.scm), so this greeter build is a copy whose
;; interpreter and RUNPATH point at the store path that profile resolves to.
;; It has to run directly, not through the loader: Tessera starts its helper
;; processes by re-executing /proc/self/exe, which would be the loader.
;;
;; The terminal is only added when the greeter build exists, so reconfiguring
;; before it's built changes nothing. The runtime profile is kept alive by its
;; own GC root (it's a profile created under ~/.local/share/tessera).
;;
;; The 2026-10-31 try-out build (the Tessera 0.3.0 candidate, 786bc8c) is a
;; directory holding an executable named `tessera`, so the store copy keeps
;; that name.
(define tessera-greeter-build
  "/home/daviwil/.local/share/tessera/builds/tessera-tryout-030-786bc8c-greeter")

;; The greeter's Vessel logo. It goes into the store with the build, since the
;; greeter can't read it under /home and a missing --logo stops greet at startup.
(define tessera-greeter-logo
  "/home/daviwil/.local/share/tessera/builds/vessel-logo-030-786bc8c.png")

;; The try-out session build and its config, a copy of ~/.config/tessera/config.sgl
;; with the try-out changes. The build directory goes first on PATH because
;; `tessera lock` and Mod+Control+l find `tessera` through PATH.
(define tessera-tryout-dir
  "/home/daviwil/.local/share/tessera/builds/tessera-tryout-030-786bc8c")
(define tessera-tryout-config
  "/home/daviwil/.local/share/tessera/tryout/config-20261031-030.sgl")

;; The session the greeter starts. greetd sources /etc/profile and ~/.profile,
;; then joins the command with spaces into `sh -c`, so it has to be a single
;; path with no arguments. TESSERA_SOCKET is unset so this session doesn't take
;; the wayland-tessera name the tty1 session holds. It runs the matching
;; build, which recognizes a greetd login without a TTY on stdin; the 0.2.1
;; build doesn't.
(define tessera-greeter-session-program
  (program-file
   "tessera-vt7-session"
   #~(let ((tessera (string-append #$tessera-tryout-dir "/tessera"))
           (log (open-file "/home/daviwil/.local/state/tessera/greeter-session.log" "a")))
       (unsetenv "TESSERA_SOCKET")
       (setenv "TESSERA_CONFIG" #$tessera-tryout-config)
       (setenv "PATH" (string-append #$tessera-tryout-dir ":" (or (getenv "PATH") "")))
       (dup2 (fileno log) 1)
       (dup2 (fileno log) 2)
       (execl tessera tessera))))

(define tessera-greeter-session
  #~(string-append "Tessera=" #$tessera-greeter-session-program))

(define tessera-greeter-terminals
  (if (and (file-exists? tessera-greeter-build)
           (file-exists? tessera-greeter-logo))
      (let ((tessera (local-file tessera-greeter-build "tessera-greeter-dev"
                                 #:recursive? #t))
            (logo (local-file tessera-greeter-logo "tessera-greeter-logo.png")))
        (list (greetd-terminal-configuration
               (terminal-vt "7")
               (default-session-command
                 (greetd-user-session
                  (command
                   (program-file
                    "tessera-greeter"
                    #~(begin
                        ;; greetd doesn't keep the greeter's output, so send it
                        ;; to a log the greeter account can write. Failing to
                        ;; open it must never stop the greeter starting.
                        (let ((log (false-if-exception
                                    (open-file "/tmp/tessera-greeter.log" "a"))))
                          (when log
                            (dup2 (fileno log) 1)
                            (dup2 (fileno log) 2)))
                        (execl #$(file-append tessera "/tessera") #$(file-append tessera "/tessera")
                             "greet" "--palette" "orpiment"
                             "--wallpaper" "drift"
                             "--logo" #$logo
                             "--logo-width" "352" "--logo-height" "112"
                             ;; The gold line is in physical pixels; these
                             ;; are for Phantom's 3840x2160 displays at scale 2.
                             "--handoff-line" "862" "--handoff-line-height" "4"
                             "--session" #$tessera-greeter-session))))
                  (command-args '())
                  (xdg-session-type "wayland"))))))
      '()))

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
     ;; Add the experimental Tessera greeter terminal (see above). The
     ;; terminals accessor isn't exported, hence @@.
     (greetd-service-type config =>
                          (greetd-configuration
                           (inherit config)
                           (terminals
                            (append ((@@ (gnu services base) greetd-terminals) config)
                                    tessera-greeter-terminals)))))
    (list
    ;; WireGuard VPN to 0x11.run server
    (wireguard-0x11-client-service "10.11.0.3/24")

    (guix-home-config
     (home-environment
       (services (cons* (service home-pipewire-service-type)
                        ;(service home-streaming-service-type)
                        (service home-video-service-type)
                        ;; Persistent Slate node for remote workspace access.
                        (service home-slate-service-type
                                 '("10.11.0.3" . "https://next.useslate.org"))
                        common-home-services))))))))

;; System-specific services
;; (service nvidia-service-type)))))
