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
;; Tessera is installed as a portable build in ~/.local/share/tessera, which
;; loads its libraries through a RUNPATH into ~/.local/share/tessera/runtime-profile.
;; greetd runs the greeter as the `greeter` account, which can't read /home/daviwil
;; (mode 700), so the build is copied into the store and started through the
;; runtime profile's own loader, with that profile's lib directory as the
;; library path (which takes precedence over the unreachable RUNPATH).
;;
;; The terminal is only added when the dev build exists, so reconfiguring
;; before it's built changes nothing. The runtime profile is kept alive by its
;; own GC root (it's a profile created under ~/.local/share/tessera).
(define tessera-greeter-build
  "/home/daviwil/.local/share/tessera/builds/tessera-lock-greet-dev")

(define tessera-greeter-terminals
  (if (file-exists? tessera-greeter-build)
      (let* ((profile (canonicalize-path
                       "/home/daviwil/.local/share/tessera/runtime-profile"))
             (loader (string-append profile "/lib/ld-linux-x86-64.so.2"))
             (libs (string-append profile "/lib"))
             (tessera (local-file tessera-greeter-build "tessera-lock-greet-dev"
                                  #:recursive? #t)))
        (list (greetd-terminal-configuration
               (terminal-vt "7")
               (default-session-command
                 (greetd-user-session
                  (command
                   (program-file
                    "tessera-greeter"
                    #~(execl #$loader #$loader "--library-path" #$libs #$tessera
                             "greet" "--palette" "orpiment")))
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
