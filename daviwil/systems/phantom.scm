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
  #:use-module (daviwil home-services slate)
  #:use-module (daviwil home-services video)
  #:use-module (daviwil home-services streaming)
  #:use-module (daviwil packages tessera)
  #:use-module (daviwil systems tessera)
  #:use-module (daviwil home phantom))

;; Build proof is permitted, but a 0.3.0 graphical login must never deploy.
;; Once the single executable hash in packages/tessera.scm names 0.4.0,
;; this guard no longer needs the explicit build-only opt-in.
(when (and (string=? tessera-executable-sha256
                    "465623ac6c4ae2b47984c05c1ba18a32338a50aadd97296a83a6193cc378ee21")
           (not (equal? (getenv "TESSERA_PACKAGE_PROOF") "1")))
  (error "Tessera 0.3.0 is build-proof only; pin the reviewed 0.4.0 executable before reconfiguring"))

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

    (guix-home-config phantom-home-environment)))))

;; System-specific services
;; (service nvidia-service-type)))))
