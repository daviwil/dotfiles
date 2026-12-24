(define-module (daviwil systems zerocool)
  #:use-module (daviwil utils)
  #:use-module (daviwil systems base)
  #:use-module (daviwil systems common)
  #:use-module (daviwil services vpn)
  #:use-module (daviwil services proton)
  #:use-module (daviwil home-services audio)
  #:use-module (daviwil home-services slate)
  #:use-module (daviwil home-services folio)
  #:use-module (daviwil home-services logsift)
  #:use-module (daviwil home-services video)
  #:use-module (daviwil home-services finance)
  #:use-module (daviwil home-services streaming)
  #:use-module (daviwil packages apple)
  #:use-module (daviwil packages tessera)
  #:use-module (daviwil packages oriel)
  #:use-module (daviwil packages shale)
  #:use-module (daviwil packages slate)
  #:use-module (daviwil packages onepassword)
  #:use-module (daviwil systems tessera)
  #:use-module (gnu)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services sound)
  #:use-module (gnu home services mcron)
  #:use-module (guix gexp)
  #:use-module (gnu packages file-systems)
  #:use-module (gnu services)
  #:use-module (gnu services containers)
  #:use-module (gnu services linux)
  #:use-module (gnu services ssh)
  #:use-module (gnu system)
  #:use-module (gnu system uuid)
  #:use-module (gnu system file-systems)
  #:use-module (gnu system mapped-devices)
  #:use-module (nongnu packages linux))

(operating-system
 (inherit base-operating-system)
 (host-name "zerocool")

 (firmware (list linux-firmware
                 sof-firmware
                 radeon-firmware))

 (kernel-arguments
  ;; This is a temporary fix for GPU hangs until Linux 6.16.0 is out with
  ;; a fix for the underlying issue:
  ;; https://github.com/torvalds/linux/commit/1b824eef269db44d068bbc0de74c94a8e8f9ce02
  (cons* "amdgpu.dcdebugmask=0x10"
         %default-kernel-arguments))

 (mapped-devices
  (list (mapped-device
         (source (uuid "cd03bf08-abcc-4037-8876-73ce1ae341cf"))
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

 ;; vtest is an unprivileged account for testing Vessel user configurations
 ;; from an empty home before they replace Guix Home for daviwil.
 (users (cons (user-account
               (name "vtest")
               (comment "Vessel user configuration test account")
               (group "users")
               (home-directory "/home/vtest")
               (supplementary-groups '("audio" "video" "input")))
              (operating-system-users base-operating-system)))

 (services
  (append
   ;; Replace the inherited terminals: the packaged Tessera login on VT1
   ;; and text recovery on VT2/3, the same as Phantom.
   (modify-services (operating-system-user-services base-operating-system)
     (greetd-service-type config =>
                          (greetd-configuration
                           (inherit config)
                           (terminals tessera-terminals)))
     ;; vtest logs in over SSH with its own key, for Vessel user tests.
     (openssh-service-type config =>
                           (openssh-configuration
                            (inherit config)
                            (authorized-keys
                             (cons (list "vtest"
                                         (plain-file
                                          "vtest.pub"
                                          "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAEfs9k1RtQ5w+er78qzI6QzVzWs/+GXzW2rz5SW2YQ7 vtest@zerocool vessel user test\n"))
                                   (openssh-configuration-authorized-keys
                                    config))))))
    (list
    ;; WireGuard VPN to 0x11.run server (hub and spoke)
    (wireguard-0x11-client-service "10.11.0.2/24")

    ;; Split-tunnel ProtonVPN for AWS us-west-2 only
    (wireguard-proton-split-service)
    proton-watchdog-service

    (guix-home-config
     (home-environment
      (packages (list rcodesign onepassword-cli))
      (services (cons* (simple-service 'tessera-profile home-profile-service-type
                                       (list tessera))
                       (simple-service 'oriel-profile home-profile-service-type
                                       (list oriel))
                       (simple-service 'shale-profile home-profile-service-type
                                       (list shale))
                       (simple-service 'slate-profile home-profile-service-type
                                       (list slate))
                       ;; Leader-owned public Kiln observer; production nightly
                       ;; mcron activation remains a separate cutover step.
                       (simple-service
                        'kiln-nightly-watch home-mcron-service-type
                        (list
                         #~(job
                            '(next-minute (range 0 60 10))
                            (lambda ()
                              (system*
                               "/run/current-system/profile/bin/env" "-C" "/tmp"
                               "HOME=/tmp/kiln-tiers-20261110/observer/home"
                               "XDG_CACHE_HOME=/tmp/kiln-tiers-20261110/observer/cache"
                               "XDG_DATA_HOME=/tmp/kiln-tiers-20261110/observer/data"
                               "SIGIL_HOME=/tmp/kiln-tiers-20261110/observer/sigil-home"
                               "TMPDIR=/tmp/kiln-tiers-20261110/observer/tmp"
                               "/run/current-system/profile/bin/taskset" "-c" "8-11"
                               "/run/current-system/profile/bin/nice" "-n" "19"
                               "/home/daviwil/.sigil/versions/0.24.6/sigil"
                               "/home/daviwil/Ops/workflows/kiln-nightly-watch-run.sgl"
                               "--execute"))
                            "kiln-nightly-watch")))
                       (service home-pipewire-service-type)
                       (service home-video-service-type)
                       ;; Removed for new due to packages that don't build
                       ;;(service home-audio-service-type)
                       (service home-finance-service-type)
                       ;; Browser source is broken in recent OBS builds
                       ;;(service home-streaming-service-type)
                       ;; Hermes agent: removed 2026-08-11, unused in practice.
                       ;; The service definition survives at
                       ;; daviwil/home-services/hermes.scm if it is ever wanted
                       ;; again; dropping it here also stops the hermes-install
                       ;; one-shot doing a `uv tool install` on every activation.
                       ;;(service home-hermes-service-type)
                       ;; Persistent Slate node for remote workspace access.
                       (service home-slate-service-type
                                '("10.11.0.2" . "https://next.useslate.org"))
                       ;; One shared folio MCP server for agent sessions
                       ;; (loopback HTTP on 18765), plus daily log rotation.
                       (service home-folio-service-type)
                       home-folio-log-rotation-service
                       (service home-logsift-service-type
                                '("10.11.0.2" . 5757))
                       common-home-services))))

    ;; System-specific services

    ;; Compressed swap in RAM, so a memory spike slows down instead of
    ;; stalling the whole desktop.  zstd usually packs pages about 3:1.
    (service zram-device-service-type
             (zram-device-configuration
              (size "16G")
              (compression-algorithm 'zstd)))

    ;; Kill the largest runaway process within seconds when memory and
    ;; swap both run low, instead of thrashing until the kernel's own
    ;; OOM killer acts.  Never pick the compositor, login or audio.
    (service earlyoom-service-type
             (earlyoom-configuration
              (minimum-available-memory 5)
              (minimum-free-swap 10)
              (avoid-regexp "^(tessera|greetd|pipewire|wireplumber)$")))

    ;; The accounts Vessel lets activate a user configuration in their
    ;; real home.  Vessel accepts this file only as a regular file that
    ;; root owns and only root can write, with no link on its path, so
    ;; activation writes it here; an etc-service-type entry would be a
    ;; link into the store.  To revoke a grant, take the name out of this
    ;; snippet and reconfigure.  Removing the service leaves the file in
    ;; place, so delete /etc/vessel/real-home-accounts as root as well.
    (simple-service 'vessel-real-home-accounts activation-service-type
                    #~(begin
                        (let* ((directory "/etc/vessel")
                               (file "/etc/vessel/real-home-accounts")
                               (next "/etc/vessel/real-home-accounts.new")
                               (existing (false-if-exception (lstat directory))))
                          (if (and existing
                                   (not (eq? (stat:type existing) 'directory)))
                              ;; A link or a file there is never followed
                              ;; or replaced; Vessel then sees no grant.
                              (format (current-error-port)
                                      "warning: ~a is not a directory; \
the Vessel real-home grant was not written~%"
                                      directory)
                              (begin
                                (unless existing
                                  (mkdir directory))
                                (chown directory 0 0)
                                (chmod directory #o755)
                                (call-with-output-file next
                                  (lambda (port)
                                    (display "# Accounts allowed a real home for vessel user.\n"
                                             port)
                                    (display "vtest\n" port)
                                    (force-output port)
                                    (fsync port)))
                                (chown next 0 0)
                                (chmod next #o644)
                                (rename-file next file))))))

    (service oci-service-type
             (oci-configuration
              (containers
               (list
                (oci-container-configuration
                 (image "jellyfin/jellyfin")
                 (provision "jellyfin")
                 (network "host")
                 (ports
                  '(("8096" . "8096")))
                 (volumes
                  '("jellyfin-config:/config"
                    "jellyfin-cache:/cache"
                    "/home/daviwil/Media:/media")))))))))))
