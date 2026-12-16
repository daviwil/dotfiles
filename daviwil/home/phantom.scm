(define-module (daviwil home phantom)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services sound)
  #:use-module (gnu services)
  #:use-module (daviwil systems common)
  #:use-module (daviwil packages tessera)
  #:use-module (daviwil home-services slate)
  #:use-module (daviwil home-services sway-tools)
  #:use-module (daviwil home-services video)
  #:export (phantom-home-environment))

;; Shared by `guix home build` and Phantom's system Home service, so both
;; validate the same environment. Existing desktop packages keep swaylock.
(define phantom-home-environment
  (home-environment
   (services
    (cons* (simple-service 'tessera-profile home-profile-service-type (list tessera))
           (service home-pipewire-service-type)
           (service home-video-service-type)
           (service home-sway-tools-service-type)
           (service home-slate-service-type
                    '("10.11.0.3" . "https://next.useslate.org"))
           common-home-services))))

phantom-home-environment
