(define-module (daviwil home-services logsift)
  #:use-module (gnu services)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (guix gexp)

  #:export (home-logsift-service-type))

(define %logsift-bin "/.local/bin/logsift")

(define %logsift-log-dir "/.local/var/log")

(define (home-logsift-activation config)
  #~(begin
      (use-modules (guix build utils))
      (mkdir-p (string-append (getenv "HOME") #$%logsift-log-dir))))

(define (home-logsift-shepherd-service config)
  (let ((address (car config))
        (port (cdr config)))
    (list
     (shepherd-service
      (provision '(logsift))
      (auto-start? #t)
      (respawn? #t)
      (documentation "Run logsift.")
      (start
       #~(make-forkexec-constructor
          (list (string-append (getenv "HOME") #$%logsift-bin)
                "serve"
                "--address" #$address
                "--port" #$(number->string port))
          #:log-file (string-append (getenv "HOME")
                                    #$%logsift-log-dir "/logsift.log")))
      (stop #~(make-kill-destructor))))))

(define home-logsift-service-type
  (service-type
   (name 'home-logsift)
   (description "Run logsift.")
   (extensions
    (list (service-extension home-shepherd-service-type
                             home-logsift-shepherd-service)
          (service-extension home-activation-service-type
                             home-logsift-activation)))
   (default-value '("127.0.0.1" . 8425))))
