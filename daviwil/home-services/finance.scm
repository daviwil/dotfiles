(define-module (daviwil home-services finance)

  #:use-module (gnu home services)
  #:use-module (gnu services)
  #:use-module (gnu packages finance)
  #:export (home-finance-service-type))

(define (home-finance-profile-service config)
  (list hledger))

(define home-finance-service-type
  (service-type (name 'home-finance)
                (description "Tools for finance management.")
                (extensions
                 (list (service-extension
                        home-profile-service-type
                        home-finance-profile-service)))
                (default-value #f)))
