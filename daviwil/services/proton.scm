(define-module (daviwil services proton)
  #:use-module (gnu)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages linux)
  #:use-module (gnu services shepherd)
  #:use-module (gnu services vpn)
  #:use-module (guix gexp)
  #:use-module (daviwil services aws-ranges)
  #:export (wireguard-proton-split-service
            proton-watchdog-service))

;; The tunnel's routes live in their own table.  IP rules decide what uses
;; that table, so traffic can leave the tunnel while the interface stays up
;; and keeps trying to recover.
(define %table 51821)

;; Always present: traffic that already has the tunnel's address uses the
;; tunnel.  Connections opened through it stay in it.
(define %tunnel-address-priority 30000)

;; Added and removed by the watchdog: new connections use the tunnel.
(define %switch-priority 30001)

(define %address "10.2.0.2")

;; Split-tunnel WireGuard connection to ProtonVPN: only the AWS us-west-2
;; ranges go through it, everything else keeps the normal route.  Works
;; around packet loss on the ISP's path to that region.
;;
;; On its own the tunnel carries nothing: `proton-watchdog-service' turns on
;; the rule that sends new connections into it.  Traffic forwarded for
;; containers, and programs that bind to another address, never use it.
;;
;; The private key comes from the Proton WireGuard config and lives outside
;; this repo, readable only by root.
(define* (wireguard-proton-split-service
          #:key
          (interface "wg-proton")
          (port 51821)              ; wg0 already listens on 51820
          (private-key "/var/lib/wireguard/proton-key")
          (server-public-key "IjZE45k3e9mRShauCDk5dvQ7TwXQ1cbYIsNY1M2p+A4=")
          (endpoint "79.127.141.54:51820"))
  (define (delete-rule priority)
    ;; A missing rule is fine, and a failing hook would stop wg-quick.
    (string-append "ip -4 rule del priority " (number->string priority)
                   " 2>/dev/null || true"))
  (service wireguard-service-type
           (wireguard-configuration
            (interface interface)
            (port port)
            (addresses (list (string-append %address "/32")))
            (private-key private-key)
            (table (number->string %table))
            (post-up
             ;; A rule can be left over if the tunnel was not stopped cleanly.
             (list (delete-rule %switch-priority)
                   (delete-rule %tunnel-address-priority)
                   (string-append "ip -4 rule add from " %address
                                  " lookup " (number->string %table)
                                  " priority "
                                  (number->string %tunnel-address-priority))))
            ;; Stopping the tunnel puts everything on the normal route.
            (pre-down
             (list (delete-rule %switch-priority)
                   (delete-rule %tunnel-address-priority)))
            (peers (list (wireguard-peer
                          (name "proton")
                          (public-key server-public-key)
                          (endpoint endpoint)
                          (allowed-ips %aws-us-west-2-ipv4)
                          (keep-alive 25)))))))

;; Moves new connections to the normal route while the tunnel is not working,
;; and back when it is.  See files/proton-watchdog for the rules.
;;
;; Current state:  cat /run/proton-watchdog
;; Log:            /var/log/proton-watchdog.log, one line for each switch
;;
;; Stopping or killing it leaves the route as it is.  It does not require the
;; tunnel's service, because shepherd would then stop it along with the tunnel
;; and not start it again.
(define proton-watchdog-service
  (simple-service
   'proton-watchdog shepherd-root-service-type
   (list
    (shepherd-service
     (provision '(proton-watchdog))
     (requirement '(user-processes))
     (documentation "Route around the Proton tunnel while it is stalled.")
     (start #~(make-forkexec-constructor
               (list #$(file-append guile-3.0 "/bin/guile")
                     "--no-auto-compile" "-e" "main"
                     "-s" #$(local-file "../files/proton-watchdog")
                     #$(scheme-file
                        "proton-watchdog-config"
                        #~((ip . #$(file-append iproute "/sbin/ip"))
                           (status-file . "/run/proton-watchdog")
                           (address . #$%address)
                           (table . #$%table)
                           (priority . #$%switch-priority)
                           ;; Public AWS endpoints that answer /ping.
                           (hosts "dynamodb.us-west-2.amazonaws.com"
                                  "ec2.us-west-2.amazonaws.com")
                           (prefixes #$@%aws-us-west-2-ipv4))))
               #:log-file "/var/log/proton-watchdog.log"))
     (stop #~(make-kill-destructor))))))
