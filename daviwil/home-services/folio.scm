(define-module (daviwil home-services folio)
  #:use-module (gnu services)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu home services admin)
  #:use-module (guix gexp)

  #:export (home-folio-service-type
            home-folio-log-rotation-service))

;;; Runs ONE shared folio MCP server over loopback HTTP for every agent
;;; session, instead of one stdio folio process per session.  Sessions reach
;;; it through claude-ops' folio-mcp.sh, which falls back to a private stdio
;;; folio when this service is down, so stopping it never removes anyone's
;;; folio tools at session start.
;;;
;;; The executable is a STABLE COPY of a released build, not the build
;;; checkout: rebuilding folio must not swap the binary under the running
;;; server.  To upgrade:
;;;
;;;   install -m 0755 ~/Projects/Code/sigil/folio/build/release/bin/folio \
;;;     ~/.local/bin/folio
;;;   herd restart folio-http
;;;
;;; (`install` replaces the file rather than writing into it, so the running
;;; server's executable is never modified in place.)  Clients need no
;;; reconnect: the HTTP transport is stateless.
;;;
;;; claude-ops' stdio fallback and Codex point at this same file
;;; (CLAUDE_OPS_FOLIO_BIN in ~/Ops/.env-claude-ops, and the folio entry in
;;; ~/.codex/config.toml), so the shared server and any fallback session run
;;; one folio version against the one store.
;;;
;;; The service value is the TCP port (an integer).  The server binds
;;; 127.0.0.1 only; folio has no option to bind anything else.

(define %folio-bin "/.local/bin/folio")
(define %folio-root "/Ops/folio")
(define %folio-token "/.config/folio/http.token")
(define %folio-log "/Ops/logs/folio-http.log")

(define (home-folio-activation port)
  ;; The bearer token is created once, here, and never rotated by this
  ;; service.  folio refuses to start unless the file is mode 0600 and holds
  ;; one printable token of 32+ characters; 32 random bytes as hex is 64.
  #~(begin
      (use-modules (guix build utils)
                   (ice-9 binary-ports)
                   (ice-9 format)
                   (rnrs bytevectors))
      (let* ((home (getenv "HOME"))
             (token (string-append home #$%folio-token)))
        (mkdir-p (dirname token))
        (chmod (dirname token) #o700)
        (mkdir-p (dirname (string-append home #$%folio-log)))
        (unless (file-exists? token)
          (let ((bytes (call-with-input-file "/dev/urandom"
                         (lambda (in) (get-bytevector-n in 32))
                         #:binary #t)))
            (unless (and (bytevector? bytes) (= 32 (bytevector-length bytes)))
              (error "folio: could not read 32 random bytes for the HTTP token"))
            ;; Write a temporary file and rename it into place, so an
            ;; interrupted activation never leaves a partial token that the
            ;; file-exists? check above would then keep forever.
            (let* ((partial (string-append token ".partial"))
                   (_ (when (file-exists? partial) (delete-file partial)))
                   (out (fdopen (open-fdes partial (logior O_WRONLY O_CREAT O_EXCL) #o600)
                                "w")))
              (for-each (lambda (byte) (format out "~2,'0x" byte))
                        (bytevector->u8-list bytes))
              (newline out)
              (force-output out)
              (fsync out)
              (close-port out)
              (rename-file partial token)))))))

(define (home-folio-shepherd-service port)
  (list
   (shepherd-service
    (provision '(folio-http))
    (auto-start? #t)
    (respawn? #t)
    (documentation "Shared loopback HTTP folio MCP server for agent sessions.")
    (start
     #~(make-forkexec-constructor
        (list (string-append (getenv "HOME") #$%folio-bin)
              "serve" "--http" #$(number->string port)
              "--token-file" (string-append (getenv "HOME") #$%folio-token)
              ;; info logs startup and failures only.  Raise to debug to see
              ;; one line per tool call; trace also logs every request and
              ;; reply body and grows by hundreds of MB a day.
              "--log-level" "info")
        ;; Shepherd captures stdout/stderr here; folio logs to stderr when no
        ;; --log is given.  Rotated by home-log-rotation-service-type.
        #:log-file (string-append (getenv "HOME") #$%folio-log)
        #:environment-variables
        (cons (string-append "FOLIO_ROOT=" (getenv "HOME") #$%folio-root)
              (default-environment-variables))))
    (stop #~(make-kill-destructor)))))

(define home-folio-service-type
  (service-type
   (name 'home-folio)
   (description "One shared folio MCP server over loopback HTTP.")
   (extensions
    (list (service-extension home-shepherd-service-type
                             home-folio-shepherd-service)
          (service-extension home-activation-service-type
                             home-folio-activation)))
   (default-value 18765)))

;;; Rotates the logs of EVERY home Shepherd service (folio-http and
;;; slate-node today) daily at 04:00, compressed with zstd, keeping 14 days.
;;; Guix's default is weekly with 3 months of history; folio-http at info is
;;; small, but a temporary switch to debug or trace is not.
(define home-folio-log-rotation-service
  (service home-log-rotation-service-type
           (for-home
            (log-rotation-configuration
             (calendar-event #~(calendar-event #:minutes '(0) #:hours '(4)))
             (expiry (* 14 24 60 60))))))
