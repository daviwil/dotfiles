(define-module (daviwil packages onepassword)
  #:use-module (gnu packages)
  #:use-module (guix packages)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix build-system trivial)
  #:use-module (nonguix licenses)
  #:export (onepassword-cli))

;; 1Password ships op as a statically linked Go executable with a detached
;; signature (op.sig) from its code-signing key
;; 3FEF 9748 469A DBE1 5DA7 CA80 AC2D 6274 2012 EA22.  The hash pins the
;; archive whose signature was checked against that key.
(define-public onepassword-cli
  (package
    (name "onepassword-cli")
    (version "2.42.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://cache.agilebits.com/dist/1P/op2/pkg/v"
                           version "/op_linux_amd64_v" version ".zip"))
       (sha256
        (base32 "1rg9xg7bnv6lgpfd3bfkl4v98whickrsks457lxfirs39a2f67r6"))))
    (build-system trivial-build-system)
    (supported-systems '("x86_64-linux"))
    (native-inputs (list (specification->package "unzip")))
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils))
          (let ((bin (string-append #$output "/bin"))
                (unzip (string-append #$(this-package-native-input "unzip")
                                      "/bin/unzip")))
            (mkdir-p bin)
            (invoke unzip "-q" "-o" #$source "op" "-d" bin)
            (chmod (string-append bin "/op") #o555)))))
    (home-page "https://developer.1password.com/docs/cli/")
    (synopsis "1Password command-line tool")
    (description
     "@command{op} reads and manages items in 1Password vaults from the
command line, signing in with an account, a service-account token or the
desktop app.  This package installs 1Password's released static executable.")
    (license (nonfree "https://1password.com/legal/terms-of-service"))))
