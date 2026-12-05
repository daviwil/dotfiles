(define-module (daviwil packages shale)
  #:use-module (guix packages)
  #:use-module (guix base16)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix build-system trivial)
  #:use-module ((guix licenses) #:prefix license:)
  #:export (shale shale-executable-sha256))

;; The single release switch: the released linux-amd64 executable, a static
;; ELF with no dynamic dependencies, served from the registry by its hash.
(define shale-version "0.4.0")

(define shale-executable-sha256
  "e35c30ca01d5f5d2c106a7725a95eeadbee20de6e79237cafb7a7efa24942958")

(define-public shale
  (package
    (name "shale")
    (version shale-version)
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://pkg.usesigil.org/v1/cas/sha256/"
                           shale-executable-sha256))
       (file-name (string-append "shale-" shale-version "-linux-amd64"))
       (sha256 (base16-string->bytevector shale-executable-sha256))))
    (build-system trivial-build-system)
    (supported-systems '("x86_64-linux"))
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils))
          (let ((bin (string-append #$output "/bin")))
            (mkdir-p bin)
            (copy-file #$source (string-append bin "/shale"))
            (chmod (string-append bin "/shale") #o555)))))
    (home-page "https://shaleshell.org")
    (synopsis "Interactive shell with Sigil underneath")
    (description
     "Shale's released static executable.  Shale is an interactive shell
whose commands can hand their output to Sigil as records.")
    (license license:gpl3+)))
