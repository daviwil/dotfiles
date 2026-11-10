(define-module (daviwil packages apple)
  #:use-module (guix build-system copy)
  #:use-module (guix download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages))

(define-public rcodesign
  (package
    (name "rcodesign")
    (version "0.29.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/indygreg/apple-platform-rs/releases/download/"
             "apple-codesign/"
             version
             "/apple-codesign-"
             version
             "-x86_64-unknown-linux-musl.tar.gz"))
       ;; Verified against the release's SHA256SUMS and per-asset checksum.
       (sha256
        (base32 "00h0c0pg07vqk7g0pwj1mb58pawjxwm4q3ls9sv1fhpfv3nmrs6v"))))
    (build-system copy-build-system)
    (arguments
     '(#:install-plan '(("rcodesign" "bin/"))
       ;; Keep the upstream static musl executable unchanged.
       #:strip-binaries? #f))
    (supported-systems '("x86_64-linux"))
    (home-page "https://github.com/indygreg/apple-platform-rs")
    (synopsis "Sign and notarize Apple software from Linux")
    (description
     "Apple Codesign provides the rcodesign command for signing Mach-O binaries
and Apple application bundles, inspecting code signatures, and submitting
software for notarization.  This package installs the upstream static Linux
executable, allowing Apple software to be signed without macOS.")
    (license license:mpl2.0)))
