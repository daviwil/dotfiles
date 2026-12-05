(define-module (daviwil packages oriel)
  #:use-module (gnu packages)
  #:use-module (guix packages)
  #:use-module (guix base16)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix profiles)
  #:use-module (guix build-system trivial)
  #:use-module ((guix licenses) #:prefix license:)
  #:export (oriel oriel-executable-sha256))

;; The single release switch. The executable reports its release version.
;; Oriel 0.2.0 (oriel-0.2.0-linux-x86_64) still requires a writable runtime
;; cache and an FHS environment; keep the released executable intact until
;; read-only unpacked mode exists.
(define oriel-executable-sha256
  "430fea616cdfdcd8f4dacf3ca260d3262bdec6660e90037447d74ec36e973cac")

;; From the released artifact's share/sigil/install-policy.sgl Guix command.
;; Mesa supplies EGL: adding libglvnd separately can override that provider.
(define runtime-specifications
  '("gcc-toolchain" "glib" "glib-networking" "libsoup" "gstreamer"
    "gst-plugins-base" "gst-plugins-good" "gst-plugins-bad" "gst-libav"
    "mesa" "libdrm" "libepoxy" "expat" "fontconfig" "freetype-with-brotli"
    "libgcrypt" "libgpg-error" "harfbuzz" "lcms" "libpng" "libseccomp"
    "sqlite" "libtasn1" "wayland" "libwebp" "woff2" "libxkbcommon"
    "zlib" "xz" "bubblewrap" "xdg-dbus-proxy" "font-dejavu" "nss-certs"
    "dbus" "coreutils" "util-linux"))

(define runtime-profile
  (profile
    (name "oriel-fhs-runtime")
    (content (packages->manifest (map specification->package runtime-specifications)))
    ;; Match guix shell's profile policy for propagated package variants.
    (allow-collisions? #t)
    (locales? #f)))

(define-public oriel
  (package
    (name "oriel")
    (version (string-append "registry." (substring oriel-executable-sha256 0 12)))
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://pkg.usesigil.org/v1/cas/sha256/"
                           oriel-executable-sha256))
       (file-name "oriel-portable")
       (sha256 (base16-string->bytevector oriel-executable-sha256))))
    (build-system trivial-build-system)
    (supported-systems '("x86_64-linux"))
    (inputs (list (list "runtime" runtime-profile)
                  (list "bash" (specification->package "bash"))
                  (list "coreutils" (specification->package "coreutils"))))
    (native-inputs (list (list "unzip" (specification->package "unzip"))))
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils))
          (let* ((out #$output)
                 (bin (string-append out "/bin"))
                 (program (string-append out "/libexec/oriel-portable"))
                 (launcher (string-append bin "/oriel")))
            (mkdir-p bin)
            (mkdir-p (dirname program))
            (mkdir-p (string-append out "/share/oriel"))
            (mkdir-p (string-append out "/share/applications"))
            (mkdir-p (string-append out "/share/icons/hicolor/scalable/apps"))
            ;; The appended ZIP's ELF prefix produces an unzip warning, status 1.
            (let* ((icon (string-append out "/share/icons/hicolor/scalable/apps/oriel.svg"))
                   (unzip (string-append (assoc-ref %build-inputs "unzip") "/bin/unzip"))
                   (status
                    (with-output-to-file icon
                      (lambda ()
                        ;; The app icon the release's own Linux installer uses.
                        (system* unzip "-p" #$source "tree/assets/icon/oriel-app-icon.svg")))))
              (unless (and (memv (status:exit-val status) '(0 1))
                           (> (stat:size (stat icon)) 0))
                (error "Cannot extract the released Oriel icon")))
            (call-with-output-file (string-append out "/share/applications/oriel.desktop")
              (lambda (port)
                (display (string-append
                          "[Desktop Entry]\nType=Application\nName=Oriel\nGenericName=Web Browser\n"
                          "Comment=Keyboard-driven Wayland web browser\n"
                          "Exec=" bin "/oriel %u\nIcon=oriel\nTerminal=false\nStartupWMClass=oriel-shell\n"
                          "Categories=Network;WebBrowser;\n"
                          "MimeType=x-scheme-handler/http;x-scheme-handler/https;text/html;\n")
                         port)))
            ;; -F adds Guix's FHS glibc, which cannot be combined with -p.
            ;; A manifest retains these exact profile entries while allowing
            ;; Guix to add its standard FHS loader.
            (call-with-output-file (string-append out "/share/oriel/runtime.scm")
              (lambda (port)
                (display "(use-modules (guix profiles))\n(profile-manifest " port)
                (write #$runtime-profile port)
                (display ")\n" port)))
            (copy-file #$source program)
            (chmod program #o555)
            (copy-file #$(local-file "../files/oriel-fhs-launcher") launcher)
            (substitute* launcher
              (("@BASH@") (string-append (assoc-ref %build-inputs "bash") "/bin/bash"))
              (("@COREUTILS@") (string-append (assoc-ref %build-inputs "coreutils") "/bin"))
              (("@PROGRAM@") program))
            (chmod launcher #o555)))))
    (home-page "https://orielbrowser.com")
    (synopsis "Keyboard-driven Wayland web browser")
    (description
     "Oriel's released portable executable with a pinned Guix runtime profile.
The launcher uses Guix's FHS library layout with the user's full home directory
and ordinary session runtime directory, session bus, portals and audio sockets.
WebKit retains its own web-process sandbox.  Guix must be available on PATH.
The portable runtime is extracted into the user's cache.  This package does not
register a default browser or run the per-user installer.")
    (license license:gpl3+)))
