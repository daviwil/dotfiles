(define-module (daviwil packages slate)
  #:use-module (gnu packages)
  #:use-module (guix packages)
  #:use-module (guix base16)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix profiles)
  #:use-module (guix build-system trivial)
  #:use-module ((guix licenses) #:prefix license:)
  #:export (slate slate-executable-sha256))

;; Slate 2026.1 for x86-64 Wayland. The executable reports its release version.
(define slate-executable-sha256
  "af7766885d90ca25c3191bced128c54cee5dd7f9642d4bccaf86fea579c2f803")

;; The Guix providers for the released tree/share/slate/preflight-policy.sgl,
;; including Mesa for EGL, the WebKit sandbox tools, and fallback fonts.
(define runtime-specifications
  '("freetype-with-brotli" "gcc-toolchain" "glib" "libsoup" "libseccomp"
    "gstreamer" "gst-plugins-base" "libepoxy" "wayland" "libxkbcommon"
    "fontconfig" "harfbuzz" "libwebp" "expat" "libpng" "mesa" "libdrm"
    "libgcrypt" "libtasn1" "xz" "sqlite" "lcms" "zlib" "bubblewrap"
    "xdg-dbus-proxy" "font-dejavu" "nss-certs" "dbus" "coreutils"))

(define runtime-profile
  (profile
    (name "slate-fhs-runtime")
    (content (packages->manifest (map specification->package runtime-specifications)))
    ;; Prefer the explicit FreeType with Brotli over propagated FreeType.
    (allow-collisions? #t)
    (locales? #f)))

(define-public slate
  (package
    (name "slate")
    (version (string-append "registry." (substring slate-executable-sha256 0 12)))
    (source
     (origin
       (method url-fetch)
       ;; Switch to the registry CAS URL once Slate is published there.
       (uri "https://useslate.org/download/2026.1/slate-2026.1-linux-amd64")
       (file-name "slate-portable")
       (sha256 (base16-string->bytevector slate-executable-sha256))))
    (build-system trivial-build-system)
    (supported-systems '("x86_64-linux"))
    (inputs (list (list "bash" (specification->package "bash"))
                  (list "coreutils" (specification->package "coreutils"))
                  (list "findutils" (specification->package "findutils"))))
    (native-inputs (list (list "unzip" (specification->package "unzip"))))
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils)
                       (ice-9 binary-ports)
                       (ice-9 popen)
                       (ice-9 regex)
                       (ice-9 textual-ports))
          (define unzip (string-append (assoc-ref %build-inputs "unzip") "/bin/unzip"))
          (define (extract archive entry target)
            (let ((status
                   (with-output-to-file target
                     (lambda () (system* unzip "-p" archive entry)))))
              ;; The outer ZIP's launcher prefix produces warning status 1.
              (unless (and (memv (status:exit-val status) '(0 1))
                           (> (stat:size (stat target)) 0))
                (error "Cannot extract Slate release entry" entry))))

          (define (extract-assets icons docs)
            (extract #$source "tree/bin/slate" "slate-core")
            ;; The inner ZIP is embedded in the ELF, with bytes on both sides.
            ;; ZipInfo locates its directory even when UnZip cannot extract it
            ;; from the ELF. Copy through the end of the comment-free ZIP.
            (let* ((port (open-pipe* OPEN_READ unzip "-Z" "-v" "slate-core"))
                   (listing (get-string-all port))
                   (status (close-pipe port))
                   (actual (string-match "Actual end-cent-dir record offset: +([0-9]+)"
                                         listing))
                   (expected (string-match "Expected end-cent-dir record offset: +([0-9]+)"
                                           listing)))
              (unless (and (memv (status:exit-val status) '(0 1)) actual expected)
                (error "Cannot locate Slate's embedded asset ZIP"))
              (let* ((end (string->number (match:substring actual 1)))
                     (size (string->number (match:substring expected 1))))
                (call-with-input-file "slate-core"
                  (lambda (core)
                    (seek core (- end size) SEEK_SET)
                    (call-with-output-file "slate-assets.zip"
                      (lambda (archive)
                        (put-bytevector archive (get-bytevector-n core (+ size 22))))))))
              (extract "slate-assets.zip" "assets/icons/icon.svg"
                       (string-append icons "/slate.svg"))
              (for-each (lambda (notice)
                          (extract "slate-assets.zip" (string-append "assets/" notice)
                                   (string-append docs "/" (basename notice))))
                        '("icons/icon.svg.license"
                          "LICENSES/LicenseRef-Slate-Brand.txt" "TRADEMARKS.md"))))

          (let* ((out #$output)
                 (bin (string-append out "/bin"))
                 (program (string-append out "/libexec/slate-portable"))
                 (launcher (string-append bin "/slate"))
                 (share (string-append out "/share"))
                 (slate-data (string-append share "/slate"))
                 (fonts (string-append slate-data "/font-runtime"))
                 (icons (string-append share "/icons/hicolor/scalable/apps"))
                 (docs (string-append share "/doc/slate"))
                 (applications (string-append share "/applications")))
            (for-each mkdir-p (list bin (dirname program) fonts icons docs applications))
            (extract-assets icons docs)
            ;; Match the Wayland app ID advertised by the released executable.
            (call-with-output-file (string-append applications "/org.sigil.Slate.desktop")
              (lambda (port)
                (display (string-append
                          "[Desktop Entry]\nType=Application\nName=Slate\n"
                          "GenericName=Editor\nExec=" launcher "\n"
                          "Icon=slate\nTerminal=false\nCategories=Utility;TextEditor;\n")
                         port)))
            ;; WebKit binds /usr/local/share in its sandbox. Copy real files
            ;; here so the launcher can mount them there without store links.
            (copy-recursively (string-append #$runtime-profile "/share/fonts")
                              (string-append fonts "/fonts")
                              #:follow-symlinks? #t)
            (copy-recursively (string-append #$runtime-profile "/etc/fonts/conf.d")
                              (string-append fonts "/conf.d")
                              #:follow-symlinks? #t)
            (call-with-output-file (string-append fonts "/fonts.conf")
              (lambda (port)
                (display (string-append
                          "<?xml version=\"1.0\"?>\n"
                          "<!DOCTYPE fontconfig SYSTEM \"urn:fontconfig:fonts.dtd\">\n"
                          "<fontconfig>\n"
                          "  <dir>/usr/local/share/slate/fonts</dir>\n"
                          ;; The launcher projects the user's Guix profile
                          ;; fonts here; WebKit's sandbox cannot see the store.
                          "  <dir>/usr/local/share/slate-guix-fonts</dir>\n"
                          ;; Not <dir prefix="xdg">: that also scans every
                          ;; XDG_DATA_DIRS fonts directory, which WebKit's
                          ;; sandbox binds full of links into a store it
                          ;; cannot see. Caches written where the links resolve
                          ;; still list those fonts, so Fontconfig picks files
                          ;; WebKit cannot open. Profile fonts come from the
                          ;; projection above; keep only the user's own fonts.
                          "  <dir>~/.local/share/fonts</dir>\n"
                          "  <cachedir prefix=\"xdg\">fontconfig</cachedir>\n"
                          "  <include>/usr/local/share/slate/conf.d</include>\n"
                          "</fontconfig>\n")
                         port)))
            ;; -F supplies the FHS loader and takes a manifest rather than -p.
            (call-with-output-file (string-append slate-data "/runtime.scm")
              (lambda (port)
                (display "(use-modules (guix profiles))\n(profile-manifest " port)
                (write #$runtime-profile port)
                (display ")\n" port)))
            (copy-file #$source program)
            (chmod program #o555)
            (copy-file #$(local-file "../files/slate-fhs-launcher") launcher)
            (substitute* launcher
              (("@BASH@") (string-append (assoc-ref %build-inputs "bash") "/bin/bash"))
              (("@COREUTILS@") (string-append (assoc-ref %build-inputs "coreutils") "/bin"))
              (("@FIND@") (string-append (assoc-ref %build-inputs "findutils") "/bin/find"))
              (("@PROGRAM@") program))
            (chmod launcher #o555)))))
    (home-page "https://useslate.org")
    (synopsis "Editor with workspaces and terminals")
    (description
     "Slate's released portable with a pinned Guix FHS runtime.  The launcher
shares the user's home, session sockets, and Guix tools so Slate terminals can
run the user's login shell.  WebKit retains its web-process sandbox.  Guix must
be on PATH.")
    (license license:agpl3+)))
