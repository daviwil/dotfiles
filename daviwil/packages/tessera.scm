(define-module (daviwil packages tessera)
  #:use-module (gnu packages)
  #:use-module (guix packages)
  #:use-module (guix base16)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix build-system trivial)
  #:use-module ((guix licenses) #:prefix license:)
  #:export (tessera tessera-executable-sha256))

;; This is the ONE release switch: the general/linux-amd64 executable SHA-256.
;; Pinned to the Tessera 0.5.2 release build (tessera-0.5.2-linux-amd64 in the
;; release manifest).  Its HOST-LIBRARIES.tsv adds libdbus-1 to the 0.5.0
;; sonames, so dbus is a runtime input.  When pinning a new release,
;; check its manifest and repeat both builds and CLI/config checks.  Phantom
;; refuses the vulnerable 0.3.0 proof pin.
(define tessera-executable-sha256
  "60e7aaa46384daaebac6c4ce83100a37bbb6a269d09ac29703c94295ad441426")

;; From 0.3.0's docs/examples/guix/manifest.scm and the registry's
;; BUILD-MANIFEST.txt / HOST-LIBRARIES.tsv (including the SVG dlopen path).
;; Guix libraries carry their own transitive RUNPATHs. These are the direct
;; ELF dependencies and the libraries Tessera/Sigil opens by name at runtime.
(define runtime-specifications
  '("glibc" "wayland" "libdrm" "libinput" "libseat" "eudev"
    "mesa" "libglvnd" "vulkan-loader" "linux-pam" "libxkbcommon"
    "xkeyboard-config" "pixman" "libxcb" "xcb-util-renderutil"
    "xcb-util-wm" "xcb-util-errors" "cairo" "freetype" "harfbuzz"
    "fontconfig" "librsvg" "glib" "zlib"
    ;; 0.5.1 links libdbus-1 directly at startup.
    "dbus"
    ;; 0.5.0's audio and wifi panels open libpango-1.0 and libpangocairo-1.0
    ;; by name for their text, and the 1.90 "pango" ships only libpango-2.0.
    "pango@1.54"))

(define-public tessera
  (package
    (name "tessera")
    ;; A content identity: the executable itself reports its release version.
    (version (string-append "registry." (substring tessera-executable-sha256 0 12)))
    (source (origin
              (method url-fetch)
              (uri (string-append "https://pkg.usesigil.org/v1/cas/sha256/"
                                  tessera-executable-sha256))
              (file-name "tessera-portable")
              (sha256 (base16-string->bytevector tessera-executable-sha256))))
    (build-system trivial-build-system)
    (supported-systems '("x86_64-linux"))
    (inputs (map specification->package runtime-specifications))
    (native-inputs (map specification->package '("bash" "coreutils" "patchelf")))
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils) (srfi srfi-1) (srfi srfi-13))
          (let* ((out #$output)
                 (bin (string-append out "/bin"))
                 (inputs '#$(map specification->package runtime-specifications))
                 (rpath (string-join (map (lambda (p) (string-append p "/lib")) inputs) ":")))
            (setenv "PATH"
                    (string-join
                     (map (lambda (name)
                            (string-append (assoc-ref %build-inputs name) "/bin"))
                          '("bash" "coreutils" "patchelf")) ":"))
            (mkdir-p bin)
            ;; Do not wrap via ld.so: re-exec through /proc/self/exe must
            ;; reach Tessera, including its native PAM and renderer children.
            (invoke "bash" #$(local-file "../files/patch-tessera")
                    #$source (string-append bin "/tessera")
                    (string-append (assoc-ref %build-inputs "glibc")
                                   "/lib/ld-linux-x86-64.so.2")
                    rpath)
            ;; CLI only; never open a display/GPU during a package build.
            (invoke (string-append bin "/tessera") "--version")))))
    (home-page "https://usetessera.org")
    (synopsis "Tessera Wayland desktop, greeter and screen locker")
    (description "Registry-pinned portable Tessera executable adapted to Guix,
with a store interpreter and runtime library search path.  Its embedded
application archive is preserved when the ELF prefix is patched.")
    (license license:gpl3+)))
