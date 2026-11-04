(define-module (daviwil systems tessera)
  #:use-module (gnu)
  #:use-module (guix gexp)
  #:use-module (daviwil packages tessera)
  #:export (tessera-session
            tessera-terminals))

;; The packaged Tessera login, shared by every machine that runs it from
;; greetd: graphical VT1 through `tessera greet`, and text recovery on VT2/3.
;; A machine uses it by replacing the inherited greetd terminals:
;;
;;   (greetd-service-type config =>
;;                        (greetd-configuration
;;                         (inherit config)
;;                         (terminals tessera-terminals)))
;;
;; and by listing its host name in common.scm's tty1 login snippet, so the
;; login shell doesn't exec an older ~/.local/bin/tessera first.

(define tessera-session
  (program-file
   "tessera-session"
   #~(begin
       (use-modules (ice-9 ftw))
       (let* ((state (or (getenv "XDG_STATE_HOME")
                         (string-append (getenv "HOME") "/.local/state")))
              (directory (string-append state "/tessera")))
         (unless (file-exists? directory)
           (system* #$(file-append (@ (gnu packages base) coreutils) "/bin/mkdir")
                    "-p" directory))
         (let ((log (open-file (string-append directory "/session-"
                                  (strftime "%Y%m%d-%H%M%S" (localtime (current-time)))
                                  ".log") "a")))
           (dup2 (fileno log) 1)
           (dup2 (fileno log) 2)))
       ;; greetd gives the user no tty on stdin. Keep the same stable socket
       ;; as the old tty1 login, and force matching locker/helper executables.
       (setenv "TESSERA_LOGIN_SESSION" "1")
       (setenv "TESSERA_SOCKET" "wayland-tessera")
       ;; No TESSERA_CONFIG: Tessera reads ~/.config/tessera/config.sgl, the
       ;; dotfiles symlink, so edits and `tessera theme apply` reloads take
       ;; effect without a reconfigure.
       (setenv "PATH" (string-append #$tessera "/bin:" (or (getenv "PATH") "")))
       (execl #$(file-append tessera "/bin/tessera") "tessera"))))

(define tessera-terminals
  (list
   (greetd-terminal-configuration
    (terminal-vt "1")
    (terminal-switch #t)
    (default-session-user "greeter")
    (default-session-command
     (greetd-user-session
      (command (file-append tessera "/bin/tessera"))
      (command-args
       (list "greet" "--palette" "orpiment" "--wallpaper" "drift"
             ;; Preserve the try-out's branding/4K handoff geometry, with the
             ;; small logo tracked here and copied into the store as well.
             "--logo" (local-file "../files/vessel-logo.png")
             "--logo-width" "352" "--logo-height" "112"
             "--handoff-line" "862" "--handoff-line-height" "4"
             "--session"
             #~(string-append "Tessera=" #$tessera-session)))
      (xdg-session-type "wayland"))))
   ;; Recovery: Ctrl+Alt+F2 gives agreety and a shell, without auto-starting
   ;; Tessera. VT3 is a second text login. No VT7 try-out or second compositor.
   (greetd-terminal-configuration (terminal-vt "2")
                                  (default-session-command (greetd-agreety-session)))
   (greetd-terminal-configuration (terminal-vt "3")
                                  (default-session-command (greetd-agreety-session)))))
