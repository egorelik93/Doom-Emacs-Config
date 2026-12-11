;;; user-lisp/my-ghostel-stty-workaround.el -*- lexical-binding: t; -*-

(require 'doom-lib)
(require 'ghostel)

;; Created by Claude.

;; With direct async, TRAMP runs a separate local ssh for the ghostel shell.
;; ssh copies the modes of its local pty to the remote one, and Emacs creates
;; ptys with -echo and -onlcr.  Ghostel fixes that with stty on the remote;
;; fix it locally too, for remotes that don't have stty.
(defvar connection-local-criteria-alist)
(defun my/ghostel-sane-local-pty-a (fn program args &optional remote-p)
  "Around advice for `ghostel--spawn-via-emacs' (FN PROGRAM ARGS REMOTE-P).
For remote shells, enable direct async for /ssh: while FN runs, and make
the local ssh that it starts run stty first.  Other remote processes are
not affected."
  (if (or (not remote-p)
          (eq system-type 'windows-nt)) ; no local /bin/sh
      (funcall fn program args remote-p)
    ;; Bound only while FN runs.  Don't use `connection-local-set-profiles',
    ;; which changes the global value even inside this binding.
    (let ((connection-local-criteria-alist
           (cons '((:application tramp :protocol "ssh") my/direct-async)
                 connection-local-criteria-alist))
          (wrap (lambda (make-process &rest plist)
                  (let ((command (plist-get plist :command)))
                    ;; The outer call, with :file-handler, passes unchanged.
                    (when (and (not (plist-get plist :file-handler))
                               (equal (car command) "ssh")
                               (member "-t" command))
                      (setq plist (plist-put
                                   (copy-sequence plist) :command
                                   (append '("/bin/sh" "-c"
                                             "stty sane; exec \"$@\"" "sh")
                                           command)))))
                  (apply make-process plist))))
      (advice-add 'make-process :around wrap)
      (unwind-protect
          (funcall fn program args remote-p)
        (advice-remove 'make-process wrap)))))


;; Only defines the profile; the advice decides when it applies.
(connection-local-set-profile-variables 'my/direct-async
                                        '((tramp-direct-async-process . t)))
(advice-add 'ghostel--spawn-via-emacs :around #'my/ghostel-sane-local-pty-a)
;; Created by Claude.  Let connection-local profiles set `ghostel-term'.
(defadvice! my/ghostel-connection-local-term-a (fn)
  :around #'ghostel--remote-term-preamble
  (with-connection-local-variables (funcall fn)))
;; Created by Claude.  Ghostel only passes -l to shells it recognizes, so
;; without this ash doesn't read /etc/profile (and so loses its prompt).
;; "/bin/sh" is the fallback if the login shell can't be detected.
(dolist (method '("ssh" "scp"))
  (setf (alist-get method ghostel-tramp-shells nil nil #'equal)
        '(login-shell "/bin/sh" "-l")))

(provide 'my-ghostel-stty-workaround)
