;;; autoload/my-ghostel-ssh.el -*- lexical-binding: t; -*-
;;;###if (modulep! :term ghostel)

;; Created by Claude.

;; Fallback for hosts where a TRAMP ghostel shell doesn't work, e.g. BusyBox
;; without stty: such a shell inherits -echo and -onlcr from the pty Emacs
;; creates, and can't undo it.  Running ssh in a local ghostel terminal avoids
;; that pty, while `default-directory' still points at the remote.
(defconst my/ghostel-ssh-prompt-regexp
  (rx string-start
      (group (+ (not (any " \t\n:@"))) "@" (+ (not (any " \t\n:@"))))
      ":" (group (any "~/") (*? nonl))
      (any "#$") (? " ") string-end)
  "Match a whole \"user@host:/path# \" prompt with nothing typed after it.
Group 1 is user@host and group 2 is the directory.")

(defvar-local my/ghostel-ssh--identity nil
  "The user@host of the first prompt seen in this buffer.")

(defvar-local my/ghostel-ssh--last-line nil
  "The cursor line at the previous directory check.")

(defun my/ghostel-ssh--cursor-line ()
  "Return the line up to the terminal cursor, joining soft-wrapped rows.
Return nil if there is no cursor, or if there is text after it."
  (when-let* ((cursor (ghostel-cursor-point))
              ((<= cursor (point-max))))
    (save-excursion
      (goto-char cursor)
      (when (looking-at-p "[ \t]*$")
        (forward-line 0)
        (while (and (not (bobp)) (get-text-property (1- (point)) 'ghostel-wrap))
          (forward-line -1))
        (substring-no-properties
         (ghostel--filter-soft-wraps (buffer-substring (point) cursor)))))))

(defun my/ghostel-ssh--track-directory (buffer prefix)
  "Set BUFFER's `default-directory' from the prompt at the cursor.
PREFIX is the TRAMP prefix of the remote.  To avoid being fooled by
output, the prompt must be unchanged since the previous check, and have
the same user@host as the first one seen."
  (with-current-buffer buffer
    (let* ((line (my/ghostel-ssh--cursor-line))
           (stable (equal line my/ghostel-ssh--last-line)))
      (setq my/ghostel-ssh--last-line line)
      (when (and stable line (string-match my/ghostel-ssh-prompt-regexp line))
        (let ((identity (match-string 1 line))
              (path (match-string 2 line)))
          (unless my/ghostel-ssh--identity
            (setq my/ghostel-ssh--identity identity))
          (when (equal identity my/ghostel-ssh--identity)
            (setq default-directory (file-name-as-directory (concat prefix path))
                  list-buffers-directory default-directory)))))))

(defun my/ghostel-ssh-command (directory)
  "Return the remote command that starts a login shell in DIRECTORY."
  ;; A relative path works for "~/", since ssh starts in the home directory.
  (let ((dir (string-remove-prefix "~" (string-remove-prefix "~/" directory))))
    (concat
     (unless (string-empty-p dir)
       (format "cd %s; " (tramp-shell-quote-argument dir)))
     "TERM=xterm-256color; export TERM; "
     "exec \"${SHELL:-/bin/sh}\" -l")))

;;;###autoload
(defun my/ghostel-ssh (directory)
  "Open a local ghostel terminal running ssh, starting in remote DIRECTORY.
DIRECTORY is a TRAMP directory name using an ssh-like method.  Interactively,
use `default-directory' if it is remote; otherwise, or with a prefix
argument, prompt for a host.  `default-directory' then follows the remote
shell as long as its prompt looks like \"user@host:/path#\"; nothing is
written to the remote.  Multi-hop names are not supported; use
ProxyJump in the ssh config instead."
  (interactive
   (list (if (and (file-remote-p default-directory) (not current-prefix-arg))
             default-directory
           (format "/ssh:%s:" (read-string "SSH to ([user@]host[#port]): ")))))
  (require 'ghostel)
  (require 'tramp-sh)
  (let* ((vec (tramp-dissect-file-name directory))
         (user (tramp-file-name-user vec))
         (host (tramp-file-name-host vec))
         (port (tramp-file-name-port vec))
         (destination (concat (and user (concat user "@")) host)))
    (unless (member (tramp-file-name-method vec) '("ssh" "sshx" "scp" "scpx" "rpc"))
      (user-error "Not an ssh-like TRAMP method: %s" (tramp-file-name-method vec)))
    (when (tramp-file-name-hop vec)
      (user-error "Multi-hop TRAMP names are not supported"))
    (let* ((default-directory (expand-file-name "~/"))
           ;; TRAMP's ControlMaster options, so that we share its
           ;; connection and don't have to authenticate again.
           (sharing (split-string-and-unquote
                     (format-spec (or (tramp-ssh-or-plink-options vec) "")
                                  nil 'ignore)))
           (buffer (generate-new-buffer (format "*ssh %s*" destination))))
      (pop-to-buffer buffer)
      (ghostel-exec buffer "ssh"
                    (append sharing
                            (and port (list "-p" (format "%s" port)))
                            (list "-t" destination
                                  (my/ghostel-ssh-command
                                   (tramp-file-name-localname vec)))))
      ;; Set only after spawning, so that ssh itself runs locally.
      (with-current-buffer buffer
        (setq default-directory (file-name-as-directory directory)
              list-buffers-directory default-directory)
        (let ((timer (run-with-timer 0.5 0.5 #'my/ghostel-ssh--track-directory
                                     buffer (file-remote-p directory))))
          (add-hook 'kill-buffer-hook (lambda () (cancel-timer timer)) nil t)))
      buffer)))
