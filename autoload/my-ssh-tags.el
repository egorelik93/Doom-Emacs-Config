;;; autoload/my-ssh-tags.el -*- lexical-binding: t; -*-

;; Created by Claude.

;; Tags in the ssh config name connection-local profiles.  For example,
;; "Tag busybox,foo" under a Host applies the profiles `busybox' and `foo'
;; (those that are defined) to TRAMP connections to that host.
(defvar connection-local-criteria-alist)
(defvar connection-local-profile-alist)

(defvar my/ssh-tags-cache (make-hash-table :test #'equal)
  "Cache for `my/ssh-tags'.")

(defun my/ssh-tags (host &optional user)
  "Return the list of tags the ssh config gives HOST, logging in as USER.
The Tag value is split at commas.  Results are cached; after editing the
ssh config, use `my/ssh-tags-clear-cache'."
  (with-memoization (gethash (cons user host) my/ssh-tags-cache)
    (let ((default-directory (expand-file-name "~/"))) ; run ssh locally
      (with-temp-buffer
        ;; -G prints the configuration without connecting.
        (when (and (eql 0 (ignore-errors
                            (apply #'call-process "ssh" nil '(t nil) nil
                                   "-G" (append (and user (list "-l" user))
                                                (list "--" host)))))
                   (progn (goto-char (point-min))
                          (re-search-forward "^tag \\(.+\\)$" nil t)))
          (split-string (match-string 1) "," t "[ \t]+"))))))

;;;###autoload
(defun my/ssh-tags-clear-cache ()
  "Forget cached ssh tags."
  (interactive)
  (clrhash my/ssh-tags-cache))

;;;###autoload
(defun my/ssh-tag-profiles-a (fn criteria)
  "Around advice for `hack-connection-local-variables' (FN CRITERIA).
Also apply the profiles named by the host's ssh tags.  They take
precedence over other connection-local profiles."
  (let* ((host (plist-get criteria :machine))
         (profiles
          (and host
               (member (plist-get criteria :protocol)
                       '("ssh" "sshx" "scp" "scpx" "rpc" "sshwsl"))
               (seq-filter (lambda (profile)
                             (assq profile connection-local-profile-alist))
                           (mapcar #'intern
                                   (my/ssh-tags host (plist-get criteria :user))))))
         (connection-local-criteria-alist
          (if profiles
              (cons (cons (list :machine host) profiles)
                    connection-local-criteria-alist)
            connection-local-criteria-alist)))
    (funcall fn criteria)))

;;;###autoload
(advice-add 'hack-connection-local-variables :around #'my/ssh-tag-profiles-a)
