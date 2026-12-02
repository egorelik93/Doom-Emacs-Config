;;; modules/tools/agent-shell/config.el -*- lexical-binding: t; -*-

(defvar my-agent-shell-dot-location "~/.agent-shell/")
(defvar my-agent-shell-transcript-location "~/.agent-shell/transcripts/")

(use-package! agent-shell
  :defer t
  :config

  (defun my/agent-shell-dot-location-subdir (subdir)
    (let* ((cwd (string-remove-suffix "/" (agent-shell-cwd)))
           (sanitized (replace-regexp-in-string "/" "-" (string-remove-prefix "/" cwd))))
      (expand-file-name subdir (concat my-agent-shell-dot-location sanitized))))

  (defun my/agent-shell-cache-subdir (subdir)
    (let* ((cwd (string-remove-suffix "/" (agent-shell-cwd)))
           (sanitized (replace-regexp-in-string "/" "-" (string-remove-prefix "/" cwd))))
      (expand-file-name subdir (locate-user-emacs-file (concat "agent-shell/" sanitized)))))

  (setopt agent-shell-dot-subdir-function #'my/agent-shell-cache-subdir)

  ;(defun my-agent-shell-transcript-file-path ()
  ;    (let* ((dir my-agent-shell-transcript-location)
  ;           (filename (format-time-string "%F-%H-%M-%S.md"))
  ;           (filepath (expand-file-name filename dir)))
  ;      filepath))
  ;(setq agent-shell-transcript-file-path-function #'my-agent-shell-transcript-file-path)

  ;; Suggested by https://github.com/anthropics/claude-code/issues/107106
  (setq agent-shell-anthropic-claude-environment
      (agent-shell-make-environment-variables
       "CLAUDE_CODE_ENTRYPOINT" "emacs"))

  (setq agent-shell-preferred-agent-config (agent-shell-anthropic-make-claude-code-config))

  (setq agent-shell-session-restore-verbosity 'last)

  (add-to-list 'agent-shell-mcp-servers
               '((name . "emcp")
                 (type . "http")
                 (headers . ())
                 (url . (lambda ()
                          (require 'emcp)
                          (let ((server (emcp-start emcp-default-profile)))
                            (emcp-server-url server))))))

  ;; Created by Google
  ;; Probably weird, but I am more used to it.
  ;;(setq agent-shell-mcp-servers
  ;;      '(((name . "emacs")
  ;;         (type . "http")
  ;;         (headers . ())
  ;;         (url . (lambda ()
  ;;                  (require 'claude-code-ide-mcp-server)
  ;;                  (let* ((project-dir (agent-shell-cwd))
  ;;                         (session-id (format "agent-shell-%s-%s"
  ;;                                             (file-name-nondirectory
  ;;                                              (directory-file-name project-dir))
  ;;                                             (format-time-string "%Y%m%d-%H%M%S"))))
  ;;                    (puthash session-id
  ;;                             `(:project-dir ,project-dir)
  ;;                             claude-code-ide-mcp-server--sessions)
  ;;                    (format "http://localhost:%d/mcp/%s"
  ;;                            (claude-code-ide-mcp-server-ensure-server)
  ;;                            session-id)))))))

  ;; Copied from the documentation of this variable.
  (setq agent-shell-permission-responder-function
        (lambda (permission)
          (when-let* (((equal (map-elt (map-elt permission :tool-call) :kind)
                             "read"))
                      (choice (seq-find
                                (lambda (option)
                                  (equal (map-elt option :kind) "allow_once"))
                                (map-elt permission :options))))
            (funcall (map-elt permission :respond)
                     (map-elt choice :option-id))
            t)))
  )

(unless (modulep! :tools llm)
  (map! :leader (:prefix "o" (:prefix ("l" . "llm"))))
  )

(map! :leader
      :prefix "o"
      (:prefix "l"
       :desc "Open agent-shell" ";" #'agent-shell))


(use-package! emcp
  :defer t
  :config

  (add-to-list 'emcp-profiles
               '(none .
                 (
                         :description "Use no tools."
                         :include nil
                         :prompts nil
                         :resources nil
                         :tools nil)))
  )
