;;; agent-shell-codex-history.el --- WSL/TRAMP Codex history lookup -*- lexical-binding: t; -*-

(require 'map)

(defun +my/agent-shell-codex-list-sessions (original &rest args)
  "Match Codex's lowercase Windows-mount history paths on WSL (local or TRAMP)."
  (let ((cwd (plist-get args :cwd))
        (buf (or (plist-get args :buffer) (current-buffer))))
    (when (and (eq (map-nested-elt (plist-get args :state)
                                   '(:agent-config :identifier))
                   'codex)
               (stringp cwd)
               (string-match-p "\\`/mnt/[a-zA-Z]/" cwd)
               (with-current-buffer buf
                 (and (or (featurep :system 'wsl)
                          (file-remote-p default-directory))
                      (condition-case nil
                          (file-equal-p (agent-shell--resolve-path cwd)
                                        (agent-shell--resolve-path (downcase cwd)))
                        (file-error nil)))))
      (setq args (plist-put args :cwd (downcase cwd))))
    (apply original args)))

(advice-add 'agent-shell--list-sessions :around
            #'+my/agent-shell-codex-list-sessions)

(provide 'agent-shell-codex-history)
;;; agent-shell-codex-history.el ends here
