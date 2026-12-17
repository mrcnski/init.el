;;; init-packages-ai --- Load AI packages. -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;;; Code:

(use-package agent-shell
  :ensure t
  ;; Loaded eagerly rather than on first command: `agent-shell-desktop' below
  ;; requires agent-shell at load time, and has to enable its mode before
  ;; `desktop-read' runs on `after-init-hook'.
  :demand t
  :ensure-system-package
  (
   (claude . "npm install -g @anthropic-ai/claude-code")
   (claude-agent-acp . "npm install -g @agentclientprotocol/claude-agent-acp")
   ;; Bundles its own codex engine, so the brew `codex' is only for the TUI.
   (codex-acp . "npm install -g @agentclientprotocol/codex-acp")
   (opencode . "brew install opencode")
   )

  :bind (
         ("s-A" . agent-shell)
         ;; OpenCode. Pick the model with `C-c C-v' in the shell.
         ("s-O" . agent-shell-opencode-start-agent)

         :map agent-shell-mode-map
         ("M-{" . comint-previous-prompt)
         ("M-}" . comint-next-prompt)
         ;; Replaces `comint-show-maximum-output'.
         ("C-c C-e" . my-agent-shell-open-last-answer-in-browser)

         :map agent-shell-ui-mode-map
         ;; Matches the claude and codex CLIs.
         ("M-<return>" . newline)
         ("s-<return>" . agent-shell-submit)
         )

  :config

  ;; Codex with GPT-6 Astra. `agent-shell-openai' has no default-config-options
  ;; knob like OpenCode's module, so inject one.
  (defun my-agent-shell-codex-config ()
    "Return the Codex agent config, defaulting to GPT-6 Astra at high effort."
    (let ((config (agent-shell-openai-make-codex-config)))
      (setf (alist-get :default-config-options config)
            (lambda () '(("model" . "gpt-6-astra")
                         ("reasoning_effort" . "high"))))
      config))

  (setq
   ;; Only the installed agents show up in the picker.
   agent-shell-agent-configs (list #'agent-shell-anthropic-make-claude-code-config
                                   #'my-agent-shell-codex-config
                                   #'agent-shell-opencode-make-agent-config)
   ;; New shells prompt for the agent, with Claude preselected (RET keeps it).
   agent-shell-preferred-agent-config '(preselect . claude-code)
   ;; Narrower, more functional header style.
   agent-shell-header-style 'text
   ;; The chat mode badges are a bit buggy.
   agent-shell-chat-mode-enabled nil
   ;; Don't auto-send context (current line, error at point) when opening.
   agent-shell-context-sources '(region)
   ;; Interrupt on C-c C-c without the "Interrupt?" prompt.
   agent-shell-confirm-interrupt nil
   ;; Show cost in the header?
   agent-shell-show-cost-indicator t
   ;; Send queued prompts one turn each; merge on demand from the queue menu.
   agent-shell-prompt-queue-merge nil
   )

  (add-to-list 'agent-shell-markdown-language-mapping '("ts" . "typescript-ts"))
  (add-to-list 'agent-shell-markdown-language-mapping '("tsx" . "tsx-ts"))

  ;; Copies from agent-shell buffers yield the agent's original markdown rather
  ;; than the rendered text.
  ;;
  ;; `filter-buffer-substring-function' covers everything built on the kill
  ;; machinery (M-w, C-l, M-W); `copy-as-format' (s-w) extracts text with
  ;; `buffer-substring-no-properties', so it needs the advice below.
  (defun my-agent-shell-filter-buffer-substring (beg end &optional delete)
    "Reconstruct the original markdown between BEG and END when copying.

Exception: a selection lying entirely within a single inline construct
copies as the visible plain text (grabbing a filename or symbol to
navigate somewhere shouldn't drag its markers along).

Delegate to the default filter when DELETE is non-nil."
    (if delete
        (buffer-substring--filter beg end delete)
      (let ((source (get-text-property beg 'agent-shell-markdown-source)))
        (if (and source
                 (not (equal source ""))
                 (not (string-search "\n" source))
                 (>= (next-single-property-change
                      beg 'agent-shell-markdown-source nil (point-max))
                     end))
            (buffer-substring-no-properties beg end)
          (agent-shell-markdown-reconstruct beg end)))))
  (add-hook 'agent-shell-ui-mode-hook
            (lambda ()
              (setq-local filter-buffer-substring-function
                          #'my-agent-shell-filter-buffer-substring)))

  (defun my-copy-as-format-agent-shell-markdown (orig-fun)
    "Give `copy-as-format' the reconstructed markdown in agent-shell buffers."
    (if (and (bound-and-true-p agent-shell-ui-mode) (use-region-p))
        (my-agent-shell-filter-buffer-substring (region-beginning) (region-end))
      (funcall orig-fun)))
  (advice-add 'copy-as-format--extract-text
              :around #'my-copy-as-format-agent-shell-markdown)

  (defun my-agent-shell-last-answer-markdown ()
    "Return the agent's messages from the last output as markdown.

Tool calls and thoughts are left out."
    (let ((process (or (get-buffer-process (current-buffer))
                       (user-error "No agent running")))
          (parts nil))
      (save-mark-and-excursion
        ;; `shell-maker-mark-output' only picks the last output from the
        ;; latest prompt.
        (goto-char (process-mark process))
        (shell-maker-mark-output)
        (let ((pos (region-beginning))
              (end (region-end)))
          (while (< pos end)
            (let ((state (get-text-property pos 'agent-shell-ui-state))
                  (next (next-single-property-change
                         pos 'agent-shell-ui-state nil end)))
              (when (string-suffix-p "agent_message_chunk"
                                     (or (map-elt state :qualified-id) ""))
                (push (string-trim (agent-shell-markdown-reconstruct pos next))
                      parts))
              (setq pos next)))))
      (if-let* ((parts (seq-remove #'string-empty-p parts)))
          (string-join (nreverse parts) "\n\n")
        (user-error "No answer in the last output"))))

  (defun my-agent-shell-open-last-answer-in-browser ()
    "Render the agent's last answer as HTML and open it in Firefox.

Uses markdown-mode's export, so the page gets the same stylesheet and
file links as a markdown preview.  File paths resolve against the
shell's directory."
    (interactive)
    (unless (derived-mode-p 'agent-shell-mode)
      (user-error "Not in a shell"))
    (require 'markdown-mode)
    (let ((markdown (my-agent-shell-last-answer-markdown))
          (title (buffer-name))
          (file (make-temp-file "agent-shell-answer-" nil ".html"))
          (output (generate-new-buffer-name " *agent-shell-answer-html*")))
      (with-temp-buffer
        (insert markdown)
        (markdown-standalone output title))
      (with-current-buffer output
        (write-region nil nil file nil 'silent))
      (kill-buffer output)
      (call-process "open" nil 0 nil "-a" "Firefox" file)))

  ;; See https://github.com/xenodium/shell-maker/pull/44.
  (defun my-shell-maker-search-history ()
    "Search input history (M-r), most recent input first.

Like `shell-maker-search-history', but hands `completing-read' a
table whose metadata preserves the input ring's newest-first
order, which vertico would otherwise re-sort by length and
alphabetically.

Moves to the prompt first, so it works from anywhere in the buffer."
    (interactive)
    (unless (eq major-mode (shell-maker-major-mode shell-maker--config))
      (user-error "Not in a shell"))
    (goto-char (point-max))
    (let* ((items (delete-dups
                   (seq-filter
                    (lambda (item)
                      (not (string-empty-p item)))
                    (ring-elements comint-input-ring))))
           (candidate (completing-read
                       "History: "
                       (lambda (string pred action)
                         (if (eq action 'metadata)
                             '(metadata (display-sort-function . identity)
                                        (cycle-sort-function . identity))
                           (complete-with-action action items string pred)))
                       nil t)))
      (delete-region (comint-line-beginning-position) (point-max))
      (insert candidate)))
  (advice-add 'shell-maker-search-history
              :override #'my-shell-maker-search-history)

  ;; Typing, yanking, or recalling history over read-only text goes to the
  ;; prompt first, like eshell.
  ;;
  ;; `comint-scroll-to-bottom-on-input' doesn't work: agent-shell's headings and
  ;; buttons carry keymaps that remap `self-insert-command' to `ignore'.  And
  ;; comint's history commands refuse to run while not on the prompt.
  ;;
  ;; agent-shell also binds a few printable keys (`n', `p', etc.) to commands
  ;; that e.g. navigate, when typed while not on the prompt.
  (defun my-agent-shell-printable-key-p (keys)
    "Return non-nil when the key sequence KEYS is one printable character."
    (and (= (length keys) 1)
         (let ((key (aref keys 0)))
           (and (characterp key) (<= ?\s key) (/= key ?\C-?)))))
  (defun my-agent-shell-preinput-goto-prompt ()
    "Move to the prompt before a key that would insert or yank there."
    (when-let* ((process (get-buffer-process (current-buffer)))
                ((< (point) (process-mark process)))
                (keys (this-command-keys-vector))
                (command (key-binding keys t t (point-max)))
                ((or (memq command '(self-insert-command yank
                                     comint-previous-input comint-next-input))
                     (and (not (shell-maker-busy))
                          (not (region-active-p))
                          (my-agent-shell-printable-key-p keys)
                          (eq (lookup-key agent-shell-mode-map keys) command)))))
      (setq this-command (or (command-remapping command (point-max)) command))
      (goto-char (point-max))))
  (add-hook 'agent-shell-mode-hook
            (lambda ()
              (add-hook 'pre-command-hook
                        #'my-agent-shell-preinput-goto-prompt nil t)))

  ;; C-s matches visible text only, so collapsed sections stay folded. `M-s i'
  ;; during a search toggles this back off.
  (add-hook 'agent-shell-mode-hook
            (lambda ()
              (setq-local search-invisible nil)))

  ;; Log session IDs to *Messages* to facilitate resuming sessions.
  (defun my-agent-shell-log-session-on-kill ()
    "Log the current shell's session ID when its buffer is killed."
    (agent-shell-subscribe-to
     :shell-buffer (current-buffer)
     :event 'clean-up
     :on-event (lambda (_event)
                 (when-let* ((session-id (agent-shell-session-id)))
                   (message "[%s] closed `%s'; resume with session ID %s"
                            (format-time-string "%F %T") (buffer-name)
                            session-id)))))
  (add-hook 'agent-shell-mode-hook #'my-agent-shell-log-session-on-kill)

  (use-package agent-shell-queue-transient
    :ensure nil
    :load-path "~/.emacs.d/packages/agent-shell-queue-transient"
    :demand t
    :bind (
           :map agent-shell-mode-map
           ("C-<return>" . agent-shell-queue-transient)
           :map agent-shell-viewport-view-mode-map
           ("C-<return>" . agent-shell-queue-transient)
           :map agent-shell-viewport-edit-mode-map
           ("C-<return>" . agent-shell-queue-transient)
           )
    :config
    (agent-shell-queue-transient-mode 1)
    )

  ;; List idle shells (`agent-shell-janitor-list') and kill stale ones daily.
  (use-package agent-shell-janitor
    :ensure nil
    :load-path "~/.emacs.d/packages/agent-shell-janitor"
    :commands (agent-shell-janitor-list agent-shell-janitor-kill-stale)
    :init
    ;; Appended, so an error won't stop `clean-buffer-list' from running.
    (add-hook 'midnight-hook #'agent-shell-janitor-kill-stale t)
    :config
    ;; Use the human-readable Size column from init-builtin-modes.
    (setq agent-shell-janitor-ibuffer-format
          (cl-subst 'size-h 'size agent-shell-janitor-ibuffer-format))
    )

  ;; Persist agent-shell sessions across restarts, alongside
  ;; `desktop-save-mode'.
  (use-package agent-shell-desktop
    :vc (:url "https://github.com/timfel/agent-shell-desktop.el")
    :demand t
    :preface
    ;; Drop this once upstream takes the fix. See
    ;; https://github.com/timfel/agent-shell-desktop.el/issues/1.
    (defun my-agent-shell-desktop--config (config-id)
      "Return the agent config whose `:identifier' is CONFIG-ID."
      (seq-find (lambda (candidate)
                  (eq (map-elt candidate :identifier) config-id))
                (agent-shell--resolved-agent-configs)))
    :config
    (advice-add 'agent-shell-desktop--config
                :override #'my-agent-shell-desktop--config)
    (agent-shell-desktop-mode 1)
    )
  )

;; First-time setup:
;; M-x copilot-install-server
;; M-x copilot-login
;;
;; Check status:
;; M-x copilot-diagnose
;;
;; See also https://robert.kra.hn/posts/2023-02-22-copilot-emacs-setup/.
(use-package copilot
 :bind (
        ("s-/" . copilot-complete)

        :map copilot-completion-map
        ("<tab>" . copilot-accept-completion)
        ("TAB"   . copilot-accept-completion)
        ;; ("C-f" . copilot-accept-completion)
        ("M-f" . copilot-accept-completion-by-word)
        ("C-e" . copilot-accept-completion-by-line)
        ("s-/" . copilot-accept-completion)
        ("C-g" . copilot-clear-overlay)
        ("M-n" . copilot-next-completion)
        ("M-p" . copilot-previous-completion)
        )
 :config
 (setq
  ;; Disable the idle delay?
  copilot-idle-delay nil
  copilot-indent-offset-warning-disable t
  ;; Try to reduce the warning rate.
  ;;
  ;; NOTE: Try setting `copilot-max-char-warning-disable' if this continues to
  ;; be a problem.
  copilot-max-char (* 1000 1000)
  )

 ;; Enable `copilot-mode' per buffer the first time a completion is requested.
 (defun my-copilot-mode-on-demand (&rest _)
   "Enable `copilot-mode' in this buffer if it is off."
   (unless copilot-mode (copilot-mode 1)))
 (advice-add 'copilot-complete :before #'my-copilot-mode-on-demand)
 )

(use-package dream-search
  :load-path "~/.emacs.d/packages/dream-search"
  ;; Needed for load-path packages.
  :commands (dream-search-similar dream-search-theme dream-search-reindex)
  :config
  (setq dream-search-file "~/Sync/Text/org/therapy/dreams.org"
        dream-search-dir "~/Sync/Text/org/therapy/dreams/")
  )

(use-package promptu
  :load-path "~/.emacs.d/packages/promptu.el"
  :bind ("s-\"" . promptu)
  :config
  (setq
   promptu-finish-function #'promptu-agent-shell-submit
   promptu-history-file (no-littering-expand-var-file-name "promptu-history.el")
   ;; Shared with the promptu menubar app.
   promptu-blocks "~/.config/promptu/blocks.json"
   promptu-history-max 10000
   )
  )

(use-package surveyor
  :load-path "~/.emacs.d/packages/surveyor.el" ; Local repo; not yet a submodule.
  ;; Needed for load-path packages.
  :commands (surveyor surveyor-defun surveyor-file)
  :config
  (setq gptel-model 'claude-opus-4-8
        gptel-backend (gptel-make-anthropic "Claude"
                        :stream t
                        :key #'gptel-api-key-from-auth-source))
  )

(provide 'init-packages-ai)
;;; init-packages-ai.el ends here
