;;; init-functions-and-shortcuts --- My Functions and Shortcuts/Keybindings. -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;;; Code:

;; For consistency with every other application.
(define-key key-translation-map (kbd "ESC") (kbd "C-g"))

;; Set s-s to save all buffers (default is only current buffer).
(global-set-key (kbd "s-s") 'save-all)

;; Set up keys using super. s-a, s-x, s-c, and s-v correspond to
;; select-all, save, cut, copy, and paste, which I've left for
;; consistency/utility on Macs.
(global-set-key (kbd "s-a") 'mark-whole-buffer)
(global-set-key (kbd "s-p") 'previous-buffer)
(global-set-key (kbd "s-n") 'next-buffer)
(global-set-key (kbd "s-k") 'kill-current-buffer)

;; Enable OSX full screen shortcut.
(global-set-key (kbd "C-s-f") 'toggle-frame-maximized)

(global-set-key (kbd "M-E") 'forward-paragraph)
(global-set-key (kbd "M-A") 'backward-paragraph)

(defun backward-symbol ()
  "The backwards version of `forward-symbol'."
  (interactive)
  (forward-symbol -1)
  )
(defun kill-symbol ()
  "The symbol version of `kill-word'."
  (interactive "*")
  (save-mark-and-excursion
    (push-mark)
    (activate-mark)
    (forward-symbol 1)
    (call-interactively 'kill-region)
    )
  )
(defun backward-kill-symbol ()
  "The backwards, symbol version of `kill-word'."
  (interactive "*")
  (save-mark-and-excursion
    (push-mark)
    (activate-mark)
    (forward-symbol -1)
    (call-interactively 'kill-region)
    )
  )
(defun transpose-symbols (arg)
  "The symbol version of `transpose-words'.  ARG!"
  (interactive "*p")
  (transpose-subr 'forward-symbol arg)
  )
(global-set-key (kbd "M-F") 'forward-symbol)
(global-set-key (kbd "M-B") 'backward-symbol)
(global-set-key (kbd "M-D") 'kill-symbol)
(global-set-key (kbd "M-S-<backspace>") 'backward-kill-symbol)
(global-set-key (kbd "M-T") 'transpose-symbols)

(defun isearch-backward-symbol-at-point (&optional arg)
  "The backwards version of `isearch-forward-symbol-at-point'.  ARG!"
  (interactive "P")
  (isearch-mode nil nil nil nil 'isearch-symbol-regexp)
  (let ((bounds (find-tag-default-bounds))
       (count (and arg (prefix-numeric-value arg))))
   (cond
    (bounds
     (when (< (car bounds) (point))
	    (goto-char (car bounds)))
     (isearch-yank-string
      (buffer-substring-no-properties (car bounds) (cdr bounds)))
      (isearch-repeat-backward)
     (when count
       (isearch-repeat-backward count)))
    (t
     (setq isearch-error "No symbol at point")
     (isearch-push-state)
     (isearch-update)))))
(global-set-key (kbd "M-s ,") 'isearch-backward-symbol-at-point)

;; Enable OSX CMD+backspace.
(defun kill-line-backwards ()
  "Kill the line backwards."
  (interactive "*")
  (kill-line 0))
(global-set-key (kbd "s-<backspace>") 'kill-line-backwards)

;; It is the opposite of fill-paragraph.
;; https://www.emacswiki.org/emacs/UnfillParagraph
(defun unfill-paragraph ()
  "Take a multi-line paragraph and make it into a single line of text.
If the region is active, unfill all paragraphs in the region instead."
  (interactive "*")
  (let ((fill-column (point-max)))
    (if (use-region-p)
        (fill-region (region-beginning) (region-end))
      (fill-paragraph nil))))
(global-set-key (kbd "M-Q") 'unfill-paragraph)

;; Make filling normalize sentence spacing (single space -> double).
(progn
  (defvar repunctuate-paragraph-abbreviations
    '("e.g." "E.g." "i.e." "I.e." "cf." "vs." "Mr." "Mrs." "Ms." "Dr." "esp." "St.")
    "Abbreviations that do not end a sentence.
`repunctuate-paragraph' keeps a single space after these.")

  (defun repunctuate-region (start end)
    "Fix up sentence spacing (single space -> double) between START and END.
Runs `repunctuate-sentences' without querying, then restores a single
space after the abbreviations in `repunctuate-paragraph-abbreviations',
after ellipses (\"...\"), and after numbered list markers (\"1.\" at
the start of a line).  The extra pass is needed because the no-query
path of `repunctuate-sentences' ignores `repunctuate-sentences-filter'
(that filter only hooks into the interactive query-replace flow).

Known limitation: an abbreviation that really does end a sentence gets
a single space."
    (save-excursion
      (let ((case-fold-search nil)
            (end (copy-marker end)))
        (repunctuate-sentences t start end)
        (goto-char start)
        (while (re-search-forward
                (concat "\\(?:\\b"
                        (regexp-opt repunctuate-paragraph-abbreviations)
                        "\\|\\.\\.\\.\\|^[[:blank:]]*[0-9]+\\.\\)\\(  \\)")
                end t)
          (replace-match " " t t nil 1))
        (set-marker end nil))))

  (defun repunctuate-paragraph (&rest _)
    "Call `repunctuate-region' on the active region or current paragraph.
Only acts in `text-mode' buffers when `sentence-end-double-space' is
non-nil."
    (when (and sentence-end-double-space
               (derived-mode-p 'text-mode))
      (if (use-region-p)
          (repunctuate-region (region-beginning) (region-end))
        (save-excursion
          (let* ((end (progn (forward-paragraph) (point)))
                 (start (progn (backward-paragraph) (point))))
            (repunctuate-region start end))))))
  (advice-add 'fill-paragraph :before #'repunctuate-paragraph)

  ;; Org remaps M-q to org-fill-paragraph (see org-keys.el), which
  ;; bypasses the advice on fill-paragraph. Advise org-fill-element
  ;; instead of org-fill-paragraph: the latter calls it once per element
  ;; when a region is active, so this handles both the region and
  ;; no-region cases.
  (with-eval-after-load 'org
    (defun repunctuate-org-element (&rest _)
      "Repunctuate the org element at point if it is prose.
Skips non-prose elements like tables, blocks, and headlines."
      (when (and sentence-end-double-space (not buffer-read-only))
        (let ((element (org-element-at-point)))
          (when (memq (org-element-type element)
                      '(paragraph item plain-list))
            (repunctuate-region (org-element-property :begin element)
                                (org-element-property :end element))))))
    (advice-add 'org-fill-element :before #'repunctuate-org-element)))

;; Let filling break the line after a single-spaced sentence end.
;;
;; If `sentence-end-double-space' is t, `fill-nobreak-p' vetos a break right
;; after a period followed by exactly one space. Binding the variable around
;; `fill-nobreak-p' alone -- rather than around the fill command -- leaves the
;; variable's other job intact: `canonically-space-region' still keeps existing
;; double spaces at 2 instead of squeezing them to 1 while filling.
(progn
  (defun fill-ignore-single-space-nobreak (orig &rest args)
    "Call ORIG with ARGS with `sentence-end-double-space' bound to nil.
Advises `fill-nobreak-p' so it stops refusing to break the line after a
period followed by a single space.  None of its other checks consult the
variable, so nothing else changes."
    (let ((sentence-end-double-space nil))
      (apply orig args)))
  ;; Every fill entry point -- `fill-paragraph', `c-fill-paragraph',
  ;; `c-ts-common--fill-paragraph', `auto-fill-mode' -- picks its break points
  ;; through `fill-nobreak-p', so advising it covers all of them.
  (advice-add 'fill-nobreak-p :around #'fill-ignore-single-space-nobreak))

;; Disable annoying popup on OSX.
(global-set-key (kbd "s-t") 'make-frame)
;; I don't want to accidentally press this.
(global-set-key (kbd "s-q") nil)

;; Save the buffer and revert it (reload from disk).
(defun save-revert-buffer ()
  "Save the buffer and then revert it."
  (interactive)
  (save-buffer)
  (delete-all-overlays)
  (revert-buffer-quick))
(global-set-key (kbd "s-r") 'save-revert-buffer)

(defun save-all ()
  "Save all file-visiting buffers without prompting."
  (interactive)
  ;; Do not prompt for confirmation.
  (save-some-buffers t)
  )
(global-set-key (kbd "C-x s") 'save-all)

;; Automatically save all file-visiting buffers when Emacs loses focus.
(add-function :after after-focus-change-function #'save-all)
;; Run `save-all' when idle for a while.
;; Shouldn't run too quickly as it is a bit distracting.
(run-with-idle-timer 60 t 'save-all)

;; Automatically save all buffers when an agent or terminal buffer gains focus.
(defvar save-buffers-on-focus-last nil
  "The (WINDOW . BUFFER) that was current when the last command finished.")
(defun save-buffers-on-focus ()
  "Save all buffers when switching to an agent or terminal buffer.
Fires when the selected window changes and when the buffer shown in it
changes, so same-window switches (e.g. `switch-to-buffer') count too."
  (let ((current (cons (selected-window) (current-buffer))))
    (unless (equal current save-buffers-on-focus-last)
      (setq save-buffers-on-focus-last current)
      (when (derived-mode-p '(agent-shell-mode eshell-mode ghostel-mode))
        ;; Any signal escaping here makes Emacs silently drop this function
        ;; from `post-command-hook'.
        (condition-case err
            ;; Don't echo "Wrote ..." for a save the user didn't ask for.
            (let ((save-silently t))
              (save-all))
          ((debug error quit)
           (message "save-buffers-on-focus: %S" err)))))))
(add-hook 'post-command-hook #'save-buffers-on-focus)

;; Cleanup whitespace.
(defun my-delete-trailing-whitespace ()
  "Deletes trailing whitespace, with the possibility for custom logic."
  ;; (when (derived-mode-p 'prog-mode)
    (delete-trailing-whitespace)
    ;; )
  )
(add-hook 'before-save-hook 'my-delete-trailing-whitespace)

(global-set-key (kbd "M-SPC") 'just-one-space)

;; Code folding.
(use-package hideshow
  :ensure nil
  :hook (prog-mode . hs-minor-mode)
  :bind (
         :map hs-minor-mode-map
         ("s-[" . hs-hide-level)
         ("s-]" . hs-show-all)
         ("s-\\" . hs-toggle-hiding)
         )
  )

;; Zapping.
(autoload 'zap-up-to-char "misc"
  "Kill up to, but not including ARGth occurrence of CHAR." t)
(global-set-key (kbd "M-z") 'zap-up-to-char)

;; Easier repeat.
;; (global-set-key (kbd "C-z") 'repeat)

(global-set-key (kbd "C-M-,") 'xref-go-back)
(global-set-key (kbd "C-M-.") 'xref-go-forward)

(global-set-key (kbd "C-x C-b") 'ibuffer)

;; Zoom in/out.
(global-set-key (kbd "M-+") 'text-scale-increase)
(global-set-key (kbd "M-=") 'text-scale-increase)
(global-set-key (kbd "M--") 'text-scale-decrease)

(defun highlight-off (beg end)
  (remove-overlays beg end 'face 'bookmark-face)
  )
(defun highlight-on (beg end)
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'face 'bookmark-face))
  )
(defun highlight-line ()
  "Toggle highlighting the current line."
  (interactive)
  (let* ((beg (line-beginning-position))
         (end (min (point-max) (+ 1 (line-end-position))))
         (overlays (overlays-in beg end)))
    (if (-any? (lambda (ov) (equal (overlay-get ov 'face) 'bookmark-face))
               overlays)
        (highlight-off beg end)
      (highlight-on beg end))))
(global-set-key (kbd "C-c l") 'highlight-line)

(defun indent-buffer ()
  "Indent the whole buffer."
  (interactive "*")
  (indent-region (point-min) (point-max))
  )
(global-set-key (kbd "C-c n") 'indent-buffer)

(defun region-history-other (begin end)
  "Display the source controlled history of region from BEGIN to END in \
another window."
  (interactive "r")
  (vc-region-history begin end)
  (other-window 1)
  )
(global-set-key (kbd "C-c h") 'region-history-other)

(defun project-notes ()
  "Open a notes.md file in the root of the project."
  (interactive)
  (find-file (concat (vc-root-dir) "notes.md"))
  )
(global-set-key (kbd "s-o") 'project-notes)

(defun delete-current-buffer-file ()
  "Remove file connected to current buffer and kill buffer."
  (interactive)
  (let ((filename (buffer-file-name))
        (buffer (current-buffer))
        )
    (if (not (and filename (file-exists-p filename)))
        (ido-kill-buffer)
      (when (yes-or-no-p "Are you sure you want to remove this file? ")
        (delete-file filename)
        (kill-buffer buffer)
        (message "File '%s' successfully removed" filename)))))

(global-set-key (kbd "C-c k") 'delete-current-buffer-file)

(defun rename-current-buffer-file ()
  "Rename the current buffer and file it is visiting."
  (interactive)
  (let ((name (buffer-name))
        (filename (buffer-file-name)))
    (if (not (and filename (file-exists-p filename)))
        (error "Buffer '%s' is not visiting a file!" name)
      (let ((new-name (read-file-name "New name: " filename)))
        (if (get-buffer new-name)
            (error "A buffer named '%s' already exists!" new-name)
          (rename-file filename new-name 1)
          (rename-buffer new-name)
          (set-visited-file-name new-name)
          (set-buffer-modified-p nil)
          (message "File '%s' successfully renamed to '%s'"
                   name (file-name-nondirectory new-name)))))))

(global-set-key (kbd "C-c r") 'rename-current-buffer-file)

;; Window operations.

(defun other-window-reverse ()
  "Go to other window in reverse."
  (interactive)
  (other-window -1)
  )
(global-set-key (kbd "M-o") 'other-window)
(global-set-key (kbd "M-O") 'other-window-reverse)

;; Commands to split window and move focus to other window.
(defun split-window-below-balance ()
  "Split window horizontally and balance windows."
  (interactive)
  (split-window-below)
  (balance-windows))
(defun split-window-below-focus ()
  "Split window horizontally and move focus to other window."
  (interactive)
  (split-window-below-balance)
  ;; Update any visible org-agenda buffers.
  (when (fboundp 'org-agenda-refresh) (org-agenda-refresh))
  (other-window 1))
(defun split-window-right-balance ()
  "Split window vertically and balance windows."
  (interactive)
  (split-window-right)
  (balance-windows))
(defun split-window-right-focus ()
  "Split window vertically and move focus to other window."
  (interactive)
  (split-window-right-balance)
  ;; Update any visible org-agenda buffers.
  (when (fboundp 'org-agenda-refresh) (org-agenda-refresh))
  (other-window 1))
(defun delete-window-balance ()
  "Delete window and rebalance the remaining ones."
  (interactive)
  (delete-window)
  (balance-windows)
  ;; Update any visible org-agenda buffers.
  (when (fboundp 'org-agenda-refresh) (org-agenda-refresh))
  )
(global-set-key (kbd "C-x 2") 'split-window-below-balance)
(global-set-key (kbd "C-x 3") 'split-window-right-balance)
(global-set-key (kbd "C-0") 'delete-window-balance)
(global-set-key (kbd "C-1") 'delete-other-windows)
(global-set-key (kbd "C-2") 'split-window-below-focus)
(global-set-key (kbd "C-3") 'split-window-right-focus)

;; Line operations.

;; Select from point onwards instead of the entire line.
;; + Behaves like C-k.
;; + Can choose whether to keep indentation (run either C-a or M-m beforehand).
;; + Being able to select from point onwards comes in handy much of the time.
(defun select-line ()
  "Select the rest of the current line."
  (interactive)
  (push-mark (line-end-position) nil t)
  )

;; Select entire line or lines.
;; + Will entirely select any line that's even partially within the region.
;; + Behaves like C-S-k.
(defun select-lines ()
  "Select the entire current line or region.
If called on a region, will entirely select all lines included in
the region."
  (interactive)
  (cond ((region-active-p)
         (select-lines-region (region-beginning) (region-end)))
        (t
         (select-lines-region (point) (point))
         )))
(defun select-lines-region (beg end)
  "Entirely select all lines in the region from BEG to END."
  (goto-char end)
  (end-of-line)
  (push-mark)
  (activate-mark)
  (goto-char beg)
  (beginning-of-line)
  )
(global-set-key (kbd "C-S-l") 'select-lines)

(defun save-line ()
  "Select and save the rest of the current line."
  (interactive)
  (select-line)
  (call-interactively 'kill-ring-save)
  )
(global-set-key (kbd "C-l") 'save-line)

;; Improved kill-whole-line which doesn't change cursor position.
;; Can be called on multiple lines.
;; Will entirely kill any line that's even partially within the region.
(defun annihilate-lines ()
  "Annihilate the current line or region by killing it entirely.
Will delete the resulting empty line and restore cursor position.
If called on a region, will annihilate every line included in the
region."
  (interactive "*")
  (cond ((region-active-p)
         (annihilate-lines-region (region-beginning) (region-end)))
        (t
         (annihilate-lines-region (point) (point))
         )))
(defun annihilate-lines-region (beg end)
  "Annihilate the region from BEG to END."
  (let ((col (current-column)))
    (goto-char beg)
    (setq beg (line-beginning-position))
    (goto-char end)
    (setq end (line-end-position))
    (kill-region beg end)
    (kill-append "\n" t)
    ;; Are there more lines after this?
    (if (/= (line-end-position) (point-max))
        (delete-char 1))
    ;; Restore column position
    (move-to-column col)
    ))
(global-set-key (kbd "C-S-k") 'annihilate-lines)
(global-set-key (kbd "C-S-w") 'annihilate-lines)

(defun kill-ring-save-lines ()
  "Save the current line, or all lines included in the region."
  (interactive)
  (let (
        ;; If last command was a kill, copy-region-as-kill would append.
        (last-command nil)
        )
    (save-mark-and-excursion
      (select-lines)
      (call-interactively 'copy-region-as-kill)
      (kill-append "\n" t)
      )
    ))
(global-set-key (kbd "M-W") 'kill-ring-save-lines)

;; Drag up/down single line or lines in region.
(use-package drag-stuff
  :defer t
  :bind (("C-S-n" . drag-stuff-down)
         ("C-S-p" . drag-stuff-up)))

;; Join the following line onto the current line.
;; Use this to quickly consolidate multiple lines into one.
(defun join-next-line ()
  "Join the next line onto the current line, preserving the cursor position.
This command can be used to rapidly consolidate multiple lines
into one."
  (interactive "*")
  (let ((col (current-column)))
    (join-line -1)
    (move-to-column col)))
(global-set-key (kbd "C-j") 'join-next-line)

(defun goto-line-below (arg)
  "Open and goto a new line below while keeping proper indentation.  ARG!"
  (interactive "*p")
  (end-of-line)
  (open-line arg)
  (forward-line arg)
  (indent-according-to-mode)
  )
(defun goto-line-above (arg)
  "Open and goto a new line above while keeping proper indentation.  ARG!"
  (interactive "*p")
  (beginning-of-line)
  (open-line arg)
  (indent-according-to-mode)
  )
(global-set-key (kbd "s-C-n") 'goto-line-below)
(global-set-key (kbd "s-C-p") 'goto-line-above)

(defun duplicate-line-below ()
  "Duplicate the current line below while keeping point location."
  (interactive "*")
  (let ((point-at-beginning (eq (point) (line-beginning-position)))
        ;; If last command was a kill, copy-region-as-kill would append.
        (last-command nil)
        )
    (save-mark-and-excursion
      (beginning-of-line)
      (select-line)
      (call-interactively 'copy-region-as-kill)
      (open-line 1)
      (yank)
      )
    (when point-at-beginning
      (forward-line))
    ))
(defun duplicate-line-above ()
  "Duplicate the current line above while keeping point location."
  (interactive "*")
  (let (
        ;; If last command was a kill, copy-region-as-kill would append.
        (last-command nil)
        )
    (save-mark-and-excursion
      (beginning-of-line)
      (select-line)
      (call-interactively 'copy-region-as-kill)
      (forward-line 1)
      (open-line 1)
      (yank)
      )
    ))
(global-set-key (kbd "M-N") 'duplicate-line-below)
(global-set-key (kbd "M-P") 'duplicate-line-above)

(defun open-line-below (arg)
  "Insert ARG newlines at the end of the current line."
  (interactive "*p")
  (save-mark-and-excursion
    (goto-line-below arg))
  )
(defun open-line-above (arg)
  "Insert ARG newlines at the start of the current line."
  (interactive "*p")
  (save-mark-and-excursion
    (goto-line-above arg))
  )
(global-set-key (kbd "s-C-o") 'open-line-below)
(global-set-key (kbd "s-C-M-o") 'open-line-above)

(defun ensure-surrounding-blank-lines ()
  "Ensure the cursor is on a blank line with one surrounding blank line."
  (interactive "*")
  (let ((beg (save-excursion (skip-chars-backward " \t\n") (point)))
        (end (save-excursion (skip-chars-forward " \t\n") (point))))
    ;; Report the edits as one atomic change. Otherwise the deletion
    ;; transiently merges a following org headline into the previous line,
    ;; and org-fold's fragility check queues a deferred reveal of its tree.
    ;; Also makes the whole thing a single undo entry.
    (combine-change-calls beg end
      (delete-region beg end)
      (insert "\n\n")
      (save-excursion
        (insert "\n\n")
        (unless (eobp) (indent-according-to-mode)))
      (indent-according-to-mode)))
  )
(global-set-key (kbd "C-S-o") 'ensure-surrounding-blank-lines)

;; Indentation functions.

(defvar indent-amount 4)
;; Set per-mode overrides.
(add-hook 'scss-mode-hook (lambda () (setq-local indent-amount 2)))
(add-hook 'text-mode-hook (lambda () (setq-local indent-amount 2)))

(defun indent-region-relative (beg end amount)
  "Indent from BEG to END by the specified AMOUNT."
  (let ((deactivate-mark nil))
    (save-mark-and-excursion
      (goto-char beg)
      (setq beg (line-beginning-position))
      (goto-char end)
      (setq end (line-end-position))
      (indent-rigidly beg end amount)
      )
    )
  )

(defun indent-left ()
  "Indent left by the amount used in the mode, or the default amount."
  (interactive "*")
  (cond ((region-active-p)
         (indent-region-relative (region-beginning) (region-end) (- indent-amount))
         )
        (t
         (indent-region-relative (point) (point) (- indent-amount))
         ))
  )
(defun indent-right ()
  "Indent right by the amount used in the mode, or the default amount."
  (interactive "*")
  (cond ((region-active-p)
         (indent-region-relative (region-beginning) (region-end) indent-amount)
         )
        (t
         (indent-region-relative (point) (point) indent-amount)
         ))
  )

(global-set-key (kbd "C-<") 'indent-left)
(global-set-key (kbd "C->") 'indent-right)

;; Better scrolling functions.

(defun window-fraction-height (fraction)
  "Get specified FRACTION of the height of the current window."
  (max 1 (/ (1- (window-height (selected-window))) fraction)))
(defvar scroll-fraction 4)

(defun scroll-up-fraction ()
  "Scrolls up by a fraction of the current window height."
  (interactive)
  (scroll-up (window-fraction-height scroll-fraction)))
(defun scroll-down-fraction ()
  "Scrolls down by a fraction of the current window height."
  (interactive)
  (scroll-down (window-fraction-height scroll-fraction)))
(defun scroll-other-window-up-fraction ()
  "Scrolls other window up by a fraction of the current window height."
  (interactive)
  (scroll-other-window (window-fraction-height scroll-fraction)))
(defun scroll-other-window-down-fraction ()
  "Scrolls other window down by a fraction of the current window height."
  (interactive)
  (scroll-other-window-down (window-fraction-height scroll-fraction)))

;; Enable these commands in isearch.
(put 'scroll-up-fraction 'isearch-scroll t)
(put 'scroll-down-fraction 'isearch-scroll t)
(put 'scroll-other-window-up-fraction 'isearch-scroll t)
(put 'scroll-other-window-down-fraction 'isearch-scroll t)

(global-set-key (kbd "C-v") 'scroll-up-fraction)
(global-set-key (kbd "M-v") 'scroll-down-fraction)
(global-set-key (kbd "C-S-v") 'scroll-up)
(global-set-key (kbd "M-V") 'scroll-down)
(global-set-key (kbd "C-M-v") 'scroll-other-window-up-fraction)
(global-set-key (kbd "C-M-V") 'scroll-other-window-down-fraction)

;; Print debugging utility.
;;
;; TODO: separate package?
(defvar iter-print-increment 0)
(defun iter-print ()
  "Insert incrementing print statements."
  (interactive "*")
  (insert (format "\nprintln!(\"%d\");" iter-print-increment))
  (setq iter-print-increment (1+ iter-print-increment))
  )

;; Other

;; Helps with "too many files" error.
;; From https://www.blogbyben.com/2022/05/gotcha-emacs-on-mac-os-too-many-files.html.
(defun file-notify-rm-all-watches ()
  "Remove all existing file notification watches from Emacs."
  (interactive)
  (maphash
   (lambda (key _value)
     (file-notify-rm-watch key))
   file-notify-descriptors))

;; Mode for free association.
(defvar-local freewrite--cookie nil)
(defvar-local freewrite--overlay nil)

(defun freewrite--show-word-at-point ()
  "Keep the word at point visible while the rest is hidden.
A word is any run of non-whitespace, so punctuation such as \"it's\" or
\"end.\" stays visible too."
  (let ((beg (save-excursion (skip-chars-backward "^ \t\n") (point)))
        (end (save-excursion (skip-chars-forward "^ \t\n") (point))))
    (if (= beg end)
        (delete-overlay freewrite--overlay)
      (move-overlay freewrite--overlay beg end)
      ;; `face-attribute' ignores buffer-local remapping, so this is the
      ;; real foreground, kept in sync with theme changes.
      (overlay-put freewrite--overlay 'face
                   `(:foreground ,(face-attribute 'default :foreground))))))

(define-minor-mode freewrite-hide-mode
  "Hide buffer text while free writing, except the word at point."
  :lighter " Hide"
  (if freewrite-hide-mode
      (progn
        (setq freewrite--cookie
              (face-remap-add-relative
               'default :foreground (face-attribute 'default :background)))
        (setq freewrite--overlay (make-overlay (point) (point)))
        (overlay-put freewrite--overlay 'priority 1000)
        (add-hook 'post-command-hook #'freewrite--show-word-at-point nil t)
        (freewrite--show-word-at-point))
    (face-remap-remove-relative freewrite--cookie)
    (remove-hook 'post-command-hook #'freewrite--show-word-at-point t)
    (when freewrite--overlay
      (delete-overlay freewrite--overlay)
      (setq freewrite--overlay nil))))

(provide 'init-functions-and-shortcuts)
;;; init-functions-and-shortcuts.el ends here
