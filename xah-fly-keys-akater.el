;; -*- lexical-binding: t -*-

(require 'xah-fly-keys)

(defun xah-akater-smart-delete (&optional BracketOnly SkipDispatch)
  "Smart backward delete.
Typically, delete to the left 1 char or entire bracketed text.
Behavior depends on what's left char, and current `major-mode'.

If `xah-smart-delete-dispatch' match, call the matched function instead.
If region active, delete region.
If cursor left is space tab newline, delete them.
If cursor left is bracket, delete the whole bracket block.
If cursor left is string quote, delete the string.
Else just delete one char to the left.

If `universal-argument' is called first, do not delete bracket's innertext.

In elisp code, arg BracketOnly if true, do not delete innertext.
SkipDispatch if true, skip checking `xah-smart-delete-dispatch'.

Created: 2023-07-22
Version: 2025-07-30"
  (interactive (list current-prefix-arg nil))
  (let (xfun)
    (cond
     ((and (not SkipDispatch) (setq xfun (assq major-mode xah-smart-delete-dispatch)))
      (message "calling cdr of %s" xfun)
      (funcall (cdr xfun)))
     ((region-active-p)
      (kill-region (region-beginning) (region-end)))
     ((or
       ;; 32 is space, 9 is tab, 10 is newline
       (eq (char-before) 32)
       (eq (char-before) 10)
       (eq (char-before) 9))
      (if (minibufferp (current-buffer))
          (while (or (eq (char-before) 32) (eq (char-before) 10) (eq (char-before) 9))
            (delete-char -1))
        (let ((xp0 (point)) xbeg xend)
          (skip-chars-backward " \t\n")
          (setq xbeg (point) xend xp0)
          (if (eq real-this-command real-last-command)
              (kill-append (delete-and-extract-region xbeg xend) t)
            (kill-region xbeg xend)))))
     ((prog2 (backward-char) (looking-at "\\s)") (forward-char))
      ;; (message "cursor left is closing bracket")
      (cond
       ;; unmatched bracket, just delete it
       ((not (condition-case nil (scan-sexps (point) -1) (scan-error nil)))
        (warn "There was unmatched bracket: no paired opening bracket on left of cursor")
        (delete-char -1))
       ;; delete just the brackets
       (BracketOnly
        (let ((xp0 (point)) xbeg)
          (forward-sexp -1)
          (while (looking-at "\\s'") (forward-char))
          (setq xbeg (point))
          (goto-char xp0)
          (delete-char -1)
          (goto-char xbeg)
          (delete-char 1)
          (goto-char (- xp0 2))))
       ;; delete the bracket block
       (t
        (let ((xp0 (point)) xbeg xend)
          (forward-sexp -1)
          (while (looking-at "\\s'") (forward-char))
          (setq xbeg (point) xend xp0)
          (if (eq real-this-command real-last-command)
              (kill-append (delete-and-extract-region xbeg xend) t)
            (kill-region xbeg xend))))))
     ((prog2 (backward-char) (looking-at "\\s(") (forward-char))
      ;; (message "cursor left is opening bracket")
      (cond
       ;; unmatched bracket, just delete it
       ((save-excursion
          (backward-char)
          (not (condition-case nil (scan-sexps (point) 1) (scan-error nil))))
        (warn "There was unmatched bracket: no paired closing bracket on right of cursor")
        (delete-char -1))
       ;; delete just the brackets
       (BracketOnly
        (let (xbeg)
          (backward-char)
          (setq xbeg (point))
          (forward-sexp 1)
          (delete-char -1)
          (goto-char xbeg)
          (delete-char 1)))
       ;; delete the bracket block
       (t
        (let (xbeg xend)
          (backward-char)
          (setq xbeg (point))
          (forward-sexp 1)
          (setq xend (point))
          (if (eq real-this-command real-last-command)
              (kill-append (delete-and-extract-region xbeg xend) t)
            (kill-region xbeg xend))))))
     ((prog2 (backward-char) (looking-at "\\s\"") (forward-char))
      (message "calling xah-delete-string-backward")
      (xah-delete-string-backward BracketOnly))
     (t (backward-kill-word 1)))))

(defun xah-akater-insert-org-verbatim-marks () (interactive) (xah-insert-bracket-pair "=" "=") )

(cl-defun xah-akater-insert-org-appropriate-monospace-marks (&optional arg
                                                             &aux
                                                             (mark (if arg
                                                                       "="
                                                                     "~")))
  (interactive "P")
  (xah-insert-bracket-pair mark mark))


`(progn
     ;; these need to be reloaded on every mode switch
     ,(define-key xah-fly-command-map (kbd "-") 'er/expand-region)
     ,(define-key xah-fly-command-map (kbd "|") 'er/contract-region)
     ,(define-key xah-fly-command-map (kbd "G") 'avy-goto-line)
     (define-key xah-fly-command-map (kbd ">") 'xah-kill-word)
     (define-key xah-fly-command-map (kbd "y") 'generic-controls-mark)
     (define-key xah-fly-command-map (kbd "f") 'generic-controls-undo)
     (define-key xah-fly-command-map (kbd "l") 'generic-controls-cntr)
     (define-key xah-fly-command-map (kbd "z") 'generic-controls-dual)
     (define-key xah-fly-command-map (kbd "p") 'generic-controls-quit)
     (define-key xah-fly-command-map (kbd "P") 'xah-open-recently-closed)
     ;; breaks shift translation
     ;; maybe add it with prefix argument
     ;; but avy-goto-line already does something special
     ;; “when ARG is 4”
     ;; so maybe this in fact breaks nothing
     
     (define-key xah-fly-command-map (kbd "b") 'backward-word)
     (define-key xah-fly-command-map [?0] 'universal-argument)
     (define-key xah-fly-command-map [?1] 'digit-argument)
     (define-key xah-fly-command-map [?2] 'digit-argument)
     (define-key xah-fly-command-map [?3] 'digit-argument)
     (define-key xah-fly-command-map [?4] 'digit-argument)
     (define-key xah-fly-command-map [?5] 'digit-argument)
     (define-key xah-fly-command-map [?6] 'digit-argument)
     (define-key xah-fly-command-map [?7] 'digit-argument)
     (define-key xah-fly-command-map [?8] 'digit-argument)
     (define-key xah-fly-command-map [?9] 'digit-argument)
     (akater-xah-fly--define-keys
      xah-fly-command-map
      '(
     	("G" . avy-goto-line)
     	("b" . backward-word)
     	("M" . generic-controls-climb-out)
     	("m" . generic-controls-go-deeper)
     	("h" . generic-controls-next)
     	("n" . generic-controls-prev)
     	("c" . generic-controls-backward)
     	("t" . generic-controls-forward)
	("y" . generic-controls-mark)
	("f" . generic-controls-undo)
	("l" . generic-controls-cntr)
	("z" . generic-controls-dual)
	("q" . generic-controls-cut)
	("j" . generic-controls-copy)
	("k" . generic-controls-paste)
     	("H" . help-command)
     	;; ("C-o" . helm-find-files)
     	("C-о" . find-file)
     	;; ("a" . helm-M-x)
     	("a" . execute-extended-command)
     	;; ("g" . isearch-forward)
     	("g" . generic-controls-generic-search)
     	("г" . generic-controls-generic-search)
	;; avy-goto-char doesn't work with russian char
     	))

     (define-key xah-fly-command-map (kbd "M") 'generic-controls-climb-out)
     ;; was: xah-backward-left-bracket

     (define-key xah-fly-command-map (kbd "m") 'generic-controls-go-deeper)
     ;; (define-key xah-fly-command-map (kbd "H") 'help-command)
     ;; (define-key xah-fly-shared-map (kbd "C-o") 'helm-find-files)
     (define-key xah-fly-shared-map (kbd "C-о") 'find-file)
     ;; (define-key xah-fly-command-map (kbd "a") 'helm-M-x)
     (define-key xah-fly-command-map (kbd "a") 'execute-extended-command)

     (define-key xah-fly-command-map (kbd "e") 'generic-controls-word)
     (define-key xah-fly-command-map (kbd ".") 'backward-delete-char)
     (define-key xah-fly-command-map (kbd ">") 'delete-char)

     (define-key xah-fly-command-map (kbd "g") 'generic-controls-generic-search)
     (define-key xah-fly-command-map (kbd "г") 'generic-controls-generic-search)
     ;; this better be “generic-search” which does not, e.g.,
     ;; activate helm-swoop in pdf-view mode     

     (define-key xah-fly-command-map (kbd "x") 'generic-controls-cycle)

     (define-key xah-fly-command-map (kbd "{") 'delete-char)
     (define-key xah-fly-command-map (kbd "(") 'delete-other-windows)
     ,(define-key xah-fly-command-map (kbd "}") 'split-window-right)
     (akater-xah-fly--define-keys
      xah-fly-command-map
      '(
     	("F" . undo-tree-redo)
     	("Z" . undo-tree-visualize)
     	("V" . xah-backward-left-bracket)
     	))
     (define-key xah-fly-command-map (kbd "F") 'undo-tree-redo)
     (define-key xah-fly-command-map (kbd "Z") 'undo-tree-visualize)
     (define-key xah-fly-command-map (kbd "V") 'xah-backward-left-bracket)
     ;; This binding breaks shift translation
     ;; but xah-bacward-left-bracket does not have (interactive "^...")
     ;; and it would make little sense, I think,
     ;; as selected region would have had unbalanced brackets.
     ;; 
     ;; Provide prefix arguments for xah-backward-left-bracket and xah-forward-right-bracket
     
     ;;(define-key xah-fly-command-map (kbd "E") 'xah-delete-forward-char-or-bracket-text)
     ;; this function does not exist
     
     ;; (define-key xah-fly-command-map (kbd ">") 'xah-forward-kill-word)
     ;; this function does not exist

     (define-key xah-fly-command-map (kbd "u") 'akater-xah-fly-insert-mode-activate)
     (define-key xah-fly-command-map (kbd "у") 'akater-xah-fly-insert-mode-activate)
     ;; this command cuts region if it is selected
     ;; before switching to insert mode
     ;; because why else would anyone select text and then switch to insert mode
     
     ;; (define-key xah-fly-command-map (kbd "A") 'xah-close-current-buffer)
     (define-key xah-fly-command-map (kbd "]") 'akater/cycle-most-appropriate-thing-at-point)

     ;; these, otoh, are set once only
     ;; (define-key xah-fly-t-keymap (kbd "h") 'avy-goto-line)
     ;; (define-key xah-fly-t-keymap (kbd "c") 'avy-goto-char)
     ;; make avy-goto-char case-sensitive if uppercase letter is searched for
     (akater-xah-fly--define-keys
      xah-fly-t-keymap
      '(
     	("h" . avy-goto-line)
     	("c" . avy-goto-char)
     	("o" . duplicate-current-line)
     	))

     ;; (define-key xah-fly-t-keymap (kbd "o") 'duplicate-current-line)

     (akater-xah-fly--define-keys
      xah-fly-leader-key-map
      '(
     	;; ("u" . helm-buffers-list)
     	("u" . switch-to-buffer)
     	("x" . generic-controls-toggle-media-playback)
     	("-" . toggle-input-method)
     	("}" . split-window-below)
     	("(" . delete-window)
     	("#" . show-current-time-and-battery-in-modeline)
     	("/" . xah-close-current-buffer)
     	("\\" . xah-close-current-buffer)))

     ;; (define-key xah-fly-leader-key-map (kbd "u") 'helm-buffers-list)
     (define-key xah-fly-leader-key-map (kbd "u") 'switch-to-buffer)
     (define-key xah-fly-leader-key-map (kbd "x") 'generic-controls-toggle-media-playback)
     (define-key xah-fly-leader-key-map (kbd "h") 'helm-all-mark-rings)
     (define-key xah-fly-leader-key-map (kbd "g") 'akater-non-interactive-search)
     ;; SPC * is SPC generic-replace
     ;; so this volume binding is not very consistent
     (define-key xah-fly-leader-key-map (kbd "*") 'volume)
     (define-key xah-fly-leader-key-map (kbd "-") 'toggle-input-method)
     (define-key xah-fly-leader-key-map (kbd "}") 'split-window-below)
     (define-key xah-fly-leader-key-map (kbd "(") 'delete-window)
     (define-key xah-fly-leader-key-map (kbd "#") 'show-current-time-and-battery-in-modeline)
     (define-key xah-fly-leader-key-map (kbd "/") 'xah-close-current-buffer)
     (define-key xah-fly-leader-key-map (kbd "\\") 'xah-close-current-buffer)

     (define-key xah-fly-e-keymap (kbd "a") 'xah-insert-math-angle-bracket)
     ;; (define-key xah-fly-e-keymap (kbd "v") 'generic-controls-insert-verbatim-structure)
     (define-key xah-fly-e-keymap (kbd "v") 'akater-xah-insert-org-appropriate-monospace-marks)
     (define-key xah-fly-e-keymap (kbd "h") 'generic-controls-insert-new-structure)
     (define-key xah-fly-e-keymap (kbd "t") 'xah-insert-brace)
     (define-key xah-fly-e-keymap (kbd "SPC") 'math-insert-unicode)

     (define-key xah-fly-c-keymap (kbd "u") 'generic-controls-follow)
     (define-key xah-fly-c-keymap (kbd "c") 'helm-bookmarks)

     (define-key xah-fly-n-keymap (kbd "f") 'narrow-to-defun)  ;; was on t
     (define-key xah-fly-n-keymap (kbd "t") 'telega)
     (define-key xah-fly-n-keymap (kbd "u") 'generic-term)
     (define-key xah-fly-n-keymap (kbd "m") 'notmuch))

(provide 'xah-fly-keys-akater)
