;;; init-edit --- Core editing behaviour and completion  -*- lexical-binding: t -*-

;;; Commentary:
;; Editing settings, text-manipulation commands, and the completion stack
;; (vertico/orderless/corfu/cape/embark).
;; `matt-keymap' is defined in init.el, which is loaded before this file.

;;; Code:

(eval-when-compile
  (require 'use-package))

(add-hook 'before-save-hook 'delete-trailing-whitespace)
;; (remove-hook 'before-save-hook 'delete-trailing-whitespace)
(setq kill-whole-line t)
(setq mouse-yank-at-point t) ;; middle click paste at point (not mouse pointer)
(setq require-final-newline nil)
(setq-default indent-tabs-mode nil)
(setq-default tab-width 2)
(setq-default fill-column 100)
(setq-default display-fill-column-indicator-character ?┆)
(global-auto-revert-mode t)
(setq use-short-answers t)
(delete-selection-mode t) ;; typing overwrites the active region
(save-place-mode 1)
(savehist-mode) ;; save minibuffer history
;; (repeat-mode -1) ;; see (describe-repeat-maps)
(setq history-delete-duplicates t)
(setq set-mark-command-repeat-pop t)
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
;; remove newlines with cycling whitespace
(setq cycle-spacing-actions '((just-one-space -) (delete-all-space -) restore))
;; (setq enable-recursive-minibuffers nil)
(setq read-process-output-max (* 1024 1024))

;; default to no wrap
(setq-default truncate-lines t)

;; store all backup and autosave files in the tmp dir
(setq backup-directory-alist
      `((".*" . ,temporary-file-directory)))
(setq auto-save-file-name-transforms
      `((".*" ,temporary-file-directory t)))

;; enable stuff
(put 'upcase-region    'disabled nil)
(put 'downcase-region  'disabled nil)
(put 'scroll-left      'disabled nil)
(put 'narrow-to-page   'disabled nil)
(put 'narrow-to-region 'disabled nil)
(put 'list-timers      'disabled nil)

(defun matt-wrap-mode ()
  "Interactively adjust the fill column for wrapping."
  (interactive)
  (let ((map (make-sparse-keymap)))
    (define-key map [left]  (lambda () (interactive) (setq fill-column (1- fill-column))))
    (define-key map [right] (lambda () (interactive) (setq fill-column (1+ fill-column))))
    (define-key map "?" (lambda () (interactive) (message "Current fill column: %s" fill-column)))
    (define-key map "v" 'display-fill-column-indicator-mode)
    (define-key map (kbd "M-q") 'prog-fill-reindent-defun)
    (set-transient-map map t nil "Adjust wrapping %k")))

(defun matt-collapse-whitespace (begin end)
  "Replace all whitespace between BEGIN and END with single spaces."
  (interactive "r")
  (deactivate-mark)
  (save-excursion
    (save-restriction
      (narrow-to-region begin end)
      (goto-char (point-min))
      (let ((whitespace-regex (if (or (equal major-mode 'clojure-mode)
                                      (equal major-mode 'clojurescript-mode)
                                      (equal major-mode 'clojurec-mode))
                                  ;; for clojure treat leading commas as whitespace - e.g. in maps {:k :v, :l :w}
                                  (rx (seq (? ",") (+ (or (syntax -) "\n"))))
                                (rx (+ (or (syntax -) "\n"))))))
        (while (ignore-errors (re-search-forward whitespace-regex))
          (replace-match " "))))))

(defun matt-dwim-spacing ()
  "If the region (between BEGIN and END) is active behave as `matt-collapse-whitespace' otherwise do `cycle-spacing'."
  (interactive)
  (if (use-region-p)
      (matt-collapse-whitespace (region-beginning) (region-end)) ;; TODO: create a cycling version to parallel cycle-spacing
    (cycle-spacing)))

(use-package dabbrev
  :config
  ;; remove suggestions in hidden buffers
  (setq dabbrev-ignored-buffer-regexps (list (rx bos " "))))

(use-package vundo
  :ensure t
  :config
  (setq vundo-glyph-alist vundo-unicode-symbols)
  (setq vundo-window-max-height 10)
  (setq vundo-compact-display t)
  :bind ("M-_" . vundo))

(use-package abbrev-mode
  :hook (sql-mode
         sql-interactive-mode
         clojure-mode
         org-mode
         emacs-lisp-mode))

(use-package vertico
  :ensure t
  :init
  (vertico-mode))

(use-package orderless
  :ensure t
  :init
  (setq orderless-match-faces [match])
  (setq completion-styles '(orderless basic)) ;; reversing this order breaks cider's completion
  (setq completion-category-defaults nil)
  (setq completion-category-overrides '((file (styles partial-completion))))
  (setq orderless-matching-styles '(orderless-literal orderless-initialism)))

(use-package corfu
  :ensure t
  :config
  (defun matt-corfu-on ()
    "Enable Corfu in the minibuffer if `completion-at-point' is bound."
    (when (where-is-internal #'completion-at-point (list (current-local-map)))
      (corfu-mode 1)))
  :custom
  (corfu-cycle t)
  (corfu-auto t)
  (corfu-auto-prefix 2)
  :hook (minibuffer-setup . matt-corfu-on)
  :init
  (global-corfu-mode))

(use-package cape
  :ensure t
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file))

(use-package embark
  :ensure t
  :bind (("C-." . embark-act)
         ;; "M-." . embark-dwim
         ("C-h B" . embark-bindings))
  :init
  (setq prefix-help-command #'embark-prefix-help-command)) ;; C-h binding

(use-package embark-consult
  :ensure t)

(use-package idle-highlight-mode
  :ensure t
  :hook (prog-mode))

(use-package multiple-cursors
  :ensure t
  :bind (:map matt-keymap
              ("<down>" . mc/mark-more-like-this-extended)
              ("m r"    . mc/edit-lines)                            ;; mnemonic "multiple-cursors rectangle"
              ("r r"    . mc/mark-all-symbols-like-this-in-defun))) ;; mnemonic "refactor rename"

(use-package move-text
  :ensure t
  :bind (("C-S-<up>"   . move-text-up)
         ("C-S-<down>" . move-text-down)))

(use-package string-inflection
  :ensure t
  :config
  (defun string-inflection-snake-kebab-function (str)
    "foo_bar => foo-bar"
    (if (string-inflection-kebab-case-p str)
        (string-inflection-underscore-function str)
      (string-inflection-kebab-case-function str)))
  (defun string-inflection-snake-kebab ()
    "foo_bar => foo-bar"
    (interactive)
    (string-inflection--symbol-or-region #'string-inflection-snake-kebab-function))
  :bind (:map matt-keymap
              ("-"   . string-inflection-snake-kebab)
              ("M--" . string-inflection-all-cycle)))

(use-package image
  :bind (:map image-map
              ("=" . image-increase-size)))

(defun matt-font-lock-comment-annotations ()
  "Highlight well known comment annotations."
  (font-lock-add-keywords
   nil '((" \\<\\(\\(FIX\\|TODO\\|NOTE\\|HACK\\|DEBUG\\|XXX\\|\\?\\?\\?\\)\\)[: ]"
          1 font-lock-warning-face t))))
(add-hook 'prog-mode-hook 'matt-font-lock-comment-annotations)
(add-hook 'web-mode-hook 'matt-font-lock-comment-annotations)
(add-hook 'css-mode-hook 'matt-font-lock-comment-annotations)
(add-hook 'conf-mode-hook 'matt-font-lock-comment-annotations)
(add-hook 'sql-mode-hook 'matt-font-lock-comment-annotations)

(defun matt-indent-buffer ()
  "Indent the whole buffer."
  (interactive)
  (indent-region (point-min) (point-max)))
(matt-define-key "<tab>" 'matt-indent-buffer)

(defun matt-change-at-point (f)
  "Adjust the thing at point by applying F."
  (skip-chars-backward "0-9")
  (if (looking-at "[0-9]+")
      (let* ((raw (match-string 0))
             (format-string (format "%%0%dd" (length raw)))
             (new-value (max 0 (funcall f (string-to-number raw)))))
        (replace-match (format format-string new-value)))
    (error "Nothing matched at point")))

(defun matt-increment-at-point (&optional arg)
  "Increment the thing at point, with ARG increment by that amount."
  (interactive "p")
  (matt-change-at-point (lambda (x) (+ x (or arg 1)))))
(matt-define-key "p +" 'matt-increment-at-point)
(matt-define-key "p =" 'matt-increment-at-point)

(defun matt-decrement-at-point (&optional arg)
  "Decrement the thing at point, with ARG Decrement by that amount."
  (interactive "p")
  (matt-change-at-point (lambda (x) (- x (or arg 1)))))
(matt-define-key "p -" 'matt-decrement-at-point)
(matt-define-key "p _" 'matt-decrement-at-point)

(defun matt-adjust-at-point ()
  "Start interactive adjustment of the thing at point."
  (interactive)
  (set-transient-map
   (define-keymap
     "-" #'matt-decrement-at-point
     "+" #'matt-increment-at-point
     "_" #'matt-decrement-at-point
     "=" #'matt-increment-at-point)
   (lambda () (memq this-command '(matt-increment-at-point
                                   matt-decrement-at-point
                                   ;; don't exit on movement
                                   previous-line next-line
                                   left-char right-char
                                   forward-char backward-char
                                   forward-word backward-word
                                   right-word left-word)))
   nil "Adjust at point %k"))
(matt-define-key "p p" 'matt-adjust-at-point)

(global-set-key (kbd "C-d")           'backward-delete-char)
(global-set-key (kbd "<M-backspace>") 'backward-kill-word)
(global-set-key (kbd "<C-backspace>") 'backward-kill-word)
(global-set-key (kbd "M-DEL")         'kill-word)
(global-set-key (kbd "<M-delete>")    'kill-word)
(global-set-key (kbd "M-SPC")         'matt-dwim-spacing)
(global-set-key (kbd "M-u")           'upcase-dwim)
(global-set-key (kbd "M-l")           'downcase-dwim)
(global-set-key (kbd "M-c")           'capitalize-dwim)
(matt-define-key "r a"                'align-regexp)
(matt-define-key "f r"                'query-replace)                      ;; mnemonic "find & replace"
(matt-define-key "l s"                'sort-lines)
(matt-define-key "w w"                'visual-line-mode)                   ;; mnemonic "wrap word"
(matt-define-key "w v"                'display-fill-column-indicator-mode) ;; mnemonic "wrap view"
(matt-define-key "w f"                'auto-fill-mode)                     ;; mnemonic "wrap fill"
(matt-define-key "w c"                'set-fill-column)                    ;; mnemonic "wrap column"
(matt-define-key "w m"                'matt-wrap-mode)

(provide 'init-edit)

;;; init-edit.el ends here
