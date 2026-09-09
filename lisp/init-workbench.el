;;; init-workbench --- Buffers, windows, files and projects  -*- lexical-binding: t -*-

;;; Commentary:
;; Everything for finding your way around: files, buffers, windows, projects,
;; hot-buffers layouts, and the "open X file" shortcuts.
;; `matt-keymap' is defined in init.el, which is loaded before this file.

;;; Code:

(eval-when-compile
  (require 'use-package))

;; window splitting - always horizontal
(setq split-height-threshold 0)
(setq split-width-threshold nil)

(use-package recentf
  :config
  (setq recentf-save-file (expand-file-name "recentf" user-emacs-directory))
  (setq recentf-max-saved-items 500)
  (setq recentf-max-menu-items 15)
  (setq recentf-auto-cleanup 'never) ;; disable - can cause problems with remote files
  (recentf-mode 1))

(use-package dired
  :config
  (when (executable-find "gls")
    ;; when available use ls from coreutils not osx's default
    (setq insert-directory-program "gls"))
  (setq dired-use-ls-dired t) ;; force the --dired option
  (setq dired-listing-switches "-al --group-directories-first"))

(use-package buffer-naming
  :config
  (buffer-naming-load)
  (buffer-naming-set-fn 'project-el-buffer-naming-fn))

(use-package ffap
  :bind ("C-x C-f" . find-file-at-point))

(defvar matt-scratch-file-locations
  (list "dev/scratch*" "dev/*/scratch*" "dev/*/*/scratch*"
        "src/scratch*" "src/*/scratch*" "src/*/*/scratch*"))

(use-package project
  :config
  (defun matt-project-find-scratch ()
    (interactive)
    (let* ((pr                (project-current t))
           (dir               (project-root pr))
           (scratch-files     (seq-remove #'file-directory-p
                                          (mapcan (lambda (pattern)
                                                    (file-expand-wildcards (concat dir pattern) t))
                                                  matt-scratch-file-locations)))
           (current-file-name (buffer-file-name))
           (current-extension (when current-file-name (file-name-extension current-file-name)))
           (scratch-file      (if (= (length scratch-files) 1)
                                  (car scratch-files)
                                (car (seq-filter (lambda (file) (equal (file-name-extension file) current-extension))
                                                 scratch-files)))))
      (cond
       ((and scratch-files
             (or (null scratch-file)
                 (equal current-file-name scratch-file)))
        (find-file (completing-read "Open scratch file: " (mapcar #'abbreviate-file-name scratch-files))))
       ((and scratch-file (file-exists-p scratch-file))
        (find-file scratch-file))
       (t
        (message "No scratch file found")))))
  (defun matt-test-file-p (file)
    ;; (rx bol (* any) "/test/" (* any) "_test.clj" (optional (any "sc")) eol)
    (string-match-p "^.*/test/.*_test\\.clj[sc]?$" file))
  (defun matt-guess-test-file (src-file)
    (thread-last src-file
                 (replace-regexp-in-string "/src/" "/test/")
                 (replace-regexp-in-string "\\(\\.clj[sc]?\\)" "_test\\1")))
  (defun matt-try-guess-test-file (file-name)
    (when (and file-name (not (matt-test-file-p file-name)))
      (matt-guess-test-file file-name)))
  (defun matt-guess-src-file (test-file)
    (thread-last test-file
                 (replace-regexp-in-string "/test/" "/src/")
                 (replace-regexp-in-string "_test\\(\\.clj[sc]?\\)" "\\1")))
  (defun matt-guess-other-file (file)
    (when file
      (let ((other-file (if (matt-test-file-p file)
                            (matt-guess-src-file file)
                          (matt-guess-test-file file))))
        (when (and other-file
                   (not (equal file other-file))
                   (file-exists-p other-file))
          other-file))))
  (defun matt-toggle-between-src-and-test ()
    (interactive)
    (let* ((file-name (buffer-file-name))
           (other-file (matt-guess-other-file file-name))
           (test-file-name (matt-try-guess-test-file file-name)))
      (cond (other-file
             (find-file other-file))
            ((and test-file-name
                  (yes-or-no-p (format "Test file %s doesn't exist, create it?" test-file-name)))
             (find-file test-file-name))
            (t
             (message "No matching src or test file found")))))
  (defun matt-guess-related-file (file)
    (let* ((sibling-files (seq-remove (lambda (f) (or (file-directory-p f)
                                                      (file-equal-p f file)
                                                      (string-prefix-p ".#" f))) ;; lock files
                                      (directory-files (file-name-parent-directory file))))
           ;; this.txt & that.txt
           (file-ext      (url-file-extension file))
           (ext-files     (seq-filter (lambda (f) (equal (url-file-extension f)
                                                         file-ext))
                                      sibling-files))
           ;; NOTE: could improve this prefix calculation, for now this works with numeric prefixes
           ;; e.g. 20250713-up.txt 20250713-down.txt
           (prefix-fn     (lambda (f) (when (string-match (rx (group (1+ num))) f) (match-string 0 f))))
           (file-prefix   (funcall prefix-fn (file-name-nondirectory file)))
           (prefix-files  (when file-prefix
                            (seq-filter (lambda (f) (equal file-prefix (funcall prefix-fn f)))
                                        ext-files)))
           ;; e.g. foo.in & foo.out
           (file-no-ext   (file-name-sans-extension (file-name-nondirectory file)))
           (no-ext-files  (seq-filter (lambda (f) (equal (file-name-sans-extension f)
                                                         file-no-ext))
                                      sibling-files)))
      (cond ((eq 1 (length sibling-files)) (car sibling-files))
            ((eq 1 (length ext-files))     (car ext-files))
            ((eq 1 (length prefix-files))  (car prefix-files))
            ((eq 1 (length no-ext-files))  (car no-ext-files)))))
  (defun matt-toggle-related-file ()
    (interactive)
    (if-let* ((file-name    (buffer-file-name))
              (related-file (matt-guess-related-file file-name)))
        (find-file related-file)
      (message "No related file found")))
  :bind (:map matt-keymap
              ("M-p" . project-switch-project)
              ("p b" . project-switch-to-buffer)
              ("p f" . project-find-file)
              ("p t" . matt-toggle-between-src-and-test)
              ("p r" . matt-toggle-related-file)
              ("p s" . matt-project-find-scratch)))

(defun matt-disposable-buffer-p (buf)
  "The buffer BUF is disposable, i.e. can be killed safely."
  (or (eq 'dired-mode (with-current-buffer buf major-mode))
      (and (null (get-buffer-process buf)) ;; ref. cider repl buffer
           (string-match-p
            (rx (and bos
                     (or "*Messages*" "*Completions*" "*info*" "*Help*" "*Backtrace*" "*Warnings*"
                         "*Compile-Log*" "*Async-native-compile-log*" "*Shell Command Output*"
                         "*Occur*" "*vc*" "*vc-" "*Man " "*WoMan" "*Calendar*" "*Ediff" "*Bookmark List*"
                         "*Packages*" "magit-" "*ag search" "*eldoc" "*Alarm*" "*Alarm List*" "*cider-"
                         "*sesman " "*Flycheck" "*Mortimer*")))
            (buffer-name buf)))))

(defun matt-clean-buffers (&optional arg)
  "Kill all \"disposable\" buffers.
With prefix ARG also kill all unmodified file buffers."
  (interactive "P")
  (thread-last (buffer-list)
    (seq-filter (lambda (buf)
                  (or (matt-disposable-buffer-p buf)
                      (and arg
                           (not (eq 'org-mode (with-current-buffer buf major-mode)))
                           (buffer-file-name buf)
                           (not (buffer-modified-p buf))))))
    (seq-do 'kill-buffer)))

(use-package ibuffer
  :init
  (setq ibuffer-default-sorting-mode 'filename/process) ;; groups file buffers together
  (setq ibuffer-show-empty-filter-groups nil)
  (setq ibuffer-formats
        '((mark modified read-only
                " " (name 52 52 :left :elide)
                " " filename-and-process)
          (mark modified read-only
                " " (name 25 25 :left :elide)
                " " (size 9 -1 :right)
                " " (mode 16 16 :left :elide)
                " " filename-and-process)))
  ;; (use-package ibuffer-vc
  ;;   :ensure t
  ;;   :config
  ;;   (defun matt-ibuffer-vc-ignore-some-buffers (f buf)
  ;;     (when (or (buffer-file-name buf)
  ;;               (eq 'cider-repl-mode (with-current-buffer buf major-mode))
  ;;               (and (get-buffer-process buf)
  ;;                    (string-match-p "^nrepl" (process-name (get-buffer-process buf)))))
  ;;       (funcall f buf)))
  ;;   (advice-add 'ibuffer-vc-root :around 'matt-ibuffer-vc-ignore-some-buffers)
  ;;   :hook (ibuffer . ibuffer-vc-set-filter-groups-by-vc-root))
  (use-package ibuffer-project
    :ensure t
    :config (defun matt-ibuffer-project-hook ()
              (message "hi")
              (setq ibuffer-filter-groups (ibuffer-project-generate-filter-groups))
              (ibuffer-update nil t)) ;; force filtering to occur
    :hook (ibuffer . matt-ibuffer-project-hook))
  :bind ("C-x C-b" . 'ibuffer))

(use-package bookmark
  :bind (:map matt-keymap
              ("b m" . bookmark-set)
              ("b j" . bookmark-jump)
              ("b l" . bookmark-bmenu-list)))

(use-package display-line-numbers
  :hook (prog-mode . display-line-numbers-mode)
  :config
  (setq display-line-numbers-width-start t)
  (setq display-line-numbers-widen t))
(matt-define-key "l n" 'display-line-numbers-mode)

(defvar matt-journal-file "~/Documents/journal.org")
(defvar matt-log-file "~/Documents/log.org")
(defvar matt-journal+log-group "journal+log")

(use-package hot-buffers
  :config
  (hot-buffers-save matt-journal+log-group (list matt-journal-file matt-log-file))
  (defun matt-journal+log ()
    (interactive)
    (if (equal matt-journal+log-group (hot-buffers--active-name))
        (hot-buffers-back)
      (hot-buffers-activate matt-journal+log-group)))
  :bind
  (:map matt-keymap
        ("M-m" . matt-journal+log))
  :bind-keymap
  ("M-m j" . hot-buffers-keymap))

;; (defun matt-journal ()
;;   "Open my journal."
;;   (interactive)
;;   (find-file matt-journal-file))

;; (defun matt-log ()
;;   "Open my log."
;;   (interactive)
;;   (find-file matt-log-file))

;; (defun matt-journal+log-window-configuration-p ()
;;   "Return t if my journal & log are open."
;;   (and (< 1 (length (window-list)))
;;        (or (equal (expand-file-name matt-log-file)
;;                   (buffer-file-name))
;;            (equal (expand-file-name matt-journal-file)
;;                   (buffer-file-name)))))

;; (defvar matt-journal+log-window-configuration-stash nil)

;; (defun matt-journal+log ()
;;   "Open my journal & log."
;;   (interactive)
;;   (setq matt-journal+log-window-configuration-stash (current-window-configuration))
;;   (delete-other-windows)
;;   (matt-log)
;;   (split-window nil nil t)
;;   (matt-journal))

;; (defun matt-journal+log-back ()
;;   "Close my journal & log."
;;   (interactive)
;;   (when matt-journal+log-window-configuration-stash
;;     (set-window-configuration matt-journal+log-window-configuration-stash)
;;     ;; ensure the journal and log don't just "reappear" on next matt-mru-buffer call
;;     (bury-buffer (find-file-noselect matt-journal-file))
;;     (bury-buffer (find-file-noselect matt-log-file))))

;; (defun matt-journal+log-toggle ()
;;   "Open/close my journal & log."
;;   (interactive)
;;   (if (matt-journal+log-window-configuration-p)
;;       (matt-journal+log-back)
;;     (matt-journal+log)))
;; (matt-define-key "M-m" 'matt-journal+log-toggle)

(defun matt-kill-this-buffer ()
  "Kill buffer without confirmation."
  (interactive)
  (kill-buffer (current-buffer)))
(global-set-key (kbd "C-x k") 'matt-kill-this-buffer)

(defun matt-mru-buffer ()
  "Switch to the most recently used buffer."
  (interactive)
  (switch-to-buffer (other-buffer (current-buffer))))

(defun matt-other-window-or-split ()
  "Switch to another window, creating one if needed.
New window's buffer is selected according to `matt-mru-buffer'."
  (interactive)
  (if (> (count-windows) 1)
      (other-window 1)
    (matt-mru-buffer)
    (split-window-right)
    (matt-mru-buffer)))
(defun matt-delete-other-windows-or-split ()
  (interactive)
  (if (> (count-windows) 1)
      (delete-other-windows)
    (split-window-right)
    (matt-mru-buffer)
    (other-window 1)))
(global-set-key (kbd "S-<up>") 'matt-mru-buffer)
(global-set-key (kbd "S-<right>") 'matt-other-window-or-split)
(global-set-key (kbd "S-<left>") 'matt-delete-other-windows-or-split)

;; TODO: migrate all the window stuff to window.el & window-x.el, which have most of this functionality built in - see `window-prefix-map'
(defvar matt-window-delta 4)

(defun matt-window-adjust ()
  "Interactively adjust window size."
  (interactive)
  (let ((map (make-sparse-keymap)))
    ;; TODO: use ijkl
    (define-key map "-" (lambda () (interactive)
                          (shrink-window matt-window-delta (not (window--resizable-p nil (- matt-window-delta))))))
    (define-key map "=" (lambda () (interactive)
                          (enlarge-window matt-window-delta (not (window--resizable-p nil matt-window-delta)))))
    (define-key map "_" (lambda () (interactive)
                          (shrink-window matt-window-delta 'horizontal)))
    (define-key map "+" (lambda () (interactive)
                          (enlarge-window matt-window-delta 'horizontal)))
    (define-key map "[" (lambda () (interactive)
                          (shrink-window matt-window-delta 'horizontal)))
    (define-key map "]" (lambda () (interactive)
                          (enlarge-window matt-window-delta 'horizontal)))
    (define-key map "o" 'other-window)
    (define-key map "s" 'window-swap-states)
    (define-key map "t" 'window-layout-transpose)
    (define-key map "b" 'balance-windows)
    (define-key map "0" 'delete-window)
    (define-key map "1" 'delete-other-windows)
    (define-key map "2" 'split-window-below)
    (define-key map "3" 'split-window-right)
    (define-key map "n" 'next-buffer)
    (define-key map "p" 'previous-buffer)
    (set-transient-map map t nil "Adjust windows %k")))
(matt-define-key "w a" 'matt-window-adjust)
(matt-define-key "M-w" 'matt-window-adjust)

(defun matt-toggle-window-dedicated ()
  "Toggle whether the current active window is dedicated or not."
  (interactive)
  (let ((window (get-buffer-window (current-buffer))))
    (message
     (if (set-window-dedicated-p window
                                 (not (window-dedicated-p window)))
         "Window '%s' is dedicated"
       "Window '%s' is normal")
     window)))

(defun matt-scroll-mode ()
  "Enter a mode where arrow keys scroll and the cursor stays centered."
  (interactive)
  (let* ((map       (make-sparse-keymap))
         (exit-fun  (set-transient-map map t (lambda () (hl-line-mode -1)) "Scroll! %k"))
         (exit-mode (lambda () (interactive) (funcall exit-fun)))
         (go-up     (lambda () (interactive) (forward-line -1) (recenter nil t)))
         (go-down   (lambda () (interactive) (forward-line 1) (recenter nil t)))
         (fwd-p     (lambda () (interactive) (forward-paragraph 1) (recenter nil t)))
         (bkwd-p    (lambda () (interactive) (forward-paragraph -1) (recenter nil t))))
    (define-key map [up] go-up)
    (define-key map [down] go-down)
    (define-key map [C-up] bkwd-p)
    (define-key map [C-down] fwd-p)
    (define-key map "q" exit-mode)
    (define-key map [return] exit-mode)
    (move-to-window-line nil)
    (hl-line-mode 1)))
(matt-define-key "<up>" 'matt-scroll-mode)

(defun matt-runs ()
  "Open the file used to track my running."
  (interactive)
  (find-file "~/notes/runs.org"))
(matt-define-key "o r" 'matt-runs)

(defun matt-clear-register (r)
  "Clear register R."
  (interactive (list (register-read-with-preview "Clear register: ")))
  (set-register r nil))

(defun matt-register-store-or-jump (register)
  "Jump to REGISTER or with prefix ARG store point to REGISTER."
  (lambda (arg)
    (interactive "P")
    (if arg
        (point-to-register register)
      ;; TODO: somehow incorporate (window-configuration-to-register register)
      (jump-to-register register))))

(matt-define-key "M-a" (matt-register-store-or-jump ?a))
(matt-define-key "M-s" (matt-register-store-or-jump ?s))
(matt-define-key "M-d" (matt-register-store-or-jump ?d))
(matt-define-key "M-f" (matt-register-store-or-jump ?f))

(defun matt-open-init ()
  "Open my Emacs init file."
  (interactive)
  (find-file (expand-file-name "init.el" user-emacs-directory)))
(matt-define-key "o i" 'matt-open-init)

(defun matt-open-theme ()
  "Open my Emacs theme file."
  (interactive)
  (if-let* ((theme (car custom-enabled-themes)))
      (find-file (expand-file-name (format "themes/%s-theme.el" theme) user-emacs-directory))
    (message "No theme currently active")))
(matt-define-key "o t" 'matt-open-theme)

(defun matt-open-todo ()
  "Open my todo file."
  (interactive)
  (find-file "~/notes/todo.org"))

(defun matt-open-awesome-rc ()
  "Open my awesome rc.lua file."
  (interactive)
  (find-file "~/.config/awesome/rc.lua"))
(matt-define-key "o a" 'matt-open-awesome-rc)

(defun matt-open-keymap ()
  "Open my keyboard layout file."
  (interactive)
  (find-file "~/code/qmk_firmware/keyboards/crkbd/keymaps/thatismatt/keymap.c"))
(matt-define-key "o k" 'matt-open-keymap)

(defun matt-open-temp-file ()
  "Open a temporary file named with a timestamp."
  (interactive)
  (let* ((timestamp (format-time-string "%Y-%m-%d_%H-%M-%S" (current-time)))
         (filename  (format "~/tmp/emacs-temp-%s" timestamp)))
    (find-file filename)))

(defun matt-open-temp-buffer ()
  "Open a temporary buffer named with a timestamp."
  (interactive)
  (let* ((timestamp (format-time-string "%Y-%m-%d_%H-%M-%S" (current-time)))
         (buffer    (format "*temp-%s*" timestamp)))
    (switch-to-buffer buffer)))

(defun matt-open-temp (&optional buffer-only)
  "Open a temporary buffer with backing file, unless BUFFER-ONLY."
  (interactive "P")
  (if buffer-only
      (matt-open-temp-buffer)
    (matt-open-temp-file)))
(matt-define-key "o p" 'matt-open-temp)

(defun matt-org-title ()
  "Insert an org formatted title, based on the filename."
  (interactive)
  (let* ((date (format-time-string "%a, %d %B %Y" (current-time)))
         (title (capitalize (file-name-base (buffer-file-name)))))
    (insert (format "#+TITLE: %s - %s\n" title date))))

(defun matt-open-org-file (filename)
  "Open an org file named FILENAME with timestamp appended."
  (interactive "F")
  (let* ((timestamp (format-time-string "%Y-%m-%d" (current-time)))
         (filename-full (format "%s-%s.%s" filename timestamp "org")))
    (find-file filename-full)
    (matt-org-title)))
(matt-define-key "o o" 'matt-open-org-file)

(defun matt-open-note-file (filename)
  (interactive
   (list
    (completing-read "Open note: "
                     (append (file-expand-wildcards "~/notes/*.org")
                             (file-expand-wildcards "~/Documents/*.org")))))
  (find-file filename))
(matt-define-key "o n" 'matt-open-note-file)

(defun matt-create-scratch-buffer ()
  "Create a new scratch buffer."
  (interactive)
  (let ((buf (generate-new-buffer "*scratch*")))
    (switch-to-buffer buf)
    (funcall initial-major-mode)
    (insert initial-scratch-message)))

(defun matt-open-scratch-buffer ()
  "Switch to the scratch buffer."
  (interactive)
  (switch-to-buffer "*scratch*"))
(matt-define-key "o s" 'matt-open-scratch-buffer)

(defun matt-open-messages-buffer ()
  "Switch to the messages buffer."
  (interactive)
  (switch-to-buffer "*Messages*"))
(matt-define-key "o m" 'matt-open-messages-buffer)

(defun matt-delete-file-and-buffer ()
  "Kill the buffer and delete the associated file."
  (interactive)
  (let ((filename (buffer-file-name)))
    (cond ((not filename)
           (message "This buffer is not associated with a file."))
          ((y-or-n-p (format "Are you sure you want to delete %s?" filename))
           (delete-file filename)
           (kill-buffer (current-buffer))
           (message "%s deleted." filename))
          (:else
           (message "%s not deleted." filename)))))
(matt-define-key "C-k" 'matt-delete-file-and-buffer)

(defun matt-recenter-region (begin end)
  "Center the display on the region, i.e. between BEGIN and END."
  (interactive "r")
  (save-excursion
    (goto-char (point-min))
    (forward-line (/ (+ (line-number-at-pos begin)
                        (line-number-at-pos end))
                     2))
    (recenter nil t)))
(defun matt-recenter-region-top-bottom ()
  "Center on the region, or behave as `recenter-top-bottom'."
  (interactive)
  (if (use-region-p)
      (matt-recenter-region (region-beginning) (region-end))
    (call-interactively 'recenter-top-bottom)))
;; matt-recenter-region-top-bottom hangs when called repeatedly in the minibuffer
(bind-key "C-l" 'matt-recenter-region-top-bottom nil (not (minibufferp)))

(matt-define-key "b b" 'bury-buffer)
(matt-define-key "w b" 'balance-windows)
(matt-define-key "w t" 'window-layout-transpose)
(matt-define-key "w s" 'window-swap-states)

(provide 'init-workbench)

;;; init-workbench.el ends here
