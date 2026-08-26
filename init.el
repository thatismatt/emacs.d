;;; init --- Matt Lee's init file  -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Emacs bootstrap + `matt-keymap' live here; everything else is split by topic
;; into lisp/init-*.el (ui, edit, workbench, toolbox, code).

;;; Code:

(defvar matt-init-start-time (current-time))

(defvar matt-init-stop-time)

(when (getenv "emacs_perf")
  (defun matt-require-perf-wrapper (orig feature &rest args)
    (let* ((require-start-time (current-time))
           (loaded (apply orig feature args)))
      (message "%06dμs | %s"
               (* 1000 1000 (float-time (time-subtract (current-time) require-start-time)))
               feature)
      loaded))
  (advice-add 'require :around 'matt-require-perf-wrapper))

;; gc tweaks - see http://bling.github.io/blog/2016/01/18/why-are-you-changing-gc-cons-threshold/
(setq garbage-collection-messages t)

;; time a gc collection
;; (let ((before gc-elapsed)) (garbage-collect) (- gc-elapsed before))

(defun matt-gc-inhibit ()
  "Increase the gc threshold to prevent garbage collection."
  (setq gc-cons-threshold (* 512 1024 1024)))
;; (add-hook 'minibuffer-setup-hook #'matt-gc-inhibit)
;; (remove-hook 'minibuffer-setup-hook #'matt-gc-inhibit)

(defun matt-gc-uninhibit ()
  "Return the gc threshold to a normal level."
  (setq gc-cons-threshold (* 8 1024 1024)))
;; (add-hook 'minibuffer-exit-hook #'matt-gc-uninhibit)
;; (remove-hook 'minibuffer-exit-hook #'matt-gc-uninhibit)

(defvar matt-gc-on-blur-timer nil)

(defun matt-gc-on-blur ()
  "Run gc when Emacs window loses focus AKA blurs.
Focus change event is debounced so we don't gc on focus."
  (if (frame-focus-state)
      (when matt-gc-on-blur-timer
        (cancel-timer matt-gc-on-blur-timer))
    (setq matt-gc-on-blur-timer (run-with-timer 5 nil #'garbage-collect))))

(add-function :after after-focus-change-function
              #'matt-gc-on-blur)

;; (remove-function after-focus-change-function #'matt-gc-on-blur)

(matt-gc-inhibit) ;; speedup startup

(require 'package)
(require 'seq)
(require 'cl-lib)

(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))
;; (add-to-list 'package-archives '("melpa-stable" . "https://stable.melpa.org/packages/"))

(package-initialize)

(unless package-archive-contents
  (package-refresh-contents))

(unless (package-installed-p 'use-package)
  (package-install 'use-package))

(eval-when-compile
  (require 'use-package))

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

(add-to-list 'load-path (expand-file-name "themes" user-emacs-directory)) ;; HACK: ensure matt-make-theme is on the load-path

(defun matt-recompile-packages ()
  "Recompile all packages in `package-user-dir'."
  (interactive)
  (byte-recompile-directory package-user-dir nil 'force))

(use-package exec-path-from-shell
  :ensure t
  :config
  (exec-path-from-shell-initialize))

(defvar matt-keymap (make-sparse-keymap))

(global-set-key (kbd "M-m") matt-keymap)

(defun matt-define-key (key def) ;; TODO: consider using transient-define-prefix (example usage cider-eval-menu)
  "Define key sequence KEY as DEF in personal keymap."
  (define-key matt-keymap (kbd key) def))

(defun matt-undefine-key (key)
  "Inverse of `matt-define-key', unbinds KEY from personal keymap."
  (define-key matt-keymap (kbd key) nil))

(require 'init-ui)

(require 'init-edit)

(require 'init-workbench)

(require 'init-toolbox)

(require 'init-code)

(defun matt-kill-emacs ()
  "Like `save-buffers-kill-emacs' but with confirmation."
  (interactive)
  (when (yes-or-no-p "Kill Emacs?")
    (save-buffers-kill-emacs)))

(matt-define-key "q" 'matt-kill-emacs)

(cond
 ((daemonp) (add-hook 'after-make-frame-functions
                      (lambda (frame)
                        (select-frame frame)
                        (matt-load-default-theme))))
 ((display-graphic-p) (matt-load-default-theme)))

;; require an init-local if present
(require 'init-local nil t)

(matt-gc-uninhibit)

(setq matt-init-stop-time (current-time))

(message "init time: %.2fms"
         (* 1000.0 (float-time (time-subtract matt-init-stop-time matt-init-start-time))))

(provide 'init)
;;; init.el ends here
