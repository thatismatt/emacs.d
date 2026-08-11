;;; init-ui --- Frame, theme, font and mode-line configuration  -*- lexical-binding: t -*-

;;; Commentary:
;; Visual settings: frame chrome, cursor, mouse, themes, fonts and the mode-line.
;; `matt-keymap' is defined in init.el, which is loaded before this file.

;;; Code:

(defun dissoc (key alist)
  "Delete elements of ALIST where KEY is equal to the element's car."
  (delq (assoc key alist) alist))

;; startup
(setq inhibit-startup-screen t)
(setq initial-buffer-choice t) ;; scratch buffer
(setq initial-scratch-message ";; -*- lexical-binding: t -*-\n\n")

;; prevent ctrl mouse scroll changing the font size
(setq mouse-wheel-scroll-amount (dissoc '(control) mouse-wheel-scroll-amount))
(setq mouse-wheel-scroll-amount (dissoc '(control meta) mouse-wheel-scroll-amount))

(mouse-wheel-mode 1)

;; horizontal mouse scroll
(setq mouse-wheel-tilt-scroll t)
(setq mouse-wheel-flip-direction t) ;; osx style

;; hide tool bar & menu bar & tab bar
(tool-bar-mode -1)
(menu-bar-mode -1)
(tab-bar-mode -1)

;; scroll at same rate as the cursor - this stops the scroll "jumping" when you move off the top/bottom
(setq scroll-conservatively 10)

;; display keystrokes almost immediately
(setq echo-keystrokes 0.3)

(setq ring-bell-function 'ignore)

;; cursor - bar instead of a block
(set-default 'cursor-type '(bar . 2))
;; (set-default 'cursor-type 'hollow)
;; (set-default 'cursor-type 'hbar)
;; (setq cursor-type '(box . 10))
;; (setq cursor-type 'hollow)
;; (setq cursor-type 'box)
;; (setq cursor-type 'hbar)

;; window title - include file's full path
(setq frame-title-format
      '("" invocation-name
        (:eval (when (and (boundp 'server-name)
                          (not (equal server-name "server")))
                 (concat " - " server-name)))
        " - "
        (:eval (if (buffer-file-name)
                   (replace-regexp-in-string "%" "%%" (abbreviate-file-name (buffer-file-name)))
                 "%b"))))

;; double check iconification is intended - often accidental C-z
(advice-add 'iconify-frame :before-while (lambda (&rest _) (yes-or-no-p "Minimize, are you sure?")))

;; themes
(setq custom-theme-load-path
      (cons (expand-file-name "themes/" user-emacs-directory) custom-theme-load-path))

(defun matt-disable-current-theme ()
  "Disable the current theme, assumes only one theme is enabled."
  (interactive)
  (disable-theme (car custom-enabled-themes)))

(defun matt-disable-all-themes ()
  "Disable all loaded themes."
  (interactive)
  (when (not (eql nil custom-enabled-themes))
    (matt-disable-current-theme)
    (matt-disable-all-themes)))
(matt-define-key "t ESC" 'matt-disable-all-themes)

(defun matt-load-theme (theme)
  "Load THEME after disabling all loaded themes."
  (interactive
   (list
    (intern
     (completing-read "Load custom theme: "
                      (mapcar 'symbol-name (custom-available-themes))))))
  (matt-disable-all-themes)
  (load-theme theme t))
(matt-define-key "t l" 'matt-load-theme)

(defun matt-reload-theme ()
  "Reload the current theme."
  (interactive)
  (matt-load-theme (car custom-enabled-themes)))
(matt-define-key "t r" 'matt-reload-theme)

(defvar matt-default-theme 'xorbit)

(defvar matt-secondary-theme 'gruuvem)

(defun matt-load-default-theme ()
  "Load the default theme, specified by `matt-default-theme'."
  (interactive)
  (matt-load-theme matt-default-theme))
(matt-define-key "t d" 'matt-load-default-theme)

(defun matt-toggle-theme ()
  "Toggle between default and secondary themes."
  (interactive)
  (matt-load-theme
   (if (eq matt-secondary-theme (car custom-enabled-themes))
       matt-default-theme
     matt-secondary-theme)))
(matt-define-key "t t" 'matt-toggle-theme)

;; font
(defun matt-font-size (&optional sz)
  "Set the default font size to SZ."
  (interactive "NFont size: ")
  (if (numberp sz)
      (set-face-attribute 'default nil :height (truncate (* sz 10)))
    (round (/ (face-attribute 'default :height) 10.0))))
(matt-define-key "f f" 'matt-font-size)

(defun matt-font-face-wide ()
  "Change the default font family to a wide font."
  (interactive)
  (set-face-attribute 'default nil :width 'normal :weight 'normal :slant 'normal :family "Fira Mono"))
(matt-define-key "f w" 'matt-font-face-wide)

(defun matt-font-face-narrow ()
  "Change the default font family to a narrow font."
  (interactive)
  (set-face-attribute 'default nil :width 'normal :weight 'medium :slant 'normal :family "Victor Mono"))
(matt-define-key "f n" 'matt-font-face-narrow)

;; (list-fontsets nil)
;;
;; (set-face-attribute 'default nil :width 'regular :weight 'normal :slant 'normal)
;; (set-face-attribute 'default nil :family "Victor Mono")     ;; https://rubjo.github.io/victor-mono/
;; (set-face-attribute 'default nil :family "Iosevka")         ;; https://be5invis.github.io/Iosevka/
;; (set-face-attribute 'default nil :family "Inconsolata")     ;; apt: fonts-inconsolata
;; (set-face-attribute 'default nil :family "M+ 1mn")          ;; apt: fonts-mplus
;; (set-face-attribute 'default nil :family "M+ 1m")
;; (set-face-attribute 'default nil :family "VL Gothic")       ;; apt: fonts-vlgothic
;; (set-face-attribute 'default nil :family "Nimbus Mono L")
;; (set-face-attribute 'default nil :family "Liberation Mono") ;; apt: fonts-liberation
;; (set-face-attribute 'default nil :family "DejaVu Sans Mono")
;; (set-face-attribute 'default nil :family "Droid Sans Mono")
;; (set-face-attribute 'default nil :family "Mononoki")        ;; apt: fonts-mononoki
;; (set-face-attribute 'default nil :family "Space Mono")
;; (set-face-attribute 'default nil :family "Courier 10 Pitch")
;; (set-face-attribute 'default nil :family "Ubuntu Mono")
;; (set-face-attribute 'default nil :family "Menlo")           ;; osx
;; (set-face-attribute 'default nil :family "Lekton")          ;; brew
;; (set-face-attribute 'default nil :family "Share Tech Mono") ;; brew
;; (set-face-attribute 'default nil :family "NovaMono")        ;; brew
;; (set-face-attribute 'default nil :family "Fira Mono")       ;; brew

(defvar matt-font-size-default 14)

(defun matt-font-size-increase ()
  "Increase the font size by 1 point."
  (interactive)
  (matt-font-size (1+ (matt-font-size)))
  (message "Font size: %s" (matt-font-size)))
(global-set-key (kbd "C-=") 'matt-font-size-increase)

(defun matt-font-size-decrease ()
  "Decrease the font size by 1 point."
  (interactive)
  (matt-font-size (1- (matt-font-size)))
  (message "Font size: %s" (matt-font-size)))
(global-set-key (kbd "C--") 'matt-font-size-decrease)

(defun matt-font-size-default ()
  "Set the font to the default size, specified by `matt-font-size-default'."
  (interactive)
  (matt-font-size matt-font-size-default)
  (message "Font size: %s" (matt-font-size)))
(matt-define-key "f d" 'matt-font-size-default)

(matt-font-size-default)
(matt-font-face-narrow)

;; mode line
(defvar matt-mode-line-format-default)

(when (not (boundp 'matt-mode-line-format-default)) ;; make safe for re-evaluation
  (setq matt-mode-line-format-default mode-line-format))

(defvar matt-mode-line-format-minimal
  '("%e "
    mode-line-modified
    " "
    mode-line-buffer-identification
    mode-line-frame-identification
    mode-name
    ;; centre
    (:propertize " " display ((space :align-to (- right 10)))) ;; (length "[00:00:00]") => 10
    ;; right
    mode-line-misc-info))

(defun matt-toggle-minimal-mode-line ()
  "Toggle between the normal mode line and a minimal version."
  (interactive)
  (setq-default mode-line-format
                (if (eq mode-line-format matt-mode-line-format-minimal)
                    matt-mode-line-format-default
                  matt-mode-line-format-minimal)))
(matt-toggle-minimal-mode-line)

(defun matt-number-modes-cycle ()
  "Cycle through the column and line number modes."
  (interactive)
  (cond ((and line-number-mode column-number-mode)
         (line-number-mode -1)
         (column-number-mode -1))
        (line-number-mode
         (line-number-mode -1)
         (column-number-mode 1))
        (column-number-mode
         (line-number-mode 1)
         (column-number-mode 1))
        (:else
         (line-number-mode 1)
         (column-number-mode -1))))

(column-number-mode -1)
(line-number-mode -1)
(size-indication-mode -1)
(setq mode-line-percent-position nil)

(provide 'init-ui)

;;; init-ui.el ends here
