;;; init-toolbox --- Org, shell, search, and other tool integrations  -*- lexical-binding: t -*-

;;; Commentary:
;; Org-mode & time tracking, alarms/timers, sound & notifications, shells
;; (eshell/tramp), search (consult/grep/isearch), and assorted insert/utility
;; commands.
;; `matt-keymap' is defined in init.el, which is loaded before this file.

;;; Code:

(eval-when-compile
  (require 'use-package))

(defun matt-find-files (filenames)
  "Useful as eshell alias, FILENAMES can be multiple args or globs."
  (dolist (filename (if (consp (car filenames)) (car filenames) filenames))
    (find-file filename)))

(defvar matt-sound-command
  (cond ((executable-find "ffplay") (list "ffplay" "-nodisp" "-autoexit"))
        ((executable-find "paplay") (list "paplay"))
        ((executable-find "afplay") (list "afplay" "-v" "1.5"))
        (t                          nil)))

(defvar matt-sound-default-file
  (cond ((file-exists-p "/usr/share/sounds/sound-icons/trumpet-12.wav") "/usr/share/sounds/sound-icons/trumpet-12.wav") ;; linux
        ((file-exists-p "/System/Library/Sounds/Funk.aiff") "/System/Library/Sounds/Funk.aiff") ;; osx
        (t nil))
  "The default sound file to be played by `matt-sound-play'.")

(defun matt-sound-play (&optional sound)
  "Play SOUND, an audio file, by shelling out to `matt-sound-command'."
  (let ((sound (or sound matt-sound-default-file)))
    (when (and sound
               (file-exists-p (expand-file-name sound))
               (stringp (car matt-sound-command))
               (executable-find (car matt-sound-command)))
      (apply 'start-process "matt-sound-command" nil
             (seq-concatenate 'list matt-sound-command (list (expand-file-name sound)))))))

;; (matt-sound-play "/System/Library/Sounds/Basso.aiff")
;; (matt-sound-play "/System/Library/Sounds/Blow.aiff")
;; (matt-sound-play "/System/Library/Sounds/Bottle.aiff")
;; (matt-sound-play "/System/Library/Sounds/Frog.aiff")
;; (matt-sound-play "/System/Library/Sounds/Funk.aiff")
;; (matt-sound-play "/System/Library/Sounds/Glass.aiff")
;; (matt-sound-play "/System/Library/Sounds/Hero.aiff")
;; (matt-sound-play "/System/Library/Sounds/Morse.aiff")
;; (matt-sound-play "/System/Library/Sounds/Ping.aiff")
;; (matt-sound-play "/System/Library/Sounds/Pop.aiff")
;; (matt-sound-play "/System/Library/Sounds/Purr.aiff")
;; (matt-sound-play "/System/Library/Sounds/Sosumi.aiff")
;; (matt-sound-play "/System/Library/Sounds/Submarine.aiff")
;; (matt-sound-play "/System/Library/Sounds/Tink.aiff")

;; (matt-sound-play "/usr/share/sounds/sound-icons/trumpet-12.wav")
;; (matt-sound-play "/usr/share/sounds/sound-icons/canary-long.wav")
;; (matt-sound-play "/usr/share/sounds/sound-icons/cembalo-2.wav")
;; (matt-sound-play "/usr/share/sounds/sound-icons/cembalo-6.wav")
;; (matt-sound-play "/usr/share/sounds/sound-icons/cembalo-12.wav")
;; (matt-sound-play "/usr/share/sounds/sound-icons/gummy-cat-2.wav")
;; (matt-sound-play "/usr/share/sounds/sound-icons/piano-3.wav")
;; (matt-sound-play "/usr/share/sounds/sound-icons/prompt.wav")
;; (matt-sound-play "/usr/share/sounds/sound-icons/xylofon.wav")
;; (matt-sound-play "/usr/share/sounds/freedesktop/stereo/alarm-clock-elapsed.oga")
;; (matt-sound-play "/usr/share/sounds/freedesktop/stereo/complete.oga")
;; (matt-sound-play "/usr/share/sounds/freedesktop/stereo/message.oga")
;; (matt-sound-play "/usr/share/sounds/gnome/default/alerts/glass.ogg")
;; (matt-sound-play "/usr/share/sounds/gnome/default/alerts/drip.ogg")

(defun matt-beep ()
  "Play the default audio file.  Beep!"
  (interactive)
  (matt-sound-play))

(defun matt-notification (title message)
  "Display a native notification with TITLE and MESSAGE."
  (cond ((executable-find "osascript")
         (call-process "osascript" nil nil nil "-e"
                       (format "display notification %S with title %S" message title)))
        (t
         (message "No notification system setup"))))

(use-package comint
  :init
  (setq comint-input-ignoredups t))

(use-package isearch
  :bind (:map isearch-mode-map
              ("C-." . isearch-forward-symbol-at-point)))

(use-package eshell
  :init
  (add-hook 'eshell-first-time-mode-hook ;; can't use `:bind' because `eshell-mode-map' is buffer local
            (lambda ()
              (define-key eshell-hist-mode-map [up] 'previous-line)
              (define-key eshell-hist-mode-map [down] 'next-line)
              (define-key eshell-hist-mode-map [C-up] 'eshell-previous-matching-input-from-input)
              (define-key eshell-hist-mode-map [C-down] 'eshell-next-matching-input-from-input)
              (define-key eshell-hist-mode-map [M-up] 'eshell-previous-input)
              (define-key eshell-hist-mode-map [M-down] 'eshell-next-input)
              (define-key eshell-mode-map [home] 'eshell-bol)
              (kill-local-variable 'mode-line-format))) ;; ensure matt-toggle-minimal-mode-line works
  (defun matt-eshell-current-directory ()
    (interactive)
    (let ((path (file-name-directory (or (buffer-file-name) default-directory))))
      (eshell)
      (cd path)
      (eshell-reset)))
  (defun matt-eshell-other-buffers-directory ()
    (interactive)
    (when-let* ((filename (buffer-file-name (other-buffer)))
                (path (file-name-directory filename)))
      (cd path)
      (eshell-reset)))
  (defun matt-eshell-dwim-directory ()
    (interactive)
    (if (equal major-mode 'eshell-mode)
        (matt-eshell-other-buffers-directory)
      (matt-eshell-current-directory)))
  :config
  ;; FIX: currently breaks the input ring
  ;; (setq eshell-hist-ignoredups 'erase)
  (setq eshell-history-size (* 1024 1024))
  :bind (:map matt-keymap
              ("o e" . eshell)
              ("o d" . matt-eshell-dwim-directory)))

(use-package tramp
  :defer t
  :commands matt-file-reopen-as-root
  :config
  ;; open as root - from emacs prelude
  (defun matt-file-owner-uid (filename)
    "Return the UID of the FILENAME as an integer. See `file-attributes'."
    (nth 2 (file-attributes filename 'integer)))
  (defun matt-file-owned-by-user-p (filename)
    "Return t if file FILENAME is owned by the currently logged in user."
    (equal (matt-file-owner-uid filename)
           (user-uid)))
  (defun matt-find-alternate-file-as-root (filename)
    "Wraps `find-alternate-file' with opening a file as root."
    (find-alternate-file (concat "/sudo:root@localhost:" filename)))
  (defun matt-file-reopen-as-root ()
    "Find file as root if necessary."
    (interactive)
    (unless (or (tramp-tramp-file-p buffer-file-name)
                (equal major-mode 'dired-mode)
                (not (file-exists-p (file-name-directory buffer-file-name)))
                (file-writable-p buffer-file-name)
                (matt-file-owned-by-user-p buffer-file-name))
      (matt-find-alternate-file-as-root buffer-file-name))))

(use-package consult
  :ensure t
  :commands matt-consult-ripgrep-work
  :config
  (defun matt-consult-ripgrep-work ()
    (interactive)
    (consult--grep "Ripgrep" #'consult--ripgrep-make-builder "~/work/" nil))
  :bind (("M-y" . consult-yank-pop)
         ("C-x b" . consult-buffer)
         ("C-x f" . consult-recent-file)
         ("S-<down>" . consult-buffer)
         (:map matt-keymap
               ("g g" . consult-ripgrep)
               ("M-b" . consult-bookmark)
               ("c l" . consult-line)
               ("c m" . consult-mark)
               ("c g" . consult-global-mark)
               ("c p" . consult-project-buffer)
               ("c k" . consult-locate)
               ("M-r" . consult-register))))

(use-package grep
  :config
  (setq grep-find-ignored-directories
        (append grep-find-ignored-directories '("target" "out" "node_modules" "build" "dist" "bower")))
  (add-hook 'grep-mode-hook (lambda () (toggle-truncate-lines 1))))

(use-package calendar
  :init
  (add-hook 'calendar-today-visible-hook 'calendar-mark-today)
  (setq calendar-week-start-day 1)
  :bind (:map matt-keymap
              ("o c" . calendar)))

(use-package org
  :defer t
  :init
  (defface org-doing-face '((t (:inherit org-todo))) "org mode face for DOING items" :group 'org)
  (defface org-postponed-face '((t (:inherit org-done))) "org mode face for POSTPONED items" :group 'org)
  (defface org-query-face '((t (:inherit org-todo))) "org mode face for ??? (query) items" :group 'org)
  (setq org-fontify-done-headline nil)
  (setq org-todo-keywords '((sequence "TODO" "DOING" "DONE")
                            (sequence "BLOCKED")
                            (sequence "POSTPONED")
                            (sequence "DEPLOY" "DONE")
                            (sequence "???" "DONE")))
  (setq org-todo-keyword-faces
        '(("TODO" org-todo)
          ("DONE" org-done)
          ("DOING" org-doing-face)
          ("DEPLOY" org-postponed-face)
          ("POSTPONED" org-postponed-face)
          ("BLOCKED" org-postponed-face)
          ("???" org-query-face)))
  (setq org-adapt-indentation t) ;; fixes indentation of drawers (e.g. logbook/clock)
  (setq org-startup-folded t)
  (setq org-cycle-hide-drawer-startup nil)
  :config
  (use-package org-clock)
  (setq org-duration-format 'h:mm) ;; display days as hours
  (defun matt-org-insert-timestamp ()
    (interactive)
    (org-insert-time-stamp (org-current-time 0) 'with-hm 'inactive))
  (defun matt-org-clock-in ()
    "A stripped down version of `org-clock-in' that just inserts
    the current time in the correct position & format."
    (interactive)
    (save-excursion
      (org-clock-find-position nil)
      (insert-before-markers "\n")
      (backward-char 1)
      (org-indent-line)
      (insert org-clock-string " ")
      (matt-org-insert-timestamp)))
  (defun matt-org-clock-out ()
    "A stripped down version of `org-clock-out' that just inserts
    the current time in the correct position & format."
    (interactive)
    (save-excursion
      (org-clock-find-position nil)
      (goto-char (line-end-position))
      (insert "--")
      (matt-org-insert-timestamp)
      (org-clock-update-time-maybe)))
  (defun matt-org-clock-toggle ()
    (interactive)
    (save-excursion (org-clock-find-position nil)
                    ;; are we clocked in or out
                    (if (re-search-forward "--\\[.*?\\]" (line-end-position) t)
                        (matt-org-clock-in)
                      (matt-org-clock-out))))
  (defun matt-org-clock-report ()
    (interactive)
    (save-excursion
      (org-clock-report t))
    ;; scroll to the clock report at the top of the page
    (scroll-down))
  (defun matt-org-clock-fortnight ()
    (interactive)
    (goto-char (line-beginning-position))
    (org-insert-heading nil nil :top)
    (insert "F000 -  75:00")
    (org-insert-subheading nil)
    (insert "Forecast")
    (let* (;; TODO: find the previous Monday, if not today - e.g. bank holidays
           (t1  (decode-time (current-time)))
           (d1  (encode-time (make-decoded-time :second 0
                                                :minute 0
                                                :hour   0
                                                :day    (decoded-time-day   t1)
                                                :month  (decoded-time-month t1)
                                                :year   (decoded-time-year  t1)
                                                :dst    (decoded-time-dst   t1)
                                                :zone   (decoded-time-zone  t1)))))
      (mapc (lambda (i)
              (org-clock-find-position nil)
              (insert-before-markers "\n")
              (backward-char 1)
              (org-indent-line)
              (insert org-clock-string " ")
              (org-insert-time-stamp (time-add d1 (+ (* i 24 60 60)
                                                     (* 8 60 60)))
                                     'with-hm 'inactive)
              (insert "--")
              (org-insert-time-stamp (time-add d1 (+ (* i 24 60 60)
                                                     (* 16 60 60)))
                                     'with-hm 'inactive)
              (org-clock-update-time-maybe))
            ;; MTWTF    MTWT
            '(0 1 2 3 4 7 8 9 10)))
    (org-insert-heading nil)
    (insert "W000-000 - 9")
    (matt-org-clock-in))
  :bind ((:map org-mode-map
               ("C-<up>"      . org-backward-element)
               ("C-<down>"    . org-forward-element)
               ("C-S-<up>"    . org-metaup)
               ("C-S-<down>"  . org-metadown)
               ("S-<up>"      . nil)
               ("S-<down>"    . nil)
               ("S-<left>"    . nil)
               ("S-<right>"   . nil)
               ("M-<left>"    . nil)
               ("M-<right>"   . nil)
               ("C-<left>"    . nil)
               ("C-<right>"   . nil)
               ("C-c <left>"  . org-shiftleft)
               ("C-c <right>" . org-shiftright)
               ("C-c <up>"    . org-shiftup)
               ("C-c <down>"  . org-shiftdown)
               ("M-."         . org-open-at-point))
         (:map matt-keymap
               ("c c" . matt-org-clock-toggle)
               ("c r" . matt-org-clock-report)
               ("c f" . matt-org-clock-fortnight)
               ("l l" . org-store-link)
               ("l t" . org-toggle-link-display))))

(use-package org-bullets
  :ensure t
  :init (setq org-bullets-bullet-list '("●" "○"))
  :hook (org-mode . org-bullets-mode))

(use-package agent-shell
  :ensure t
  :bind (:map agent-shell-mode-map
              ;; Unbind things that interfere with `delete-selection-mode'
              ("n" . nil)
              ("p" . nil)
              ("r" . nil)
              ("+" . nil)
              ("-" . nil)
              ("0" . nil)))

(use-package alarm
  :config
  (defun matt-on-alarm (message time)
    (matt-sound-play)
    (matt-notification "Alarm" (format "%s (%s)" message time)))
  (add-hook 'alarm-hook 'matt-on-alarm)
  :bind (:map matt-keymap
              ("a a" . alarm)
              ("a l" . alarm-list)
              ("a n" . alarm-next)))

(use-package mortimer
  :config
  (defun matt-mortimer-on-complete (&rest _)
    (matt-sound-play)
    (matt-notification "Mortimer" "Mortimer timer complete"))
  (add-hook 'mortimer-complete-hook 'matt-mortimer-on-complete)
  :bind (:map matt-keymap
              ("m s" . mortimer-start)
              ("m p" . mortimer-pause-resume)
              ("m m" . mortimer-quick-toggle)
              ("m l" . mortimer-view-log)
              ("m k" . mortimer-clear-log)))

(defun matt-time-string-to-numeric (time-string)
  "Convert human readable TIME-STRING to a numeric value (minutes or hours).
e.g. \"30:30\" becomes 30.5."
  (cl-destructuring-bind
      (minutes seconds) (mapcar 'string-to-number (split-string time-string ":" t))
    (+ minutes (/ seconds 60.0))))

(defun matt-time-numeric-to-string (time)
  "Convert a numeric TIME value (minutes or hours) to human readable times.
e.g. 30.5 becomes \"30:30\"."
  (let* ((tm (abs time))
         (ms (floor tm))
         (ss (round (* 60 (- tm ms)))))
    (format "%s%02d:%02d" (if (< 0 time) "" "-") ms ss)))

(defun matt-time-numeric-to-symbol (time)
  "Convert a numeric TIME form to a symbol.
e.g. 30.5 becomes '30:30."
  (intern (matt-time-numeric-to-string time)))

(defun matt-symbol-or-string-to-string (s)
  "Convert S to a string."
  (cond ((stringp s) s)
        ((null s) nil) ;; (symbolp nil) => true!
        ((symbolp s) (symbol-name s))))

(defun matt-time-p (x)
  "Return t if X is a time symbol or string.
e.g. '11:00 or \"10:30\"."
  (when-let* ((s (matt-symbol-or-string-to-string x)))
    (when (string-match-p "^[0-9]+:[0-9][0-9]$" s)
      t)))

(defun matt-time-prepare (x)
  "Prepare the form X, a time maths expression, to Lisp."
  (cond
   ((matt-time-p x) `(matt-time-string-to-numeric (matt-symbol-or-string-to-string ',x)))
   ((consp x) (mapcar 'matt-time-prepare x))
   (t x)))

(defmacro matt-time-eval (form)
  "Evalute FORM using time maths."
  `(matt-time-numeric-to-symbol ,(matt-time-prepare form)))

(defun matt-insert-date (arg)
  "Insert the current date, use prefix ARG to select format.
e.g 2018-02-08, 08-Feb-2018 or Thu, 08 Feb 2018."
  (interactive "p")
  (insert (format-time-string
           (cond
            ((eq arg 16) "%a, %d %b %Y") ;; Thu, 08 Feb 2018
            ((eq arg 4)  "%d-%b-%Y")     ;; 08-Feb-2018
            (t           "%F"))          ;; 2018-02-08
           (current-time)))) ;;
(matt-define-key "i d" 'matt-insert-date)

(defun matt-insert-time (arg)
  "Insert the current time, use prefix ARG to select format.
e.g. 16:34:42, 16:34, 2018-02-08T16:34:42+0000 or 2018-02-08_16-34-42."
  (interactive "p")
  (insert (format-time-string
           (cond
            ((eq arg 64) "%Y-%m-%d_%H-%M-%S") ;; 2018-02-08_16-34-42
            ((eq arg 16) "%FT%T%z")           ;; 2018-02-08T16:34:42+0000
            ((eq arg 4)  "%R")                ;; 16:34
            (t           "%T"))               ;; 16:34:42
           (current-time))))
(matt-define-key "i t" 'matt-insert-time)

(defun matt-insert-timestamp (arg)
  "Insert a current timestamp, use prefix ARG to select format.
e.g. 2020012016131337, 2020-01-20_16-13-13, 1621854380123 or 1621854380."
  (interactive "p")
  (insert (format-time-string
           (cond
            ((eq arg 256) "%s")                ;; 1621854575
            ((eq arg 64)  "%s%3N")             ;; 1621854572121
            ((eq arg 16)  "%F %T")             ;; 2021-05-24 12:03:45
            ((eq arg 4)   "%Y-%m-%d_%H-%M-%S") ;; 2021-05-24_12-03-45
            (t            "%Y%m%d%H%M%S%2N"))  ;; 2021052412035569
           (current-time))))
(matt-define-key "i s" 'matt-insert-timestamp)

(defun matt-insert-underline (c)
  "Underline the line above with the character C."
  (interactive "cCharacter:")
  (forward-line -1)
  (let ((b (point))
        (e (point-at-eol)))
    (forward-line)
    (insert (make-string (- e b) c))))
(matt-define-key "i u" 'matt-insert-underline)

(defun matt-insert-filename (&optional arg)
  "Insert filename of current buffer, with prefix ARG insert just filename base."
  (interactive "P")
  (let ((filename (buffer-file-name)))
    (if (not filename)
        (message "This buffer is not associated with a file.")
      (insert (if arg (file-name-base filename) filename)))))
(matt-define-key "i f" 'matt-insert-filename)

(defun matt-insert-full-filename ()
  (interactive)
  (let ((filename (buffer-file-name)))
    (if (not filename) (message "This buffer is not associated with a file.")
      (insert filename))))
(matt-define-key "i C-f" 'matt-insert-full-filename)

(defun matt-http-get (url)
  "Retrieve and return the content of URL."
  (with-current-buffer (url-retrieve-synchronously url)
    (let ((content (buffer-substring (1+ (marker-position url-http-end-of-headers))
                                     (point-max))))
      (kill-buffer)
      content)))

(defun matt-http-get-insert (url)
  "Retrieve and Insert the content of URL."
  (interactive "sURL: ")
  (insert (matt-http-get url)))

(defun matt-insert-my-ip ()
  (interactive)
  (matt-http-get-insert "https://api.ipify.org"))
(matt-define-key "i i" 'matt-insert-my-ip)

(defun matt-random-name (&optional name syllables)
  "Generate a random name, with prefix NAME and SYLLABLES long."
  (let* ((common-closed '("b" "c" "d" "f" "g" "h" "k" "l" "m" "n" "p"
                          "r" "s" "t" "w"))
         (uncommon-closed '("x" "z" "q" "v" "v" "j" "j" "gg" "ll" "mm" "nn" "ss" "tt"))
         (enders '("b" "d" "g" "m" "n" "s" "r" "t"))
         ;; weight towards common letters
         (closed (append common-closed common-closed enders uncommon-closed))
         (vowels '("a" "e" "i" "o" "u" "ai" "au" "ie" "oa" "oi" "oo" "ou" "ue"))
         (syllables (or syllables (+ 2 (random 4))))
         (name (or name (concat (upcase (seq-random-elt common-closed))
                                (seq-random-elt vowels)
                                (seq-random-elt closed)))))
    (if (< syllables 3)
        (concat name (seq-random-elt vowels) (seq-random-elt enders))
      (matt-random-name (concat name (seq-random-elt vowels) (seq-random-elt closed))
                        (- syllables 1)))))

(defun matt-insert-random-name ()
  "Insert a random name, as generated by `matt-random-name'."
  (interactive)
  (insert (matt-random-name)))
(matt-define-key "i n" 'matt-insert-random-name)

(defun matt-region-size (begin end)
  "Report details about the region, i.e. between BEGIN and END."
  (interactive "r")
  (message "Size:  %s\nLines: %s\nBegin: %s\nEnd:   %s"
           (abs (- begin end))
           (1+ (abs (- (line-number-at-pos begin) (line-number-at-pos end))))
           begin end))
(matt-define-key "r s" 'matt-region-size)

(defun matt-chmod+x ()
  "Make the current file executable."
  (interactive)
  (let ((filename (buffer-file-name)))
    (chmod filename
           (file-modes-symbolic-to-number "+x" (file-modes filename)))))

(defun matt-execute-buffer ()
  "Run this buffer as an async shell command."
  (interactive)
  (let ((filename (expand-file-name (buffer-file-name))))
    (if (file-executable-p filename)
        (async-shell-command filename (concat "*Execute " (abbreviate-file-name filename) "*"))
      (message "This buffer isn't associated with an executable file"))))

(provide 'init-toolbox)

;;; init-toolbox.el ends here
