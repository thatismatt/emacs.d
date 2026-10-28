;;; alarm --- Display a message in a new frame at a specified time  -*- lexical-binding: t -*-

;;; Commentary:
;; Use Emacs as an alarm.

;;; TODO:
;; - use cl-defstruct for the alarm "object"

;;; Code:

(eval-when-compile (require 'cl-lib))

(require 'seq)
(require 'time-date)
(require 'timer)

(defvar alarm-alist nil
  "An alist of alarms.")

;; TODO: conditionally add dbus based alarm popup
;; (require 'notifications)
;; (defun alarm-notification (message time)
;;   "Displays MESSAGE (and TIME) via `notifications-notify'."
;;   (notifications-notify
;;    :title     (format "Alarm (%s)" time)
;;    :body      message
;;    :actions   '("snooze" "Snooze (5 mins)"
;;                 "snooze-for" "Snooze for ...")
;;    :on-action (lambda (_ action-key)
;;                 (pcase action-key
;;                   ("snooze" (alarm "5 mins" message))
;;                   ("snooze-for" (alarm (completing-read "Snooze alarm for: " '("1 mins" "5 mins" "10 mins")) message))))))
;; (add-hook 'alarm-hook 'alarm-notification)
;; (remove-hook 'alarm-hook 'alarm-notification)

(defun alarm-message (message time)
  "Displays MESSAGE (and TIME) via Emacs `message'."
  (message "Alarm %s (%s)" message time))

(defvar alarm-hook '(alarm-message)
  "Function(s) called when an alarm goes off.
These functions are passed MESSAGE and TIME as arguments.")

(defun alarm-action (message time)
  "Invokes function(s) in `alarm-hook' when alarm \"sounds\".
Each function is passed the MESSAGE and TIME as arguments."
  (run-hook-with-args 'alarm-hook message time))

(defun alarm-cancel (a)
  "Cancel the alarm A."
  (progn (cancel-timer (caddr a))
         (setq alarm-alist (delq a alarm-alist))
         (message "Cancelled alarm '%s' set for %s." (cadr a) (car a))))

(defun alarm-cancel-by-time (time)
  "Cancel the alarm clock set for TIME."
  (interactive "sTime: ")
  (let ((a (assoc time alarm-alist)))
    (if a (alarm-cancel a)
      (message "No alarm set for %s." time))))

(defun alarm-triggered (a)
  "Returns whether the alarm A has been triggered."
  (timer--triggered (caddr a)))

(defun alarm-seconds-till (a)
  "Returns the total number of seconds until the alarm A triggers."
  (floor (- (float-time (timer--time (caddr a)))
            (float-time (current-time)))))

(defun alarm-format-seconds (seconds)
  "Return SECONDS in a human readable format."
  (let ((format (cond
                 ((>= seconds (* 60 60)) "%hh %mm %ss")
                 ((>= seconds 60)        "%mm %ss")
                 (t                      "%ss"))))
    (format-seconds format seconds)))

(defun alarm-format-time (a)
  "Return formatted string of A's alarm time."
  (format-time-string "%T" (timer--time (caddr a))))

(defun alarm-kill (pos)
  "Kill Alarm under point, i.e. at POS."
  (interactive (list (1- (line-number-at-pos))))
  (when-let* ((a (nth pos alarm-alist)))
    (if (y-or-n-p (format "Are you sure you want to %s alarm '%s'?" (if (alarm-triggered a) "delete" "cancel") (cadr a)))
        (alarm-cancel a)
      (message "Alarm '%s' not %s." (cadr a) (if (alarm-triggered a) "deleted" "cancelled")))
    (tabulated-list-revert)))

(defun alarm-refresh ()
  "Refresh the table of alarms."
  (setq tabulated-list-format
        '[("Triggered" 10 t)
          ("Alarm"     20 t) ;; TODO: dynamically calculate width
          ("Time"      10 t)
          ("Time till" 10 t)
          ("Time set"  10 t)])
  (setq tabulated-list-use-header-line t)
  (let ((table-contents (mapcar
                         (lambda (a) `("" [,(if (alarm-triggered a) "✔" "✗") ;; triggered
                                           ,(cadr a) ;; name
                                           ,(alarm-format-time a) ;; time
                                           ,(if (alarm-triggered a) "--" (alarm-format-seconds (alarm-seconds-till a))) ;; time till
                                           ,(car a) ;; time set
                                           ]))
                         alarm-alist)))
    (setq tabulated-list-entries table-contents))
  (tabulated-list-init-header))

(defun alarm-get-buffer ()
  "Return the alarm list buffer, creating it if necessary."
  (let ((buffer (get-buffer-create "*Alarm List*")))
    (with-current-buffer buffer
      (alarm-mode)
      (tabulated-list-revert)
      (tabulated-list-print))
    buffer))

(defun alarm-list ()
  "View the list of alarms."
  (interactive)
  (switch-to-buffer (alarm-get-buffer)))

(defun alarm-next ()
  "Display the name and time until the next alarm."
  (interactive)
  (if-let* ((untriggered (seq-remove #'alarm-triggered alarm-alist))
            (a (car (seq-sort-by #'alarm-seconds-till #'< untriggered))))
      (message "Next alarm: %s in %s" (cadr a) (alarm-format-seconds (alarm-seconds-till a)))
    (message "No alarms set.")))

(defun alarm-time-suggestions ()
  "Return a list of suggested times for an alarm."
  (list "30 secs" "1 min" "2 mins" "5 mins" "10 mins"
        (format-time-string "%H:00" (time-add (current-time) (* 60 60)))
        (format-time-string "%H:00" (time-add (current-time) (* 2 60 60)))))

;;;###autoload
(defun alarm (time message)
  "Set an alarm, to occur at TIME with the MESSAGE.
The time format can be specified as an absolute or relative value,
e.g. \"11:30am\", \"5 mins\", \"1h\"."
  (interactive
   (list
    ;; TODO: use a more complete invocation of completing-read - in particular for history
    ;;   - (completing-read PROMPT COLLECTION &optional PREDICATE REQUIRE-MATCH INITIAL-INPUT HIST DEF INHERIT-INPUT-METHOD)
    (completing-read "Time: " (alarm-time-suggestions))
    (completing-read "Message: " '("Meeting" "Coffee" "Query"))))
  (let* ((time (replace-regexp-in-string "\\([0-9]\\)\\([hms]\\)$"
                                         (lambda (_)
                                           (format "%s %s"
                                                   (match-string 1 time)
                                                   (pcase (match-string 2 time)
                                                     ("s" "sec")
                                                     ("m" "min")
                                                     ("h" "hour"))))
                                         time))
         (alarm-timer (run-at-time time nil 'alarm-action message time))
         (a `(,time ,message ,alarm-timer)))
    (add-to-list 'alarm-alist a)
    (message "Alarm will go off in %s" (alarm-format-seconds (alarm-seconds-till a)))
    (alarm-get-buffer)))

(define-derived-mode alarm-mode tabulated-list-mode "Alarm List"
  "A major mode for viewing the list of alarms.

\\{alarm-mode-map}"
  (add-hook 'tabulated-list-revert-hook 'alarm-refresh nil t))

(define-key alarm-mode-map (kbd "k") 'alarm-kill)
(define-key alarm-mode-map (kbd "x") 'alarm-kill)
(define-key alarm-mode-map (kbd "a") 'alarm)

(provide 'alarm)

;;; alarm.el ends here
