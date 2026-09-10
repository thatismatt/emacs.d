;;; hot-buffers-consult --- consult-buffer with hot buffer groups on top -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; A `consult-buffer' source for the named groups defined by hot-buffers,
;; plus `hot-buffers-consult-buffer', a variant of `consult-buffer' that
;; lists those groups above the usual buffer/file/bookmark sources.
;; Selecting a group activates it via `hot-buffers-activate'.
;;
;; Usage:
;; (require 'hot-buffers-consult)
;; (hot-buffers-consult-buffer)      ; groups first, then the normal sources
;;
;; Narrow to just the groups with `h' followed by SPC.  To make this the
;; default everywhere instead of a separate command, push the source onto
;; `consult-buffer-sources':
;;
;; (add-to-list 'consult-buffer-sources 'hot-buffers-consult-source)

;;; Code:

(require 'consult)
(require 'hot-buffers)

(defvar hot-buffers-consult-history nil
  "History of hot buffer groups selected via `hot-buffers-consult-buffer'.")

(defun hot-buffers-consult--annotate (name)
  "Return the annotation for hot buffer group NAME: its layout and buffers."
  (let ((bg (alist-get name hot-buffers-groups nil nil #'equal)))
    (when bg
      (format "%s: %s"
              (or (hot-buffers-group-layout bg) 'columns)
              (hot-buffers--group-buffer-summary bg)))))

(defvar hot-buffers-consult--mru nil
  "Hot buffer group names in most-to-least-recently-activated order.
Updated by `hot-buffers-consult--touch', which is advised onto
`hot-buffers-activate'.")

(defun hot-buffers-consult--touch (name &rest _)
  "Move NAME to the front of `hot-buffers-consult--mru'."
  (setq hot-buffers-consult--mru (cons name (delete name hot-buffers-consult--mru))))

(advice-add 'hot-buffers-activate :after #'hot-buffers-consult--touch)

(defun hot-buffers-consult--forget (name &rest _)
  "Remove NAME from `hot-buffers-consult--mru'."
  (setq hot-buffers-consult--mru (delete name hot-buffers-consult--mru)))

(advice-add 'hot-buffers-delete :after #'hot-buffers-consult--forget)

(defun hot-buffers-consult--ordered-names ()
  "Return hot buffer group names in MRU order, active group (if any) last.
Activated groups come first, most to least recently activated, followed
by groups never activated, in `hot-buffers-groups' order.  Whichever group
is currently active is then forced to the very end, even if some other
group was activated more recently (e.g. its buffers were visited directly
rather than through `hot-buffers-activate'), since there's no point
offering to jump to the group you're already in."
  (let* ((names (mapcar #'car hot-buffers-groups))
         (touched (seq-filter (lambda (n) (member n names)) hot-buffers-consult--mru))
         (ordered (append touched (seq-difference names touched)))
         (active (hot-buffers--active-name)))
    (if (member active ordered)
        (append (delete active ordered) (list active))
      ordered)))

(defvar hot-buffers-consult-source nil
  "Hot buffer group source for `consult-buffer'.
Selecting a candidate activates that group via `hot-buffers-activate'.
Candidates are MRU ordered (see `hot-buffers-consult--ordered-names'), so
the currently active group, if any, is always last.")

;; Plain `setq' rather than folding this plist into the `defvar' above, so
;; that reloading this file (e.g. via `eval-buffer') always picks up changes
;; to the plist -- a `defvar' is a no-op once the variable is already bound,
;; which would otherwise leave a stale plist (e.g. an old :items function)
;; in place until Emacs is restarted.
(setq hot-buffers-consult-source
      `( :name     "Hot Buffer Group"
         :narrow   ?h
         :category hot-buffers-group
         ;; :face     consult-bookmark
         :history  hot-buffers-consult-history
         :annotate ,#'hot-buffers-consult--annotate
         ;; no :state -- previewing would have to arrange (and then undo) a
         ;; whole window layout, and `hot-buffers-activate' can prompt to
         ;; recover killed buffers, which is not something to trigger just
         ;; by moving point
         :action   ,#'hot-buffers-activate
         :enabled  ,(lambda () (and hot-buffers-groups t))
         :items    ,#'hot-buffers-consult--ordered-names))

;;;###autoload
(defun hot-buffers-consult-buffer ()
  "Variant of `consult-buffer' listing hot buffer groups first.
Groups come from `hot-buffers-consult-source'; everything below them is
whatever `consult-buffer-sources' normally provides."
  (interactive)
  (consult-buffer (cons 'hot-buffers-consult-source consult-buffer-sources)))

(when nil

  (makunbound 'hot-buffers-consult-source)
  (global-set-key (kbd "S-<down>") 'hot-buffers-consult-buffer)

  )

(provide 'hot-buffers-consult)

;;; hot-buffers-consult.el ends here
