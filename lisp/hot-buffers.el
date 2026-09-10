;;; hot-buffers --- window management via sets of "hot" buffers -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Define named groups of "hot" buffers, then arrange them into a window
;; layout (columns, rows, a grid, ...) with a single command, and toggle
;; back to whatever window configuration was active before.
;;
;; A group remembers its buffers, which one last had focus, and which
;; layout to use, so re-activating it later restores the same picture.
;; Buffers that have been killed since are pruned automatically.
;;
;; Usage:
;; (hot-buffers-create "work")       ; interactively pick buffers for a group
;; (hot-buffers-activate "work")     ; arrange them per the group's layout
;; (hot-buffers-toggle)              ; jump back and forth
;; (hot-buffers-list)                ; view all groups in a tabulated list
;;
;; (hot-buffers-save "work" (list "~/project/notes.org" "~/project/todo.org"))
;;                                   ; define a group programmatically by
;;                                   ; filename, e.g. in `init.el' at startup
;;                                   ; files are opened lazily on activation
;;
;; See `hot-buffers-keymap' for the full set of commands, meant to be
;; bound to a prefix key, e.g. (matt-define-key "j" hot-buffers-keymap).

;;; Code:

(require 'cl-lib)
(require 'project)

(defgroup hot-buffers nil
  "Arrange and toggle named groups of \"hot\" buffers."
  :prefix "hot-buffers-"
  :group 'convenience)

(cl-defstruct hot-buffers-group
  "A named arrangement of \"hot\" buffers.
BUFFERS is a list of `hot-buffers-buffer' entries.  LAST-FOCUSED holds
a buffer object, not a name, so a killed buffer is detected via
`buffer-live-p' instead of being silently re-created under its old
name.  LAYOUT is a key into `hot-buffers-layouts'."
  (buffers nil)
  (last-focused nil)
  (layout 'columns))

(cl-defstruct hot-buffers-buffer
  "One buffer entry in a `hot-buffers-group'.
BUFFER may be nil if this entry has never been opened (e.g. it was
defined by filename only, see `hot-buffers-save') or has been killed
and declined for recovery.  FILE, when non-nil, allows recovering or
lazily opening BUFFER via `find-file-noselect'."
  (buffer nil)
  (file nil))

(defvar hot-buffers-groups nil
  "Alist of (NAME . `hot-buffers-group') hot buffer groups.")

(defvar hot-buffers-stash nil
  "Window configuration to restore via `hot-buffers-back'.
Captured by `hot-buffers-activate' only when no hot buffer group is
already active, so switching directly between groups doesn't
overwrite it with an in-between hot-buffers layout.")

(defun hot-buffers--group (name)
  "Return the `hot-buffers-group' for NAME, creating it if necessary."
  (when (string-empty-p (string-trim name))
    (user-error "Hot buffer group name cannot be blank"))
  (or (alist-get name hot-buffers-groups nil nil #'equal)
      (let ((group (make-hot-buffers-group)))
        (push (cons name group) hot-buffers-groups)
        group)))

(defun hot-buffers--grid-row-counts (n)
  "Return per-row buffer counts for a near-square grid of N buffers.
Earlier rows are filled first; the last row gets any remainder."
  (let* ((cols (ceiling (sqrt n)))
         (rows (ceiling n cols))
         (remaining n)
         counts)
    (dotimes (_ rows)
      (let ((count (min cols remaining)))
        (push count counts)
        (setq remaining (- remaining count))))
    (nreverse counts)))

(defun hot-buffers-layout-columns (buffers)
  "Arrange BUFFERS left-to-right in a single row via `split-window-right'.
Assumes the selected window is the only window in the frame."
  (switch-to-buffer (car buffers))
  (dolist (buffer (cdr buffers))
    (select-window (split-window-right))
    (switch-to-buffer buffer)))

(defun hot-buffers-layout-rows (buffers)
  "Arrange BUFFERS top-to-bottom in a single column via `split-window-below'.
Assumes the selected window is the only window in the frame."
  (switch-to-buffer (car buffers))
  (dolist (buffer (cdr buffers))
    (select-window (split-window-below))
    (switch-to-buffer buffer)))

(defun hot-buffers-layout-split-columns (buffers)
  "Arrange BUFFERS with the first on its own row and the rest as columns below.
Assumes the selected window is the only window in the frame."
  (switch-to-buffer (car buffers))
  (when (cdr buffers)
    (select-window (split-window-below))
    (hot-buffers-layout-columns (cdr buffers))))

(defun hot-buffers-layout-split-rows (buffers)
  "Arrange BUFFERS with the first on its own column and the rest as rows beside it.
Assumes the selected window is the only window in the frame."
  (switch-to-buffer (car buffers))
  (when (cdr buffers)
    (select-window (split-window-right))
    (hot-buffers-layout-rows (cdr buffers))))

(defun hot-buffers-layout-grid (buffers)
  "Arrange BUFFERS in a near-square grid of rows and columns.
Rows are created via `split-window-below'; each row's buffers are
then laid out left-to-right within it via `split-window-right'.
Assumes the selected window is the only window in the frame."
  (let* ((row-counts (hot-buffers--grid-row-counts (length buffers)))
         (row-windows (list (selected-window)))
         (remaining buffers))
    (dotimes (_ (1- (length row-counts)))
      (select-window (split-window-below))
      (push (selected-window) row-windows))
    (setq row-windows (nreverse row-windows))
    (dolist (count row-counts)
      (select-window (pop row-windows))
      (hot-buffers-layout-columns (seq-take remaining count))
      (setq remaining (seq-drop remaining count)))))

(defun hot-buffers--swap (buffers pos1 pos2)
  "Return a copy of list BUFFERS with the elements at POS1 and POS2 swapped."
  (let* ((vec (vconcat buffers))
         (tmp (aref vec pos1)))
    (aset vec pos1 (aref vec pos2))
    (aset vec pos2 tmp)
    (append vec nil)))

(defun hot-buffers--visible-buffers ()
  "Return the live, non-hidden buffers visible in the selected frame's windows."
  (delete-dups
   (seq-remove (lambda (b) (string-prefix-p " " (buffer-name b)))
               ;; 'never excludes the minibuffer window
               (mapcar #'window-buffer (window-list nil 'never)))))

(defun hot-buffers-group-active-p (name)
  "Return t if every currently visible buffer belongs to hot buffer group NAME."
  (let ((visible (hot-buffers--visible-buffers))
        (buffers (mapcar #'hot-buffers-buffer-buffer (hot-buffers-group-buffers (hot-buffers--group name)))))
    (and visible (seq-every-p (lambda (b) (memq b buffers)) visible))))

(defun hot-buffers--active-name ()
  "Return the name of the hot buffer group currently active, or nil.
When several groups qualify (their buffers are all a superset of what's
currently visible -- e.g. because they share buffers), the smallest such
group is preferred, since it's the more specific match."
  (let (best)
    (dolist (group hot-buffers-groups)
      (when (hot-buffers-group-active-p (car group))
        (let ((buffers (hot-buffers-group-buffers (cdr group))))
          (when (or (not best) (< (length buffers) (length (hot-buffers-group-buffers (cdr best)))))
            (setq best group)))))
    (car best)))

(defun hot-buffers--read-name ()
  "Prompt for an existing hot buffer group."
  (completing-read "Hot buffer group: " (mapcar #'car hot-buffers-groups) nil t))

(defun hot-buffers--guess-name ()
  "Return active group guess or prompt for an existing hot buffer group, prefix arg to force prompting."
  (let ((active (hot-buffers--active-name)))
    (if (or current-prefix-arg (not active))
        (hot-buffers--read-name)
      active)))

(defvar hot-buffers-layouts
  '((columns       . hot-buffers-layout-columns)
    (rows          . hot-buffers-layout-rows)
    (split-columns . hot-buffers-layout-split-columns)
    (split-rows    . hot-buffers-layout-split-rows)
    (grid          . hot-buffers-layout-grid))
  "Alist of (LAYOUT-NAME . FUNCTION) usable as a group's :layout.
Each FUNCTION takes a list of live buffers and arranges them into
that many windows, starting from a single selected window.")

(defun hot-buffers--make-buffer-entry (buffer-or-file)
  "Return a `hot-buffers-buffer' wrapping BUFFER-OR-FILE.
BUFFER-OR-FILE may be a live buffer, or a filename string that is not
visited until the group is activated (see `hot-buffers--resolve-buffer')."
  (if (bufferp buffer-or-file)
      (make-hot-buffers-buffer :buffer buffer-or-file :file (buffer-file-name buffer-or-file))
    (make-hot-buffers-buffer :buffer nil :file (expand-file-name buffer-or-file))))

(defun hot-buffers-save (name buffers)
  "Set hot buffer group NAME's buffers to BUFFERS, focusing the first.
Each element of BUFFERS may be a live buffer or a filename string; see
`hot-buffers--make-buffer-entry'."
  (let* ((bg (hot-buffers--group name))
         (entries (mapcar #'hot-buffers--make-buffer-entry buffers)))
    (setf (hot-buffers-group-buffers bg) entries)
    (setf (hot-buffers-group-last-focused bg) (and entries (hot-buffers-buffer-buffer (car entries))))))

(defun hot-buffers-new-name-suggestions ()
  "Return suggested names for a new hot buffer group."
  (let* ((project (project-current))
         (project-name (when project
                         (file-name-nondirectory
                          (directory-file-name (project-root project)))))
         (dir-name (file-name-nondirectory
                    (directory-file-name default-directory)))
         (file-names (delq nil
                           (mapcar (lambda (b)
                                     (when-let* ((file (buffer-file-name b)))
                                       (file-name-base file)))
                                   (hot-buffers--visible-buffers)))))
    (delete-dups (delq nil (append (list project-name dir-name) file-names)))))

(defun hot-buffers-create (name)
  "Define hot buffer group NAME from currently open buffers.
If confirmed, use the buffers currently visible in the selected
frame's windows as-is, skipping manual selection.  Otherwise,
selection stops as soon as an empty name is entered.  Either way,
hidden buffers (whose names start with a space) are excluded, and
the chosen buffers end up arranged left-to-right in the order
selected."
  (interactive
   (list
    (completing-read "Hot buffer group name: " (hot-buffers-new-name-suggestions))))
  (let* ((buffers (if (y-or-n-p "Use currently visible buffers? ")
                      (hot-buffers--visible-buffers)
                    (let* ((stop "[stop]")
                           (candidates (cons stop (seq-remove (lambda (b) (string-prefix-p " " b))
                                                              (mapcar #'buffer-name (buffer-list)))))
                           (selected nil)
                           (b nil))
                      (while (progn (setq b (completing-read (format "Hot buffer (%s when done): " stop) candidates nil t nil nil stop))
                                    (not (equal b stop)))
                        (push (get-buffer b) selected)
                        (setq candidates (delete b candidates)))
                      (nreverse selected)))))
    (hot-buffers-save name buffers)))

(defun hot-buffers-set-layout (name layout)
  "Set hot buffer group NAME to use LAYOUT.
LAYOUT is a key into `hot-buffers-layouts'."
  (interactive
   (let ((name (hot-buffers--guess-name)))
     (list name (intern (completing-read "Layout: " (mapcar #'car hot-buffers-layouts) nil t)))))
  (setf (hot-buffers-group-layout (hot-buffers--group name)) layout))

(defun hot-buffers--resolve-buffer (entry)
  "Return a live buffer for ENTRY, opening or recovering it if necessary.
If ENTRY has never been opened (its buffer is nil, e.g. it was defined
by filename via `hot-buffers-save'), silently open its file.  If its
buffer has since been killed, ask before recovering it from its file.
Either way ENTRY is updated in place.  Returns nil, so the caller can
drop ENTRY, if there is no live buffer and nothing to recover from."
  (let ((buffer (hot-buffers-buffer-buffer entry))
        (file (hot-buffers-buffer-file entry)))
    (cond
     ((buffer-live-p buffer) buffer)
     ((and (null buffer) file)
      (setf (hot-buffers-buffer-buffer entry) (find-file-noselect file)))
     ((and file (y-or-n-p (format "Recover %s? " file)))
      (setf (hot-buffers-buffer-buffer entry) (find-file-noselect file))))))

(defun hot-buffers-activate (name)
  "Activate the hot buffer group NAME using its configured layout.
Selects whichever buffer had focus last time (defaulting to the
first).  Buffers that have since been killed are recovered from file
if possible (see `hot-buffers--resolve-buffer'), or otherwise pruned
from the group."
  (interactive (list (hot-buffers--read-name)))
  (let* ((bg       (hot-buffers--group name))
         (all      (hot-buffers-group-buffers bg))
         (resolved (mapcar (lambda (e) (cons e (hot-buffers--resolve-buffer e))) all))
         (kept     (mapcar #'car (seq-filter #'cdr resolved)))
         (buffers  (delq nil (mapcar #'cdr resolved)))
         (layout   (or (hot-buffers-group-layout bg) 'columns)))
    (when (< (length kept) (length all))
      (message "hot-buffers: dropping %d buffer(s) from group %s"
               (- (length all) (length kept)) name)
      (setf (hot-buffers-group-buffers bg) kept)
      (unless (buffer-live-p (hot-buffers-group-last-focused bg))
        (setf (hot-buffers-group-last-focused bg) (car buffers))))
    (unless buffers
      (user-error "No live buffers left in hot buffer group %s" name))
    (unless (hot-buffers--active-name)
      (setq hot-buffers-stash (current-window-configuration)))
    (delete-other-windows)
    (funcall (or (alist-get layout hot-buffers-layouts)
                 (user-error "Unknown hot-buffers layout: %s" layout))
             buffers)
    (balance-windows)
    (when-let ((last-focused (hot-buffers-group-last-focused bg))
               (window (and (buffer-live-p last-focused)
                            (get-buffer-window last-focused))))
      (select-window window))))

(defun hot-buffers--refresh-or-prompt (name was-active)
  "Reflect a change just made to hot buffer group NAME's display.
WAS-ACTIVE should be whether NAME was active before the change (this
can no longer be determined afterwards, since a change to NAME's
buffers invalidates the very check used to detect it).  If WAS-ACTIVE,
re-activate NAME immediately to show the change, or restore the prior
window configuration if it has no buffers left (bypassing
`hot-buffers-back', which would fail its own now-stale active check).
Otherwise, ask before activating NAME, and only if it actually has
buffers."
  (cond
   (was-active
    (if (hot-buffers-group-buffers (hot-buffers--group name))
        (hot-buffers-activate name)
      (when hot-buffers-stash
        (set-window-configuration hot-buffers-stash))))
   ((and (hot-buffers-group-buffers (hot-buffers--group name))
         (y-or-n-p (format "Activate hot buffer group %s now? " name)))
    (hot-buffers-activate name))))

(defun hot-buffers-apply-layout (name layout)
  "Set hot buffer group NAME's layout to LAYOUT and apply.
See `hot-buffers-set-layout' for details.  Activates NAME immediately
if it's already active, otherwise asks first."
  (interactive
   (list (hot-buffers--guess-name)
         (intern (completing-read "Layout: " (mapcar #'car hot-buffers-layouts) nil t))))
  (let ((was-active (equal name (hot-buffers--active-name))))
    (hot-buffers-set-layout name layout)
    (hot-buffers--refresh-or-prompt name was-active)))

(defun hot-buffers-cycle-layout ()
  "Switch the active hot buffer group to its next layout.
Cycles through `hot-buffers-layouts' in order, wrapping around."
  (interactive)
  (let* ((name    (or (hot-buffers--active-name)
                      (user-error "No hot buffer group is currently active")))
         (bg      (hot-buffers--group name))
         (layouts (mapcar #'car hot-buffers-layouts))
         (pos     (or (seq-position layouts (hot-buffers-group-layout bg)) -1))
         (next    (nth (mod (1+ pos) (length layouts)) layouts)))
    (setf (hot-buffers-group-layout bg) next)
    (hot-buffers-activate name)
    (message "Hot buffer layout now %s" next)))

(defun hot-buffers-back ()
  "Close the active hot buffer group's layout, remembering its last-focused buffer."
  (interactive)
  (let ((name (hot-buffers--active-name)))
    (unless name
      (user-error "No hot buffer group is currently active"))
    (setf (hot-buffers-group-last-focused (hot-buffers--group name)) (current-buffer))
    (when hot-buffers-stash
      (set-window-configuration hot-buffers-stash))))

(defun hot-buffers-toggle ()
  "Toggle hot buffer group NAME between its layout and the prior configuration."
  (interactive)
  (if (hot-buffers--active-name)
      (hot-buffers-back)
    (hot-buffers-activate (hot-buffers--read-name))))

(defun hot-buffers--move (delta)
  "Move the current buffer DELTA positions within the active hot buffer group.
DELTA is -1 to move it earlier or 1 to move it later in the group's
buffer list.  The group is re-activated afterwards so the new order
is reflected immediately."
  (let ((name (hot-buffers--active-name)))
    (unless name
      (user-error "No hot buffer group is currently active"))
    (let* ((bg (hot-buffers--group name))
           (buffers (hot-buffers-group-buffers bg))
           (pos (seq-position buffers (current-buffer)
                              (lambda (entry buf) (eq (hot-buffers-buffer-buffer entry) buf))))
           (target (+ pos delta)))
      (unless (<= 0 target (1- (length buffers)))
        (user-error "Already at the %s of group: %s"
                    (if (< delta 0) "top" "bottom") name))
      (setf (hot-buffers-group-buffers bg) (hot-buffers--swap buffers pos target))
      ;; keep focus on the moved buffer so repeated moves stay on it,
      ;; rather than falling back to whatever was last focused before
      (setf (hot-buffers-group-last-focused bg) (current-buffer))
      (hot-buffers-activate name))))

(defun hot-buffers-move-up ()
  "Move the current buffer earlier in the active hot buffer group's list."
  (interactive)
  (hot-buffers--move -1))

(defun hot-buffers-move-down ()
  "Move the current buffer later in the active hot buffer group's list."
  (interactive)
  (hot-buffers--move 1))

(defun hot-buffers-other-window-backward ()
  "Like `other-window', but cycles to the previous window instead of the next."
  (interactive)
  (other-window -1))

(defun hot-buffers-move-mode ()
  "Interactively move the current buffer within the active hot buffer group.
While active: `i'/<up> and `k'/<down> repeat `hot-buffers-move-up' and
`hot-buffers-move-down'; `o' calls `other-window'; `u' calls
`hot-buffers-other-window-backward'; `l' repeats
`hot-buffers-cycle-layout'.  Any other key exits."
  (interactive)
  (unless (hot-buffers--active-name)
    (user-error "No hot buffer group is currently active"))
  (let* ((map       (make-sparse-keymap))
         (exit-fun  (set-transient-map map t (lambda () (hl-line-mode -1)) "Move hot buffer %k"))
         (exit-mode (lambda () (interactive) (funcall exit-fun))))
    (define-key map "i" #'hot-buffers-move-up)
    (define-key map [up] #'hot-buffers-move-up)
    (define-key map "k" #'hot-buffers-move-down)
    (define-key map [down] #'hot-buffers-move-down)
    (define-key map "o" #'other-window)
    (define-key map "u" #'hot-buffers-other-window-backward)
    (define-key map "l" #'hot-buffers-cycle-layout)
    (define-key map "q" exit-mode)
    (define-key map [return] exit-mode)))

(defun hot-buffers-create-and-activate (name)
  "Create hot buffer group NAME and then activate it."
  (interactive "sHot buffer group name: ")
  (hot-buffers-create name)
  (hot-buffers-activate name))

(defun hot-buffers-delete (name)
  "Delete hot buffer group NAME."
  (interactive
   (progn
     (unless hot-buffers-groups (user-error "No hot buffer groups to delete"))
     (list (hot-buffers--read-name))))
  (setq hot-buffers-groups (assoc-delete-all name hot-buffers-groups #'equal)))

(defun hot-buffers-add-buffer (name buffer)
  "Add BUFFER to hot buffer group NAME.
Activates NAME immediately if it's already active, otherwise asks first."
  (interactive
   (list (hot-buffers--guess-name)
         (get-buffer (read-buffer "Add buffer: " (current-buffer) t))))
  (let* ((bg (hot-buffers--group name))
         (buffers (hot-buffers-group-buffers bg))
         (was-active (equal name (hot-buffers--active-name))))
    (when (memq buffer (mapcar #'hot-buffers-buffer-buffer buffers))
      (user-error "%s is already in hot buffer group %s" (buffer-name buffer) name))
    (setf (hot-buffers-group-buffers bg) (append buffers (list (hot-buffers--make-buffer-entry buffer))))
    (hot-buffers--refresh-or-prompt name was-active)))

(defun hot-buffers-remove-buffer (name buffer)
  "Remove BUFFER from hot buffer group NAME.
Activates NAME immediately if it's already active, otherwise asks first."
  (interactive
   (let* ((name (hot-buffers--guess-name))
          (buffers (delq nil (mapcar #'hot-buffers-buffer-buffer (hot-buffers-group-buffers (hot-buffers--group name))))))
     (unless buffers
       (user-error "Hot buffer group %s has no buffers to remove" name))
     (list name (get-buffer (completing-read "Remove buffer: " (mapcar #'buffer-name buffers) nil t nil nil (buffer-name (current-buffer)))))))
  (let* ((bg (hot-buffers--group name))
         (was-active (equal name (hot-buffers--active-name))))
    (setf (hot-buffers-group-buffers bg)
          (seq-remove (lambda (entry) (eq (hot-buffers-buffer-buffer entry) buffer))
                      (hot-buffers-group-buffers bg)))
    (when (eq (hot-buffers-group-last-focused bg) buffer)
      (setf (hot-buffers-group-last-focused bg)
            (let ((first (car (hot-buffers-group-buffers bg))))
              (and first (hot-buffers-buffer-buffer first)))))
    (hot-buffers--refresh-or-prompt name was-active)))

(defun hot-buffers--group-buffer-summary (bg)
  "Return a string summarizing the live buffers in hot buffer group BG."
  (mapconcat #'buffer-name
             (delq nil (mapcar #'hot-buffers-buffer-buffer (hot-buffers-group-buffers bg)))
             ", "))

(defun hot-buffers-list-refresh ()
  "Refresh the table of hot buffer groups."
  (setq tabulated-list-format
        '[("Active"  7  t)
          ("Name"    20 t)
          ("Layout"  14 t)
          ("Buffers" 0  t)])
  (setq tabulated-list-use-header-line t)
  (let ((active (hot-buffers--active-name)))
    (setq tabulated-list-entries
          (mapcar (lambda (g)
                    (let ((name (car g))
                          (bg (cdr g)))
                      (list name
                            (vector (if (equal name active) "✔" "✗")
                                    name
                                    (symbol-name (or (hot-buffers-group-layout bg) 'columns))
                                    (hot-buffers--group-buffer-summary bg)))))
                  hot-buffers-groups)))
  (tabulated-list-init-header))

(defun hot-buffers-get-buffer ()
  "Return the hot buffer group list buffer, creating it if necessary."
  (let ((buffer (get-buffer-create "*Hot Buffer Groups*")))
    (with-current-buffer buffer
      (hot-buffers-list-mode)
      (tabulated-list-revert)
      (tabulated-list-print))
    buffer))

(defun hot-buffers-list ()
  "View the list of hot buffer groups."
  (interactive)
  (switch-to-buffer (hot-buffers-get-buffer)))

(defun hot-buffers-list-activate ()
  "Activate the hot buffer group under point."
  (interactive)
  (if-let* ((name (tabulated-list-get-id)))
      (hot-buffers-activate name)
    (user-error "No hot buffer group at point")))

(defun hot-buffers-list-delete ()
  "Delete the hot buffer group under point, after confirmation."
  (interactive)
  (if-let* ((name (tabulated-list-get-id)))
      (when (y-or-n-p (format "Are you sure you want to delete hot buffer group '%s'? " name))
        (hot-buffers-delete name)
        (tabulated-list-revert))
    (user-error "No hot buffer group at point")))

(define-derived-mode hot-buffers-list-mode tabulated-list-mode "Hot Buffer Groups"
  "A major mode for viewing the list of hot buffer groups.

\\{hot-buffers-list-mode-map}"
  (add-hook 'tabulated-list-revert-hook 'hot-buffers-list-refresh nil t))

(define-key hot-buffers-list-mode-map (kbd "j") 'hot-buffers-list-activate)
(define-key hot-buffers-list-mode-map (kbd "RET") 'hot-buffers-list-activate)
(define-key hot-buffers-list-mode-map (kbd "k") 'hot-buffers-list-delete)
(define-key hot-buffers-list-mode-map (kbd "x") 'hot-buffers-list-delete)

(defvar hot-buffers-keymap (make-sparse-keymap)
  "Keymap of hot-buffers commands, meant to be bound to a prefix key.")

;; `setcdr' mutates the keymap in place rather than replacing the variable's
;; value, so re-evaluating this file (or the buffer) picks up added, removed
;; or rebound keys even after `hot-buffers-keymap' has already been bound to
;; a prefix key elsewhere -- a plain `defvar-keymap' only takes effect once,
;; since it expands to a `defvar' and is therefore a no-op on reload.
(setcdr hot-buffers-keymap
        (cdr (define-keymap
               "n" #'hot-buffers-create-and-activate    ;; "new"
               "N" #'hot-buffers-create                 ;; "new", without arranging
               "j" #'hot-buffers-activate               ;; "jump"
               "g" #'hot-buffers-list                   ;; "groups"
               "t" #'hot-buffers-toggle                 ;; "toggle"
               "q" #'hot-buffers-back                   ;; "quit"
               "l" #'hot-buffers-apply-layout           ;; "layout"
               "L" #'hot-buffers-set-layout             ;; "layout", without arranging
               "C-k" #'hot-buffers-delete               ;; "kill"
               "a" #'hot-buffers-add-buffer             ;; "add"
               "r" #'hot-buffers-remove-buffer          ;; "remove"
               "m" #'hot-buffers-move-mode              ;; "move"
               "i" #'hot-buffers-move-up
               "k" #'hot-buffers-move-down
               "<up>" #'hot-buffers-move-up
               "<down>" #'hot-buffers-move-down)))

(provide 'hot-buffers)

;;; hot-buffers.el ends here
