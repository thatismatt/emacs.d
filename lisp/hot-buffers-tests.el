;;; hot-buffers-tests --- hot-buffers tests  -*- lexical-binding: t -*-

;;; Commentary:
;; Run via:
;;  emacs -batch -L lisp \
;;        -l lisp/hot-buffers.el \
;;        -l lisp/hot-buffers-tests.el \
;;        -f ert-run-tests-batch-and-exit

;;; Code:

(require 'hot-buffers)
(require 'cl-lib)
(require 'ert)

(defmacro hot-buffers-tests--with-sandbox (&rest body)
  "Run BODY with fresh, isolated hot-buffers state and window configuration.
`hot-buffers-groups' and `hot-buffers-stash' are dynamically rebound so
BODY cannot affect real state, and the window configuration is restored
afterwards regardless of errors in BODY."
  (declare (indent 0))
  `(let ((hot-buffers-groups nil)
         (hot-buffers-stash nil)
         (saved-wc (current-window-configuration)))
     (unwind-protect
         (progn ,@body)
       (set-window-configuration saved-wc))))

(defmacro hot-buffers-tests--with-buffers (vars &rest body)
  "Bind each symbol in VARS to a fresh temp buffer for BODY, killing them after."
  (declare (indent 1))
  `(let ,(mapcar (lambda (v) `(,v (generate-new-buffer ,(symbol-name v)))) vars)
     (unwind-protect (progn ,@body)
       ,@(mapcar (lambda (v) `(when (buffer-live-p ,v) (kill-buffer ,v))) vars))))

(defun hot-buffers-tests--group-buffer-names (name)
  "Return the live buffer names of hot buffer group NAME's entries, in order."
  (mapcar (lambda (e) (buffer-name (hot-buffers-buffer-buffer e)))
          (hot-buffers-group-buffers (hot-buffers--group name))))

;;; hot-buffers--group

(ert-deftest hot-buffers-test-group-creates-and-reuses ()
  (hot-buffers-tests--with-sandbox
    (should (hot-buffers-group-p (hot-buffers--group "g")))
    (should (eq (hot-buffers--group "g") (hot-buffers--group "g")))))

(ert-deftest hot-buffers-test-group-blank-name-errors ()
  (hot-buffers-tests--with-sandbox
    (should-error (hot-buffers--group "") :type 'user-error)
    (should-error (hot-buffers--group "  ") :type 'user-error)))

;;; hot-buffers-save / hot-buffers--make-buffer-entry

(ert-deftest hot-buffers-test-save-wraps-buffers-and-filenames ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1)
      (let* ((file (expand-file-name "some-file.txt"))
             (_ (hot-buffers-save "g" (list b1 file)))
             (entries (hot-buffers-group-buffers (hot-buffers--group "g"))))
        (should (= 2 (length entries)))
        (should (eq b1 (hot-buffers-buffer-buffer (nth 0 entries))))
        (should (null (hot-buffers-buffer-file (nth 0 entries))))
        (should (null (hot-buffers-buffer-buffer (nth 1 entries))))
        (should (equal file (hot-buffers-buffer-file (nth 1 entries))))
        (should (eq b1 (hot-buffers-group-last-focused (hot-buffers--group "g"))))))))

;;; hot-buffers-activate

(ert-deftest hot-buffers-test-activate-arranges-and-selects-last-focused ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2)
      (hot-buffers-save "g" (list b1 b2))
      (setf (hot-buffers-group-last-focused (hot-buffers--group "g")) b2)
      (hot-buffers-activate "g")
      (should (equal "g" (hot-buffers--active-name)))
      (should (eq (current-buffer) b2)))))

(ert-deftest hot-buffers-test-activate-errors-when-empty ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers--group "g")
    (should-error (hot-buffers-activate "g") :type 'user-error)))

(ert-deftest hot-buffers-test-activate-prunes-killed-buffer-without-file ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2)
      (hot-buffers-save "g" (list b1 b2))
      (kill-buffer b2)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "should not prompt"))))
        (hot-buffers-activate "g"))
      (should (equal (list "b1") (hot-buffers-tests--group-buffer-names "g"))))))

(ert-deftest hot-buffers-test-activate-recovers-killed-buffer-with-file ()
  (hot-buffers-tests--with-sandbox
    (let* ((file (make-temp-file "hot-buffers-test"))
           (buf (find-file-noselect file)))
      (unwind-protect
          (progn
            (hot-buffers-save "g" (list buf))
            (kill-buffer buf)
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
              (hot-buffers-activate "g"))
            (should (equal (list file)
                            (mapcar (lambda (e) (buffer-file-name (hot-buffers-buffer-buffer e)))
                                    (hot-buffers-group-buffers (hot-buffers--group "g"))))))
        (let ((recovered (get-file-buffer file)))
          (when recovered (kill-buffer recovered)))
        (delete-file file)))))

(ert-deftest hot-buffers-test-activate-declines-recovery-drops-entry ()
  (hot-buffers-tests--with-sandbox
    (let* ((file (make-temp-file "hot-buffers-test"))
           (buf (find-file-noselect file)))
      (unwind-protect
          (progn
            (hot-buffers-save "g" (list buf))
            (kill-buffer buf)
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
              (should-error (hot-buffers-activate "g") :type 'user-error))
            (should (null (hot-buffers-group-buffers (hot-buffers--group "g")))))
        (delete-file file)))))

(ert-deftest hot-buffers-test-activate-opens-never-opened-filename-silently ()
  (hot-buffers-tests--with-sandbox
    (let ((file (make-temp-file "hot-buffers-test")))
      (unwind-protect
          (progn
            (hot-buffers-save "g" (list file))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "should not prompt"))))
              (hot-buffers-activate "g"))
            (should (equal "g" (hot-buffers--active-name))))
        (let ((opened (get-file-buffer file)))
          (when opened (kill-buffer opened)))
        (delete-file file)))))

;;; hot-buffers-group-active-p / hot-buffers--active-name

(ert-deftest hot-buffers-test-active-name-prefers-tightest-match-for-shared-buffers ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2)
      (hot-buffers-save "big" (list b1 b2))
      (hot-buffers-save "small" (list b1))
      (delete-other-windows)
      (switch-to-buffer b1)
      (should (equal "small" (hot-buffers--active-name)))
      (select-window (split-window-right))
      (switch-to-buffer b2)
      (should (equal "big" (hot-buffers--active-name))))))

;;; layouts

(ert-deftest hot-buffers-test-set-layout-and-cycle-layout ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2)
      (hot-buffers-save "g" (list b1 b2))
      (hot-buffers-set-layout "g" 'rows)
      (should (eq 'rows (hot-buffers-group-layout (hot-buffers--group "g"))))
      (hot-buffers-activate "g")
      (hot-buffers-cycle-layout)
      (should (eq 'split-columns (hot-buffers-group-layout (hot-buffers--group "g"))))
      (hot-buffers-cycle-layout)
      (should (eq 'split-rows (hot-buffers-group-layout (hot-buffers--group "g")))))))

(ert-deftest hot-buffers-test-cycle-layout-errors-when-inactive ()
  (hot-buffers-tests--with-sandbox
    (should-error (hot-buffers-cycle-layout) :type 'user-error)))

(ert-deftest hot-buffers-test-apply-layout-refreshes-active-without-prompt ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2)
      (hot-buffers-save "g" (list b1 b2))
      (hot-buffers-activate "g")
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "should not prompt"))))
        (hot-buffers-apply-layout "g" 'rows))
      (should (eq 'rows (hot-buffers-group-layout (hot-buffers--group "g")))))))

(ert-deftest hot-buffers-test-apply-layout-prompts-for-inactive ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2)
      (hot-buffers-save "g" (list b1 b2))
      (let ((prompted nil))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (setq prompted t) nil)))
          (hot-buffers-apply-layout "g" 'rows))
        (should prompted)))))

;;; hot-buffers-back / hot-buffers-toggle

(ert-deftest hot-buffers-test-back-and-toggle ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2)
      (hot-buffers-save "g" (list b1 b2))
      (hot-buffers-activate "g")
      (should (hot-buffers--active-name))
      (hot-buffers-back)
      (should (null (hot-buffers--active-name)))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "g")))
        (hot-buffers-toggle))
      (should (equal "g" (hot-buffers--active-name)))
      (hot-buffers-toggle)
      (should (null (hot-buffers--active-name))))))

(ert-deftest hot-buffers-test-back-errors-when-inactive ()
  (hot-buffers-tests--with-sandbox
    (should-error (hot-buffers-back) :type 'user-error)))

;;; move

(ert-deftest hot-buffers-test-move-up-down-and-boundaries ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2 b3)
      (hot-buffers-save "g" (list b1 b2 b3))
      (hot-buffers-activate "g")
      (select-window (get-buffer-window b2))
      (hot-buffers-move-up)
      (should (equal (list "b2" "b1" "b3") (hot-buffers-tests--group-buffer-names "g")))
      (should-error (hot-buffers-move-up) :type 'user-error)
      (hot-buffers-move-down)
      (hot-buffers-move-down)
      (should (equal (list "b1" "b3" "b2") (hot-buffers-tests--group-buffer-names "g")))
      (should-error (hot-buffers-move-down) :type 'user-error))))

(ert-deftest hot-buffers-test-move-keeps-focus-on-moved-buffer ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2)
      (hot-buffers-save "g" (list b1 b2))
      (setf (hot-buffers-group-last-focused (hot-buffers--group "g")) b1)
      (hot-buffers-activate "g")
      (select-window (get-buffer-window b2))
      (hot-buffers-move-up)
      (should (eq (current-buffer) b2)))))

(ert-deftest hot-buffers-test-move-errors-when-inactive ()
  (hot-buffers-tests--with-sandbox
    (should-error (hot-buffers-move-up) :type 'user-error)))

(ert-deftest hot-buffers-test-move-mode-errors-when-inactive ()
  (hot-buffers-tests--with-sandbox
    (should-error (hot-buffers-move-mode) :type 'user-error)))

;;; add-buffer / remove-buffer

(ert-deftest hot-buffers-test-add-buffer-duplicate-errors ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1)
      (hot-buffers-save "g" (list b1))
      (should-error (hot-buffers-add-buffer "g" b1) :type 'user-error))))

(ert-deftest hot-buffers-test-add-buffer-refreshes-active-group ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2)
      (hot-buffers-save "g" (list b1))
      (hot-buffers-activate "g")
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "should not prompt"))))
        (hot-buffers-add-buffer "g" b2))
      (should (equal (list "b1" "b2") (hot-buffers-tests--group-buffer-names "g")))
      (should (member "b2" (mapcar #'buffer-name (hot-buffers--visible-buffers)))))))

(ert-deftest hot-buffers-test-remove-buffer-updates-last-focused ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1 b2)
      (hot-buffers-save "g" (list b1 b2))
      (hot-buffers-activate "g")
      (setf (hot-buffers-group-last-focused (hot-buffers--group "g")) b1)
      (hot-buffers-remove-buffer "g" b1)
      (should (equal (list "b2") (hot-buffers-tests--group-buffer-names "g")))
      (should (eq b2 (hot-buffers-group-last-focused (hot-buffers--group "g")))))))

(ert-deftest hot-buffers-test-remove-buffer-closes-out-when-emptied ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers-tests--with-buffers (b1)
      (hot-buffers-save "g" (list b1))
      (hot-buffers-activate "g")
      (setq hot-buffers-stash (current-window-configuration))
      (hot-buffers-remove-buffer "g" b1)
      (should (null (hot-buffers-group-buffers (hot-buffers--group "g"))))
      (should (null (hot-buffers--active-name))))))

(ert-deftest hot-buffers-test-remove-buffer-errors-when-group-empty ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers--group "g")
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "g")))
      (should-error (call-interactively #'hot-buffers-remove-buffer) :type 'user-error))))

;;; delete

(ert-deftest hot-buffers-test-delete-group ()
  (hot-buffers-tests--with-sandbox
    (hot-buffers--group "g")
    (hot-buffers-delete "g")
    (should (null hot-buffers-groups))))

(ert-deftest hot-buffers-test-delete-errors-when-no-groups ()
  (hot-buffers-tests--with-sandbox
    (should-error (call-interactively #'hot-buffers-delete) :type 'user-error)))

;;; small helpers

(ert-deftest hot-buffers-test-swap-helper ()
  (should (equal '(3 2 1) (hot-buffers--swap '(1 2 3) 0 2)))
  (should (equal '(1 2 3) (hot-buffers--swap '(1 2 3) 1 1))))

(ert-deftest hot-buffers-test-grid-row-counts ()
  (should (equal '(1) (hot-buffers--grid-row-counts 1)))
  (should (equal '(2 2) (hot-buffers--grid-row-counts 4)))
  (should (equal '(3 2) (hot-buffers--grid-row-counts 5)))
  (should (equal '(3 3 3) (hot-buffers--grid-row-counts 9))))

(provide 'hot-buffers-tests)

;;; hot-buffers-tests.el ends here
