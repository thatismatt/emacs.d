;;; init-code --- Programming language modes, VC and Clojure/CIDER tooling  -*- lexical-binding: t -*-

;;; Commentary:
;; Version control (magit/diff-hl/ediff), generic language-mode configuration,
;; and Clojure/CIDER (including the capture/inspect utilities used with
;; matt.capture and matt.pp on the Clojure side).
;; `matt-keymap' is defined in init.el, which is loaded before this file.

;;; Code:

(eval-when-compile
  (require 'use-package))

(use-package smartparens
  :ensure t
  :init
  (smartparens-global-mode 1)
  (show-smartparens-global-mode 1)
  ;; (add-to-list 'sp-ignore-modes-list 'org-mode)
  :config
  (show-paren-mode -1) ;; turn off builtin paren highlighting
  (require 'smartparens-config) ;; fixes various issues, including single quote issue in lisps
  (sp-use-smartparens-bindings)
  (setq sp-highlight-pair-overlay nil))

(use-package rainbow-mode
  :ensure t
  :init
  (setq rainbow-html-colors nil)
  (setq rainbow-x-colors nil)
  :hook (emacs-lisp-mode
         css-mode
         web-mode))

(use-package csv-mode
  :ensure t
  :defer t)

(use-package magit
  :ensure t
  :init
  (setq magit-status-buffer-switch-function 'switch-to-buffer)
  :bind (("C-x g" . magit)
         (:map matt-keymap
               ("g l" . magit-log-buffer-file)
               ("g b" . magit-blame-addition)
               ("g c" . (lambda () (interactive) (find-file (concat (magit-gitdir) "config"))))
               ("g f" . magit-find-file)
               ("g d f" . magit-diff-buffer-file)))) ;; mnemonic "git diff file"

(use-package diff-hl
  :ensure t
  :init
  (global-diff-hl-mode 1)
  :bind ("C-c g" . diff-hl-command-map))

(use-package ediff
  :defer t
  :config
  (setq ediff-window-setup-function 'ediff-setup-windows-plain) ;; don't start another frame
  (setq ediff-split-window-function 'split-window-horizontally))

(use-package rainbow-delimiters
  :ensure t
  :hook ((emacs-lisp-mode
          lisp-mode
          clojure-mode
          cider-repl-mode
          scheme-mode)
         . rainbow-delimiters-mode-enable))

(use-package elisp-mode
  :bind (:map emacs-lisp-mode-map
              ("C-c C-k" . eval-buffer)))

(use-package elisp-slime-nav
  :ensure t
  :hook (emacs-lisp-mode . elisp-slime-nav-mode))

(use-package eldoc
  :config
  (setq eldoc-display-functions '(eldoc-display-in-echo-area)))

(use-package markdown-mode
  :ensure t
  :defer t
  :bind (:map markdown-mode-map
              ("M-<left>"  . nil)
              ("M-<right>" . nil)))

(use-package js
  :init
  (setq js-indent-level tab-width)
  :mode (("\\.json\\'" . js-mode)
         ("\\.cfn\\'"  . js-mode))) ;; cloud formation

(use-package lua-mode
  :ensure t
  :defer t)

(use-package css-mode
  :ensure t
  :config
  (setq css-indent-offset tab-width)
  :defer t)

(use-package cc-mode
  :init
  (add-hook 'java-mode-hook (lambda () (c-set-offset 'arglist-intro '+)))
  :defer t)

(use-package web-mode
  :ensure t
  :mode (("\\.jsx\\'"      . web-mode)
         ("\\.mustache\\'" . web-mode))
  :init
  (setq web-mode-markup-indent-offset tab-width)
  (setq web-mode-code-indent-offset tab-width)
  (setq web-mode-enable-comment-interpolation nil))

(use-package flycheck
  :ensure t
  :init
  (global-flycheck-mode)
  :config
  (setq flycheck-emacs-lisp-load-path 'inherit)
  (flycheck-add-mode 'emacs-lisp 'lisp-interaction-mode)
  (defun matt-flycheck-navigate ()
    (interactive)
    (let ((map (make-sparse-keymap)))
      (define-key map "n" 'flycheck-next-error)
      (define-key map "p" 'flycheck-previous-error)
      (define-key map [down] 'flycheck-next-error)
      (define-key map [up] 'flycheck-previous-error)
      (set-transient-map map t nil "Flycheck Navigate %k")))
  :bind (:map matt-keymap
              ("e e" . matt-flycheck-navigate)
              ("e l" . flycheck-list-errors)
              ("e n" . flycheck-next-error)
              ("e p" . flycheck-previous-error)
              ("e w" . flycheck-copy-errors-as-kill)))

(use-package flycheck-clj-kondo
  :ensure t)

(use-package clojure-mode
  :ensure t
  :defer t
  :config
  (setq clojure-toplevel-inside-comment-form t)
  (setq clojure-docstring-fill-column nil) ;; fallback to fill-column
  (put-clojure-indent 'do-at 1)
  (put-clojure-indent 'do-at* 1)
  (put-clojure-indent 'fact 1)
  (put-clojure-indent 'time! 2))

(use-package cider
  :ensure t
  :defer t
  :commands matt-cider-jack-in-babashka
  :config
  (setq nrepl-hide-special-buffers t)
  (setq cider-repl-display-help-banner nil)
  (setq cider-repl-history-size 1000)
  (setq cider-repl-history-file (expand-file-name ".cider-repl-history" user-emacs-directory))
  (setq cider-repl-pop-to-buffer-on-connect 'display-only)
  (setq cider-use-tooltips nil)
  (setq cider-test-fail-fast nil)
  (setq cider-inspector-max-coll-size 8)
  (setq cider-download-java-sources t)
  (setq cider-comment-prefix           ";; ")
  (setq cider-comment-continued-prefix ";; ")
  (setq cider-comment-postfix          "") ;; for completeness, but this is the default
  (defun matt-cider-repl-clear-buffer ()
    "Version of `cider-repl-clear-buffer' that can be used from another buffer."
    (interactive)
    (with-current-buffer (cider-current-repl nil 'ensure)
      (let ((inhibit-read-only t))
        (cider-repl--clear-region (point-min) cider-repl-prompt-start-mark)
        (cider-repl--clear-region cider-repl-output-start cider-repl-output-end)
        (when (< (point) cider-repl-input-start-mark)
          ;; goto-char doesn't work for visible windows - see https://emacs.stackexchange.com/q/21464
          (set-window-point (get-buffer-window (current-buffer)) (point-max))))
      (run-hooks 'cider-repl-clear-buffer-hook)))
  (defun matt-cider-repl-display-buffer ()
    (interactive)
    (display-buffer (cider-current-repl nil 'ensure)))
  (defun matt-cider-jack-in-babashka (&optional project-dir)
    (interactive)
    ;; derived from (cider-jack-in)
    (let ((params (cider--update-params
                   (list :project-type 'babashka
                         :project-dir (or project-dir user-emacs-directory)
                         :session-name "babashka"
                         :repl-type 'clj))))
      (cider--start-nrepl-server
       params
       (lambda (server-buffer)
         ;; this is the main difference from cider-jack-in, which calls (cider-connect-sibling-clj)
         (cider-nrepl-connect
          (let* ((other-params (cider--gather-connect-params nil server-buffer)))
            (append params other-params)))))))
  :bind ((:map cider-repl-mode-map
               ("C-<up>" . cider-repl-previous-input)
               ("C-<down>" . cider-repl-next-input))
         (:map cider-inspector-mode-map
               ("w" . toggle-truncate-lines))
         (:map matt-keymap
               ("M-c M-o" . matt-cider-repl-clear-buffer)
               ("M-c M-z" . matt-cider-repl-display-buffer))))

(use-package cyser
  :load-path "~/code/cyser"
  :after cider
  :bind (:map matt-keymap
              ("s" . cyser-menu)))

(defun matt-remove-text-properties (s)
  "Remove all text properties from S."
  (set-text-properties 0 (length s) nil s)
  s)

(defun matt-clear-text-properties (begin end)
  "Remove text properties between BEGIN and END, defaults to the region."
  (interactive "r")
  (set-text-properties begin end nil))

(defun matt-remove-read-only-region (begin end)
  "Remove read-only text property between BEGIN and END, defaults to the region."
  (interactive "r")
  (let ((inhibit-read-only t))
    (remove-text-properties begin end '(read-only t))))

(defun matt-get-defun-name-at-point ()
  "Return the name of the defun at point."
  (save-excursion
    (beginning-of-defun)
    (let ((defun-first-line (matt-remove-text-properties (thing-at-point 'line))))
      ;; TODO: handle metadata keys, e.g. ^:dev/before-load
      ;; TODO: handle schema defns, i.e. s/defn
      (string-match "^(def[-a-z]* +\\([-*'_<>+=A-Za-z0-9?!]*\\)" defun-first-line)
      (match-string 1 defun-first-line))))

(defun matt-defun-name-at-point (&optional arg)
  "Grab the name of the defun at point, if ARG is given then insert."
  (interactive "P")
  (when-let* ((defun-name (matt-get-defun-name-at-point)))
    (if arg
        (insert defun-name)
      (kill-new defun-name))))
(matt-define-key "i k" 'matt-defun-name-at-point)

(defun matt-keyword-at-point ()
  "Return the keyword at point, or nil if none is found."
  (let ((kwd (thing-at-point 'symbol)))
    (when (string-prefix-p ":" kwd)
      kwd)))

(defun matt-insert-capture ()
  "Insert an environment capture form, named according to the containing function."
  (interactive)
  (insert "(matt.capture/capture :" (or (matt-get-defun-name-at-point) "capture") ")"))
(matt-define-key "i c" 'matt-insert-capture)

(defun matt-cider-inspect-capture ()
  "Inspect the captured environment for capture-id at point."
  (interactive)
  (let ((capture-id (matt-keyword-at-point)))
    (cider-inspect-expr (concat "(matt.capture/captured-bindings " capture-id ")") nil)))
(matt-define-key "M-i" 'matt-cider-inspect-capture) ;; like cider-inspect "C-c M-i"

(defun matt-cider-list-capture-ids ()
  "Return the capture ids with invocation counts."
  (let* ((response (cider-nrepl-sync-request:eval "(matt.capture/captured-id-counts)"))
         (counts (parseedn-read-str (nrepl-dict-get response "value")))
         alist)
    (maphash (lambda (capture-id count) (push (cons capture-id count) alist)) counts)
    (sort alist (lambda (a b) (string< (symbol-name (car a)) (symbol-name (car b)))))))

(defun matt-cider-jump-to-capture (capture-id)
  "Jump to the location of the capture identified CAPTURE-ID."
  (xref--push-markers (current-buffer) (point) (selected-window)) ;; HACK: integrate with xref (so M-, works) - do this properly via an xref backend
  (cider-interactive-eval (concat "(matt.capture/captured-meta " capture-id ")")
                          (cider-make-eval-handler
                           :buffer (current-buffer)
                           :on-value (lambda (value)
                                       (let ((result (parseedn-read-str value '((namespace . identity)))))
                                         (find-file (gethash :file result))
                                         (goto-line (gethash :line result)))))))

(defun matt-cider-jump-to-capture-dwim ()
  "Jump to the location of the capture."
  (interactive)
  (when-let* ((capture-id (or (matt-keyword-at-point)
                              (let* ((counts (matt-cider-list-capture-ids))
                                     (completion-extra-properties
                                      (list :annotation-function
                                            (lambda (candidate)
                                              (format " (%d invocations)" (alist-get (intern candidate) counts))))))
                                (completing-read "Capture ID: "
                                                 (mapcar (lambda (pair) (symbol-name (car pair))) counts))))))
    (matt-cider-jump-to-capture capture-id)))
(matt-define-key "M-." 'matt-cider-jump-to-capture-dwim)

(defun matt-cider-beep (&optional arg)
  "Beep! Continuous when prefix ARG is set."
  (interactive "P")
  (message "Beep!")
  (let* ((arg nil)
         (form `(do ,(cons 'matt.beep/beep
                           (when arg '(:continuous? true)))
                    :beep))
         (code-string (format "%S" form)))
    (cider-interactive-eval code-string)))
(matt-define-key "c b" 'matt-cider-beep)

(defun matt-cider-kill-ring-save-qualified-defun-name ()
  "Save the qualified name of the function at point to the kill ring."
  (interactive)
  (cider-interactive-eval (concat "`" (matt-get-defun-name-at-point))
                          (cider-make-eval-handler
                           :buffer (current-buffer)
                           :on-value (lambda (value)
                                       (message "Saved: %s" value)
                                       (kill-new value)))))

(defun matt-cider-kill-ring-save-qualified-symbol-name ()
  "Save the qualified name of the symbol at point to the kill ring."
  (interactive)
  (when-let* ((s (thing-at-point 'symbol)))
    (cider-interactive-eval (concat "`" s)
                            (cider-make-eval-handler
                             :buffer (current-buffer)
                             :on-value (lambda (value)
                                         (message "Saved: %s" value)
                                         (kill-new value))))))
(matt-define-key "c w" 'matt-cider-kill-ring-save-qualified-symbol-name)

(defvar matt-cider-eval-as-table-to-comment-max-chars 4096
  "Maximum number of characters printed by `matt-cider-eval-as-table-to-comment'.")

(defun matt-cider-eval-as-table-to-comment (&optional max-chars)
  "Evaluate FORM and insert result as a table in a comment at INSERTION-POINT.
With a prefix arg, prompt for MAX-CHARS instead of using `matt-cider-eval-as-table-to-comment-max-chars'."
  (interactive
   (when current-prefix-arg
     (list (string-to-number
            (completing-read "Max chars: "
                             (mapcar (lambda (power) (number-to-string (expt 2 power))) (number-sequence 10 20))
                             nil nil nil nil
                             (number-to-string matt-cider-eval-as-table-to-comment-max-chars))))))
  (let* ((form (or (matt-get-defun-name-at-point)
                   (cider-last-sexp)))
         (insertion-point (cadr (cider-last-sexp 'bounds)))
         (marker (md5 (format "%s" (random))))
         (max-chars (number-to-string (or max-chars matt-cider-eval-as-table-to-comment-max-chars))))
    (cider-interactive-eval (concat "(require 'matt.utils 'matt.pp)"
                                    "(let [raw " form
                                    "      result (if (matt.utils/ideref? raw) (deref raw 1000 :timeout) raw)]"
                                    "  (println)" ;; ensure marker is alone on a line
                                    "  (println \"" marker "\")"
                                    "  (loop [lines (matt.pp/table-lines result)"
                                    "         total 0]"
                                    "    (when-let [line (first lines)]"
                                    "      (if (>= total " max-chars ")"
                                    "        (println \"... (output truncated)\")"
                                    "        (do (println line)"
                                    "            (recur (rest lines) (+ total (count line) 1)))))))")
                            (let ((output "")
                                  (buffer (current-buffer)))
                              (cider-make-eval-handler
                               :buffer buffer
                               :on-stdout (lambda (value)
                                            ;; ignore everything prior to marker
                                            (if (equal value (concat marker "\n"))
                                                (setq output "")
                                              (setq output (concat output value))))
                               :on-done (lambda ()
                                          (if (string-empty-p output)
                                              (message "=> No result")
                                            (with-current-buffer buffer
                                              (save-excursion
                                                (goto-char insertion-point)
                                                ;; edge case: at eob - taken from cider-eval-pprint-with-multiline-comment-handler
                                                (unless (bolp) (insert "\n"))
                                                (cider-maybe-insert-multiline-comment (string-trim output) ;; remove trailing newline
                                                                                      cider-comment-prefix
                                                                                      cider-comment-continued-prefix
                                                                                      cider-comment-postfix))))))))))
(matt-define-key "c t" 'matt-cider-eval-as-table-to-comment)

(defun matt-cider-clean-ns ()
  "Unmap all of the current namespace's interned vars and ns aliases."
  (interactive)
  (cider-interactive-eval
   (format "%S" '(list :interns (count (mapv (fn [s] (ns-unmap *ns* s)) (keys (ns-interns *ns*))))
                       :aliases (count (mapv (fn [s] (ns-unalias *ns* s)) (keys (ns-aliases *ns*))))
                       :refers  (count (mapv (fn [s] (ns-unmap *ns* s)) (keys (ns-refers *ns*))))))))

(use-package sql
  :defer t
  :config
  (defun matt-sql-init ()
    (message "matt-sql-init")
    ;; remove buffer local completion, so global cape completion is used
    (remove-hook 'completion-at-point-functions 'comint-completion-at-point t))
  :init
  (setq sql-input-ring-file-name (expand-file-name ".sql-history" user-emacs-directory))
  (add-hook 'sql-login-hook 'matt-sql-init))

;; (use-package fennel-mode
;;   :mode "\\.fnl\\'"
;;   :load-path (lambda () (expand-file-name "~/code/fennel-mode"))
;;   :config
;;   (defun matt-fennel-init ()
;;     (fennel-proto-repl-minor-mode)
;;     (setq fennel-program
;;           (expand-file-name "~/code/fennel/fennel --repl")))
;;   :hook (fennel-mode . matt-fennel-init))

(use-package ruby-mode
  :ensure t
  :mode (("\\.pp\\'"          . ruby-mode)
         ("\\^Vagrantfile\\'" . ruby-mode)))

;; (use-package go-mode
;;   :ensure t
;;   :config
;;   (defun matt-go-init ()
;;     (add-hook 'before-save-hook 'gofmt nil t))
;;   :init
;;   (setq gofmt-command "goimports") ;; go install golang.org/x/tools/cmd/goimports@latest
;;   :hook (go-mode . matt-go-init))

(use-package inspector
  :ensure t
  :config
  (defun matt-inspector-dwim ()
    (interactive)
    (let ((sexp (elisp--preceding-sexp)))
      (if (and (symbolp sexp)
               (fboundp sexp))
          (inspector-inspect sexp)
        (inspector-inspect-last-sexp))))
  :bind ((:map emacs-lisp-mode-map
               ("C-c M-i" . matt-inspector-dwim))
         (:map lisp-interaction-mode-map
               ("C-c M-i" . matt-inspector-dwim))))

(provide 'init-code)

;;; init-code.el ends here
