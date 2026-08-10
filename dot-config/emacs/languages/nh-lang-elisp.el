;;; nh-lang-elisp.el --- Emacs Lisp configuration -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; Configuration for editing Emacs Lisp itself.
;; This is the language of Emacs configuration!
;;
;; No external LSP needed - Emacs has built-in Elisp understanding.
;; We enhance it with:
;;   - Better documentation (helpful)
;;   - REPL interaction (ielm)
;;   - Debugging (edebug)
;;   - Byte-compilation feedback
;;
;;; Code:

;;;; Emacs Lisp Mode Enhancements
;;
;; emacs-lisp-mode is built-in and excellent.
;; We add some quality-of-life improvements.

;; emacs-lisp-mode is built-in (part of elisp-mode.el).
;; .el files are already associated with it by default.
;; We just add hooks for enhancements.

(add-hook 'emacs-lisp-mode-hook #'eldoc-mode)

;; When pressing RET, auto-indent the new line
(with-eval-after-load 'elisp-mode
  (define-key emacs-lisp-mode-map (kbd "RET") 'newline-and-indent))

;;;; Highlight Defined Symbols
;;
;; Highlights symbols that are defined (functions, variables, faces).
;; Makes it easy to spot typos - undefined symbols won't be highlighted.

(use-package highlight-defined
  :hook (emacs-lisp-mode . highlight-defined-mode))

;;;; Macrostep - Macro Expansion
;;
;; Interactively expand macros to see what they produce.
;; Essential for understanding and debugging macros.
;;
;; Usage: C-c m e on a macro call to expand it inline

(use-package macrostep
  :bind (:map emacs-lisp-mode-map
              ("C-c m e" . macrostep-expand)))

;;;; Elisp Demos
;;
;; Shows example usages of functions in the *Help* buffer.
;; Very handy when learning what a function does.

(use-package elisp-demos
  :after helpful  ; Only load after helpful is available
  :config
  ;; Add demos to helpful's help buffers
  (advice-add 'helpful-update :after #'elisp-demos-advice-helpful-update))

;;;; Interactive Elisp (IELM)
;;
;; A REPL for Emacs Lisp. Great for experimenting.
;; M-x ielm to start.

(use-package ielm
  :ensure nil  ; Built-in
  :config
  ;; Show eldoc in IELM too
  (add-hook 'ielm-mode-hook #'eldoc-mode))

;;;; Evaluation Helpers
;;
;; Quick ways to evaluate Elisp code.

(defun nh/eval-and-replace ()
  "Evaluate the sexp before point and replace it with the result."
  (interactive)
  (let ((value (eval (elisp--preceding-sexp))))
    (backward-kill-sexp)
    (insert (format "%S" value))))

(defun nh/eval-buffer-and-report ()
  "Evaluate the entire buffer and report success."
  (interactive)
  (eval-buffer)
  (message "Buffer evaluated: %s" (buffer-name)))

(defun nh/eval-last-sexp-to-comment (&optional arg)
  "Eval the sexp before point; write its value as a trailing `;; =>' comment.

Worksheet-style evaluation (cf. Ruby's seeing_is_believing, CIDER's
eval-to-comment) — the result lands on the same line instead of below it:

    (chettys 73.00)  ;; => 94.13

Re-evaluating replaces the previous result rather than stacking another
comment, so a scratch buffer stays readable across many evals.

With prefix ARG, escape hatch back to the built-in
`eval-print-last-sexp' — result printed on the next line instead."
  (interactive "P")
  (if arg
      (call-interactively #'eval-print-last-sexp)
    (nh/eval-last-sexp-to-comment-1)))

(defun nh/eval-last-sexp-to-comment-1 ()
  "Do the work for `nh/eval-last-sexp-to-comment'."
  (save-excursion
    ;; If point sits in/after a trailing comment (i.e. we already evaluated
    ;; this line), back up to just after the sexp's closing paren — otherwise
    ;; `backward-sexp' would try to parse the comment text as code.
    (let ((state (syntax-ppss)))
      (when (nth 4 state) (goto-char (nth 8 state))))
    (skip-chars-backward " \t")
    (let* ((end (point))
           (beg (save-excursion (backward-sexp) (point)))
           (value (eval (read (buffer-substring-no-properties beg end))
                        lexical-binding)))
      (goto-char end)
      ;; Drop any previous result comment before writing the new one.
      (when (re-search-forward "[ \t]*;;.*$" (line-end-position) t)
        (replace-match ""))
      (end-of-line)
      ;; `=>' is the conventional eval-annotation marker (Ruby's `# =>',
      ;; CIDER's `;; =>'). %S prints in read syntax, so strings show as
      ;; "foo" rather than bare foo.
      (insert (format "  ;; => %S" value)))))

;;;; Keybindings
;;
;; Elisp-specific bindings under C-c m (mode-specific).
;;
;; Built-in evaluation commands:
;;   C-x C-e   Evaluate sexp before point
;;   C-M-x     Evaluate top-level form (defun)
;;   C-c C-e   Evaluate and print (shows result in buffer)
;;
;; Our additions:

(with-eval-after-load 'elisp-mode
  ;; Evaluation
  (define-key emacs-lisp-mode-map (kbd "C-c m b") #'nh/eval-buffer-and-report)
  (define-key emacs-lisp-mode-map (kbd "C-c m r") #'nh/eval-and-replace)
  ;; Worksheet-style eval. Must be bound in BOTH maps: despite deriving from
  ;; emacs-lisp-mode, lisp-interaction-mode-map's keymap parent is
  ;; lisp-mode-shared-map, so it does NOT inherit emacs-lisp-mode-map bindings.
  (define-key emacs-lisp-mode-map (kbd "C-c C-j") #'nh/eval-last-sexp-to-comment)
  (define-key lisp-interaction-mode-map (kbd "C-c C-j") #'nh/eval-last-sexp-to-comment)

  ;; In *scratch*, C-j is `eval-print-last-sexp' (result on the next line);
  ;; override it so the default eval annotates in place instead. Escape hatch:
  ;; C-u C-j still gives the built-in next-line behaviour.
  ;;
  ;; Deliberately NOT bound in emacs-lisp-mode-map — there C-j is
  ;; `electric-newline-and-maybe-indent', and .el files still need it.
  (define-key lisp-interaction-mode-map (kbd "C-j") #'nh/eval-last-sexp-to-comment)

  ;; Navigation
  (define-key emacs-lisp-mode-map (kbd "C-c m d") #'xref-find-definitions)
  (define-key emacs-lisp-mode-map (kbd "C-c m D") #'xref-find-references)

  ;; Compilation
  (define-key emacs-lisp-mode-map (kbd "C-c m c") #'emacs-lisp-byte-compile)
  (define-key emacs-lisp-mode-map (kbd "C-c m l") #'emacs-lisp-byte-compile-and-load)

  ;; Documentation
  (define-key emacs-lisp-mode-map (kbd "C-c m h") #'helpful-at-point))

;;;; Lisp Interaction Mode
;;
;; For *scratch* buffer and other interactive Lisp buffers.
;; lisp-interaction-mode is built-in (part of elisp-mode.el).

(add-hook 'lisp-interaction-mode-hook #'eldoc-mode)

;;;; Smartparens for Lisp
;;
;; Structural editing for S-expressions.
;; Makes balancing parens automatic.

(with-eval-after-load 'smartparens
  ;; Enable strict mode in Elisp - can't accidentally unbalance parens
  (add-hook 'emacs-lisp-mode-hook #'smartparens-strict-mode)
  (add-hook 'lisp-interaction-mode-hook #'smartparens-strict-mode))

;;;; Quick Reference: Elisp Development
;;
;; Evaluation:
;;   C-x C-e       Eval sexp before point (result in echo area)
;;   C-M-x         Eval defun (function/variable at point)
;;   C-c C-j       Eval sexp before point, result as trailing ;; => comment
;;   C-j           Same, in *scratch* (overrides eval-print-last-sexp)
;;   C-u C-j       Escape hatch: built-in eval-print-last-sexp (next line)
;;   C-u C-c C-j   Same escape hatch
;;   C-c m b       Eval entire buffer
;;   C-c m r       Eval sexp before point and replace it with the result
;;   M-:           Eval expression (prompt in minibuffer)
;;
;; Navigation:
;;   M-.           Go to definition (xref)
;;   M-,           Pop back from definition
;;   C-c m d       Go to definition
;;   C-c m D       Find references
;;
;; Documentation:
;;   C-h f         Describe function
;;   C-h v         Describe variable
;;   C-c m h       Helpful at point
;;
;; Debugging:
;;   M-x edebug-defun    Instrument function for debugging
;;   M-x debug-on-entry  Break when function is called
;;   C-c m e             Expand macro (macrostep)
;;
;; REPL:
;;   M-x ielm      Start Emacs Lisp REPL

(provide 'nh-lang-elisp)
;;; nh-lang-elisp.el ends here
