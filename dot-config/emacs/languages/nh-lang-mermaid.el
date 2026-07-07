;;; nh-lang-mermaid.el --- Mermaid diagram configuration -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; Mermaid diagram editing for standalone .mmd files and rendering via
;; mermaid-cli (mmdc).  Installing mermaid-mode also lights up ```mermaid
;; fenced blocks in markdown buffers, because nh-lang-markdown enables
;; markdown-fontify-code-blocks-natively and markdown-mode resolves the
;; fence language to mermaid-mode by name.
;;
;; For rendered mermaid diagrams in markdown *preview*, see grip-mode in
;; nh-lang-markdown.el — the multimarkdown preview shows mermaid fences
;; as plain code.
;;
;;; Code:

;;;; Mermaid Mode
;;
;; Major mode for .mmd/.mermaid files: highlighting, indentation, and
;; compile-to-image commands.
;; Rendering shells out to mmdc.  Install: brew install mermaid-cli

(use-package mermaid-mode
  :mode
  (("\\.mmd\\'" . mermaid-mode)
   ("\\.mermaid\\'" . mermaid-mode))

  :config
  ;; mmdc lives in /opt/homebrew/bin; exec-path-from-shell (nh-core)
  ;; puts that on exec-path, so the bare name resolves.
  (setq mermaid-mmdc-location "mmdc")

  ;; Output format for compiled diagrams (.png, .svg, or .pdf)
  (setq mermaid-output-format ".png"))

;;;; Mermaid Blocks in Markdown → mermaid.live
;;
;; Opens the ```mermaid fence at point directly in the mermaid.live
;; browser editor — no C-c ' edit-buffer detour.
;;
;; We build the URL ourselves rather than reusing mermaid-mode's
;; mermaid-open-browser, which targets the stale github.io editor with
;; *standard* base64. That alphabet emits + and / — which the modern
;; mermaid.live fragment parser mangles (+ → space), so any non-trivial
;; diagram loads as mermaid.live's "Loading URL failed" placeholder.
;; The current site's `#base64:` scheme wants URL-safe base64; that
;; round-trips cleanly (verified in-browser with <br/>, unicode, +).

(defun nh/mermaid-live-url (code)
  "Return a mermaid.live editor URL for mermaid CODE (a string)."
  (require 'json)
  (let ((json (format "{\"code\":%s,\"mermaid\":{\"theme\":\"default\"}}"
                      (json-encode-string code))))
    (concat "https://mermaid.live/edit#base64:"
            (base64url-encode-string (encode-coding-string json 'utf-8) t))))

(defun nh/markdown-mermaid-open-live ()
  "Open the mermaid code block at point in the mermaid.live editor."
  (interactive)
  ;; markdown-get-enclosing-fenced-block-construct is the reliable point
  ;; test — nil outside any fence. (markdown-code-block-lang is NOT: it
  ;; reports the nearest block's lang even when point sits between fences.)
  (let ((bounds (markdown-get-enclosing-fenced-block-construct)))
    (unless bounds
      (user-error "Point is not inside a fenced code block"))
    (let* ((block (buffer-substring-no-properties (nth 0 bounds) (nth 1 bounds)))
           (lines (split-string block "\n"))
           ;; First token after the opening ```/~~~ fence is the language.
           (lang (car (split-string
                       (replace-regexp-in-string "^[ \t]*[`~]+" "" (car lines)))))
           ;; Body is everything between the opening and closing fence lines.
           (code (string-join (butlast (cdr lines)) "\n")))
      (unless (and lang (string= (downcase lang) "mermaid"))
        (user-error "Code block at point is `%s', not mermaid" (or lang "plain")))
      (browse-url (nh/mermaid-live-url code)))))

(with-eval-after-load 'markdown-mode
  ;; C-c C-c d — "diagram". Lives in markdown buffers, so it's bound in
  ;; markdown-mode-command-map rather than mermaid-mode-map.
  (define-key markdown-mode-command-map (kbd "d") #'nh/markdown-mermaid-open-live))

;;;; Keybindings Reference
;;
;; mermaid-mode bindings (C-c C-...):
;;   C-c C-c     Compile current file to an image
;;   C-c C-b     Compile current buffer
;;   C-c C-r     Compile current region
;;   C-c C-f     Compile a given file
;;   C-c C-o     Open current file in the mermaid.live browser editor
;;   C-c C-d     Open the mermaid documentation in a browser
;;
;; In markdown buffers:
;;   C-c '       Edit the ```mermaid fence in a dedicated mermaid-mode buffer
;;   C-c C-c d   Open the ```mermaid fence at point in mermaid.live

(provide 'nh-lang-mermaid)
;;; nh-lang-mermaid.el ends here
