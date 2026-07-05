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
;; In markdown buffers, use C-c ' inside a ```mermaid fence to edit the
;; block in a dedicated mermaid-mode buffer.

(provide 'nh-lang-mermaid)
;;; nh-lang-mermaid.el ends here
