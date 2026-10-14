;;; nh-package-archives.el --- Package repositories -*- lexical-binding: t; -*-

;;; Commentary:
;; The one list of package archives. init.el loads it, and so do the
;; `emacs --batch' calls in nh deps (outdated, update, sync), which skip
;; init.el and would otherwise see only GNU ELPA and NonGNU ELPA.

;;; Code:

(require 'package)

;; MELPA has the most packages, ELPA is official GNU
(setq package-archives
      '(("melpa" . "https://melpa.org/packages/")
        ("melpa-stable" . "https://stable.melpa.org/packages/")
        ("gnu" . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")))

(provide 'nh-package-archives)
;;; nh-package-archives.el ends here
