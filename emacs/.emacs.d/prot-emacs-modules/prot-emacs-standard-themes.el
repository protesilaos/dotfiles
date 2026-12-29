;;; The Standard themes
;; Remember to check the `prot-emacs-theme.el' which defines all the
;; common parts of my theme setup.  All my theme packages are built on
;; top of Modus.

(prot-emacs-configure
  (prot-emacs-install standard-themes)
  (standard-themes-take-over-modus-themes-mode 1))

;; For testing purposes...
(prot-emacs-comment
  (:eval nil)

  (add-to-list 'load-path "~/Git/Projects/modus-themes/")
  (add-to-list 'load-path "~/Git/Projects/standard-themes/")

  (require 'modus-themes)
  (require 'standard-themes)

  (standard-themes-take-over-modus-themes-mode 1))

(provide 'prot-emacs-standard-themes)
