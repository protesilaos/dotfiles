;;; The Doric themes
;; Remember to check the `prot-emacs-theme.el' which defines all the
;; common parts of my theme setup.  All my theme packages are built on
;; top of Modus.

(prot-emacs-configure
  (prot-emacs-install doric-themes)
  (doric-themes-take-over-modus-themes-mode 1))

;; For testing purposes
(prot-emacs-comment
  (:eval nil)

  (add-to-list 'load-path "~/Git/Projects/modus-themes/")
  (add-to-list 'load-path "~/Git/Projects/doric-themes/")

  (require 'modus-themes)
  (require 'doric-themes)

  (doric-themes-take-over-modus-themes-mode 1))

(provide 'prot-emacs-doric-themes)
