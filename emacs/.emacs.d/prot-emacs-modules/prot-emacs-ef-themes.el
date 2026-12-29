;;; The Ef (εὖ) themes
;; Remember to check the `prot-emacs-theme.el' which defines all the
;; common parts of my theme setup.  All my theme packages are built on
;; top of Modus.

(prot-emacs-configure
  (prot-emacs-install ef-themes)
  (ef-themes-take-over-modus-themes-mode 1))

(prot-emacs-comment
  (:eval nil)

  (add-to-list 'load-path "~/Git/Projects/modus-themes/")
  (add-to-list 'load-path "~/Git/Projects/ef-themes/")

  (require 'modus-themes)
  (require 'ef-themes)

  (ef-themes-take-over-modus-themes-mode 1))

  (provide 'prot-emacs-ef-themes)
