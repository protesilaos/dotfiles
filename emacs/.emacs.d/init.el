;; For those who use my dotfiles and need an easy way to write their
;; own extras on top of what I already load: search below for the files
;; prot-emacs-pre-custom.el and prot-emacs-post-custom.el
(defgroup prot-emacs nil
  "User options for my dotemacs.
These produce the expected results only when set in a file called
prot-emacs-pre-custom.el.  This file must be in the same
directory as the init.el."
  :group 'file)

(defcustom prot-emacs-load-theme-family 'modus
  "Set of themes to load.
Valid values are the symbols `doric', `ef', `modus', and `standard',
which reference the `doric-themes', `ef-themes', `modus-themes', and
`standard-themes', respectively.

A nil value does not load any of the above (use Emacs without a
theme).

This user option must be set in the `prot-emacs-pre-custom.el'
file.  If that file exists in the Emacs directory, it is loaded
before all other modules of my setup."
  :group 'prot-emacs
  :type '(choice :tag "Set of themes to load" :value modus
                 (const :tag "The `doric-themes' module" doric)
                 (const :tag "The `ef-themes' module" ef)
                 (const :tag "The `modus-themes' module" modus)
                 (const :tag "The `standard-themes' module" standard)
                 (const :tag "Do not load a theme module" nil)))

(defcustom prot-emacs-completion-ui 'vertico
  "Choose minibuffer completion UI between `mct' or `vertico'.
If the value is nil, the default completion user interface is
used.  On Emacs 30, this is close the experience with `mct'.

This user option must be set in the `prot-emacs-pre-custom.el'
file.  If that file exists in the Emacs directory, it is loaded
before all other modules of my setup."
  :group 'prot-emacs
  :type '(choice :tag "Minibuffer user interface"
                 (const :tag "Default user interface" nil)
                 (const :tag "The `mct' module" mct)
                 (const :tag "The `vertico' module" vertico)))

(defcustom prot-emacs-completion-extras t
  "When non-nil load extras for minibuffer completion.
These include the packages `marginalia', `consult', `corfu',
`orderless', and `embark'."
  :group 'prot-emacs
  :type 'boolean)

(defcustom prot-emacs-completion-in-buffer 'corfu
  "Front-end for text completion in the buffer.
When the value is either `corfu' or `company', use the package of the
given name.  When the value is `completion-preview' use the built-in
`completion-preview-mode'.  When the value is `corfu-completion-preview',
then use the `corfu' package and `completion-preview-mode' in tandem.

Use the generic completions buffer if any other value is set."
  :group 'prot-emacs
  :type '(choice
          (const :tag "Generic completions buffer" nil)
          (const :tag "Generic completions buffer" t)
          (const :tag "The `corfu' package" corfu)
          (const :tag "The `company' package" company)
          (const :tag "The built-in `completion-preview-mode'" completion-preview)
          (const :tag "Corfu and `completion-preview-mode'" corfu-completion-preview)))

(setq make-backup-files nil)
(setq backup-inhibited nil) ; Not sure if needed, given `make-backup-files'
(setq create-lockfiles nil)
(setq auto-save-default nil)

;; Make native compilation silent.
(when (native-comp-available-p)
  (setq native-comp-async-report-warnings-errors 'silent))

;; Disable the damn thing by making it disposable.
(setq custom-file (make-temp-file "emacs-custom-"))

(setq default-input-method "greek") ; also check "greek-postfix"
(setq default-transient-input-method "greek")

;; Enable these
(mapc
 (lambda (command)
   (put command 'disabled nil))
 '(list-timers narrow-to-region narrow-to-page upcase-region downcase-region diff-restrict-view))

;; And disable these
(mapc
 (lambda (command)
   (put command 'disabled t))
 '(eshell project-eshell overwrite-mode iconify-frame diary))

(setq initial-buffer-choice t)
(setq initial-major-mode 'lisp-interaction-mode)
(setq initial-scratch-message
      (format ";; This is `%s'.  Type `%s' to evaluate and print results.\n\n"
              'lisp-interaction-mode
              (propertize
               (substitute-command-keys "\\<lisp-interaction-mode-map>\\[eval-print-last-sexp]")
               'face 'help-key-binding)))

(mapc
 (lambda (string)
   (add-to-list 'load-path (locate-user-emacs-file string)))
 '("prot-lisp" "prot-emacs-modules"))

;;;; Packages

(require 'package)

(setq package-vc-register-as-project nil) ; Emacs 30

(add-hook 'package-menu-mode-hook #'hl-line-mode)

;; Also read: <https://protesilaos.com/codelog/2022-05-13-emacs-elpa-devel/>
(setq package-archives
      '(("gnu-elpa" . "https://elpa.gnu.org/packages/")
        ("gnu-elpa-devel" . "https://elpa.gnu.org/devel/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa" . "https://melpa.org/packages/")))

;; Highest number gets priority (what is not mentioned has priority 0)
(setq package-archive-priorities
      '(("gnu-elpa" . 3)
        ("melpa" . 2)
        ("nongnu" . 1)))

;; NOTE 2023-08-21: I build Emacs from source, so I always get the
;; latest version of built-in packages.  However, this is a good
;; solution to set to non-nil if I ever switch to a stable release.
(setq package-install-upgrade-built-in nil)

(defvar prot-emacs-my-packages
  '(agitate
    altcaps
    beframe
    buffer-to-pdf
    consult-denote
    cursory
    denote
    denote-data
    denote-journal
    denote-markdown
    denote-merge
    denote-org
    denote-sequence
    denote-silo
    dired-preview
    doric-themes
    ef-themes
    fontaine
    gnome-accent-theme-switcher
    institution-calendar
    lin
    logos
    mct
    modus-themes
    notmuch-indicator
    oxford-calendar
    pulsar
    show-font
    spacious-padding
    standard-themes
    substitute
    sxhkdrc-mode
    theme-buffet
    tmr)
  "List of symbols representing the packages I develop/maintain.")

;; Also read: <https://protesilaos.com/codelog/2022-05-13-emacs-elpa-devel/>
(setq package-pinned-packages
      (mapcar
       (lambda (package)
         (cons package "gnu-elpa-devel"))
       prot-emacs-my-packages))

;; These are for Emacs 31.
(setq package-review-policy
      (delq nil
            (append
             (mapcar
              (lambda (package)
                (list 'not 'package package))
              prot-emacs-my-packages)
             (mapcar
              (lambda (archive)
                (let ((archive-name (car archive)))
                  (unless (string= archive-name "gnu-elpa-devel")
                    (cons 'archive archive-name))))
              package-archives))))

(setq package-review-diff-command
      (cons diff-command
            '("-u"
              "-x" "'*.elc'"
              "-x" "'*-autoloads.el'"
              "-x" "'*-pkg.el'"
              "-x" "'*.info'"
              "-x" "'*.texi'"
              "-x" "'*.txt'"
              "-x" "'*.md'"
              "-x" "'*.org'")))

(setq custom-safe-themes t)

(defmacro prot-emacs-comment (&rest body)
  "Determine what to do with BODY.

If BODY contains an unquoted plist of the form (:eval t) then
return BODY inside a `progn'.

Otherwise, do nothing with BODY and return nil, with no side
effects."
  (declare (indent defun))
  (let ((eval))
    (dolist (element body)
      (when-let* (((plistp element))
                  (key (car element))
                  ((eq key :eval))
                  (val (cadr element)))
        (setq eval val
              body (delq element body))))
    (when eval `(progn ,@body))))

;; Sample use of `prot-emacs-comment'.  The function
;; `prot-emacs-insert-comment-macro' is never evaluated.
(prot-emacs-comment
  (defun prot-emacs-insert-comment-macro (beg end)
    "Wrap region between BEG and END in `prot-emacs-comment'."
    (interactive "r")
    (if (region-active-p)
        (let ((text (buffer-substring beg end)))
          (delete-region beg end)
          (insert (format "(prot-emacs-comment\n%s)" text))
          (indent-region beg end))
      (user-error "No active region; will not insert `prot-emacs-comment' here"))))

(defmacro prot-emacs-install (package)
  "Install PACKAGE, unless it is installed."
  (declare (indent 0))
  (unless (symbolp package)
    (error "The package `%s' is not a symbol" package))
  `(unless (package-installed-p ',package)
     (condition-case-unless-debug nil
         (progn
           (unless package-archive-contents
             (package-refresh-contents))
           (package-install ',package))
       (error (message "Cannot install `%s'; try `M-x package-refresh-contents' first" ',package)))))

(defmacro prot-emacs-install-vc (package &rest vc-args)
  "Install PACKAGE with VC-ARGS, unless it is installed."
  (declare (indent 0))
  (unless (symbolp package)
    (error "The package `%s' is not a symbol" package))
  `(progn
     (unless (package-installed-p ',package)
       (condition-case-unless-debug nil
           ,(cond
             ((length= vc-args 0)
              `(error "VC-ARGS must be 1 or more: `%S'" ',vc-args))
             ((length> vc-args 1)
              `(apply 'package-vc-install ,(append (list package) vc-args)))
             (t
              `(funcall 'package-vc-install ,(car vc-args))))
         (error (message "Cannot install `%s' using VC-ARGS `%S'" ',package ',vc-args))))))

(defmacro prot-emacs-hook (hooks functions &optional remove after)
  "For each HOOKS `add-hook' the FUNCTIONS.
With optional REMOVE as non-nil, then `remove-hook' the FUNCTIONS from
HOOKS.

With optional AFTER as the unquoted symbol of a feature, do so after the
given feature is available."
  (declare (indent 0))
  (cond
   ((symbolp hooks)
    (setq hooks (list hooks)))
   ((not (proper-list-p hooks))
    (error "The hooks are not a list: `%S'" hooks)))
  (cond
   ((symbolp functions)
    (setq functions (list functions)))
   ((not (proper-list-p functions))
    (error "The functions are not a list: `%S'" functions)))
  (let* ((fn (if remove 'remove-hook 'add-hook))
         (body (mapcar
                (lambda (h)
                  (mapcar
                   (lambda (f) `(,fn ',h #',f))
                   functions))
                hooks))
         (hooks nil))
    (dolist (element body)
      (dolist (hook element)
        (push hook hooks)))
    (setq hooks (nreverse hooks))
    (cond
     (after
      `(with-eval-after-load ',after ,@hooks))
     ((length> hooks 1)
      `(progn ,@hooks))
     (t
      (car hooks)))))

(defmacro prot-emacs-keybind (keymap &rest definitions)
  "Expand key binding DEFINITIONS for the given KEYMAP.
DEFINITIONS is a sequence of string and command pairs."
  (declare (indent 1))
  (unless (zerop (% (length definitions) 2))
    (error "Uneven number of key+command pairs"))
  (let ((keys (seq-filter #'stringp definitions))
        ;; We do accept nil as a definition: it unsets the given key.
        (commands (seq-remove #'stringp definitions)))
    `(when-let* (((keymapp ,keymap))
                 (map ,keymap))
       ,@(mapcar
          (lambda (pair)
            (let* ((key (car pair))
                   (command (cdr pair)))
              (unless (and (null key) (null command))
                `(define-key map (kbd ,key) ,command))))
          (cl-mapcar #'cons keys commands)))))

;; Sample of `prot-emacs-keybind'

;; (prot-emacs-keybind global-map
;;   "C-z" nil
;;   "C-x b" #'switch-to-buffer
;;   "C-x C-c" nil
;; ;; Notice the -map as I am binding keymap here, not a command:
;;   "C-c b" beframe-prefix-map
;;   "C-x k" #'kill-buffer)

(defmacro prot-emacs-autoload (functions file)
  "Declare autoloads for FUNCTIONS for FILE."
  (declare (indent 0))
  (when (symbolp functions)
    (setq functions (list functions)))
  (unless (listp functions)
    (error "The functions must be a list or symbol: %S" functions))
  (unless (stringp file)
    (error "The file must be a string: %S" file))
  (if (length> functions 1)
      `(progn ,@(mapcar (lambda (f) `(autoload #',f ,file)) functions))
    `(autoload #',(car functions) ,file)))

(defmacro prot-emacs-abbrev (table &rest definitions)
  "Expand abbrev DEFINITIONS for the given TABLE.
DEFINITIONS is a sequence of (i) string pairs mapping the
abbreviation to its expansion or (ii) a string and symbol pair
making an abbreviation to a function."
  (declare (indent 1))
  (unless (zerop (% (length definitions) 2))
    (error "Uneven number of key+command pairs"))
  `(if (abbrev-table-p ,table)
       (progn
         ,@(mapcar
            (lambda (pair)
              (let ((abbrev (nth 0 pair))
                    (expansion (nth 1 pair)))
                (if (stringp expansion)
                    `(define-abbrev ,table ,abbrev ,expansion)
                  `(define-abbrev ,table ,abbrev "" ,expansion))))
            (seq-split definitions 2))
         ;; Allow abbrevs with a prefix colon, semicolon, or underscore.  I demonstrated
         ;; this here: <https://protesilaos.com/codelog/2024-02-03-emacs-abbrev-mode/>.
         (abbrev-table-put ,table :regexp "\\(?:^\\|[\t\s]+\\)\\(?1:[:;_].*\\|.*\\)"))
     (error "%s is not an abbrev table" ,table)))

(defmacro prot-emacs-configure (&rest body)
  "Evaluate BODY and catch any errors."
  (declare (indent 0))
  `(condition-case err
       (progn ,@body)
     ((error user-error quit)
      (message "Failed to configure package starting with `%S' because of `%S'" (car ',body) (cdr err)))))

;; For those who use my dotfiles and need an easy way to write their
;; own extras on top of what I already load.  The file must exist at
;; ~/.emacs.d/prot-emacs-pre-custom.el
;;
;; The purpose of this file is for the user to define their
;; preferences BEFORE loading any of the modules.
(load (locate-user-emacs-file "prot-emacs-pre-custom.el") :no-error :no-message)

(defvar prot-display-graphic-p (display-graphic-p)
  "When non-nil, the display is graphical.")

(defun prot-emacs-gnome-prefers-dark-p ()
  "Return non-nil if GNOME color-scheme is set to dark."
  (string-match-p
   "dark"
   (shell-command-to-string "gsettings get org.gnome.desktop.interface color-scheme")))

(require 'prot-emacs-theme)
(require 'prot-emacs-essentials)
(require 'prot-emacs-modeline)
(require 'prot-emacs-completion)
(require 'prot-emacs-search)
(require 'prot-emacs-dired)
(require 'prot-emacs-window)
(require 'prot-emacs-git)
(require 'prot-emacs-org)
(require 'prot-emacs-langs)
(require 'prot-emacs-email)
(require 'prot-emacs-web)
(require 'prot-emacs-which-key)
(require 'prot-emacs-icons)

;; For those who use my dotfiles and need an easy way to write their
;; own extras on top of what I already load.  The file must exist at
;; ~/.emacs.d/prot-emacs-post-custom.el
;;
;; The purpose of the "post customisations" is to evaluate arbitrary
;; code AFTER loading all my configurations.
(load (locate-user-emacs-file "prot-emacs-post-custom.el") :no-error :no-message)
