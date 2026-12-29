;;;; File with authentication credentials (`auth-source')
(prot-emacs-configure
  (setq auth-sources '("~/.authinfo.gpg")
        user-full-name "Protesilaos"
        user-mail-address "prot@protesilaos.com"))

;;;; Encryption settings (`mm-encode' and `mml-sec')
(prot-emacs-configure
  (setq mm-encrypt-option nil ; use 'guided for both if you need more control
        mm-sign-option nil)

  (setq mml-secure-openpgp-encrypt-to-self t
        mml-secure-openpgp-sign-with-sender t
        mml-secure-smime-encrypt-to-self t
        mml-secure-smime-sign-with-sender t)

;;;; Message composition (`message')

  (setq message-generate-new-buffers 'unique)
  (setq message-generate-headers-first t)
  (add-hook 'message-setup-hook #'message-sort-headers)

  (setq mail-user-agent 'message-user-agent
        message-mail-user-agent t) ; use `mail-user-agent'
  (setq mail-header-separator "--message body below--")
  (setq compose-mail-user-agent-warnings nil)
  (setq message-signature "Protesilaos\nhttps://protesilaos.com\n"
        mail-signature message-signature)
  (setq message-citation-line-function #'message-insert-formatted-citation-line)
  (setq message-elide-ellipsis "\n> [... %l lines elided]\n")
  (setq message-citation-line-format (concat "> From: %f\n"
                                             "> Date: %a, %e %b %Y %T %z\n"
                                             ">")
        message-ignored-cited-headers "") ; default is "." for all headers

  (setq message-confirm-send nil)
  (setq message-allow-no-recipients 'never)
  (setq message-kill-buffer-on-exit t)
  ;; (add-to-list 'mm-body-charset-encoding-alist '(utf-8 . base64))
  (setq message-forward-as-mime t)
  (setq message-wide-reply-confirm-recipients nil)

  ;; too close to C-c C-e and not useful
  (with-eval-after-load 'message
    (define-key message-mode-map (kbd "C-c C-d") nil)))

;;;; Add attachments from Dired (`gnus-dired' does not require `gnus')
(prot-emacs-configure
  (add-hook 'dired-mode-hook #'turn-on-gnus-dired-mode))

;;;; `sendmail' (mail transfer agent)
(prot-emacs-configure
  (with-eval-after-load 'message
    (if (executable-find "gmi")
        (setq send-mail-function #'message-send-mail-with-sendmail
              sendmail-program (executable-find "gmi")
              message-send-mail-function #'message-send-mail-with-sendmail
              message-sendmail-extra-arguments '("send" "-q" "-t" "-C" "/home/prot/.mail/workspace")
              message-sendmail-f-is-evil t)
      (setq send-mail-function #'smtpmail-send-it
            smtpmail-smtp-server "mail.gandi.net"
            smtpmail-smtp-service 587
            smtpmail-stream-type 'starttls))))

(when (executable-find "notmuch")
  (require 'prot-emacs-notmuch))

(provide 'prot-emacs-email)
