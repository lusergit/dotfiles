;;; $DOOMDIR/+email.el -*- lexical-binding: t; -*-

(setq user-full-name "Luca"
      user-mail-address "luca@luser.fr")

(add-to-list 'load-path "/usr/share/emacs/site-lisp/mu4e")
(after! mu4e
  (set-email-account! "luser"
                      '((mu4e-sent-folder   . "/luser/Sent")
                        (mu4e-drafts-folder . "/luser/Drafts")
                        (mu4e-trash-folder  . "/luser/Trash")
                        (mu4e-refile-folder . "/luser/Archive")
                        (user-mail-address  . "luca@luser.fr"))
                      t)

  (setq mu4e-change-filenames-when-moving t  ; needed for mbsync
        sendmail-program (executable-find "msmtp")
        send-mail-function #'sendmail-send-it
        message-send-mail-function #'message-send-mail-with-sendmail
        message-sendmail-f-is-evil t
        message-sendmail-extra-arguments '("--read-envelope-from"))

  ;; move to Trash without the "deleted" flag, so mbsync doesn't purge it
  (setf (plist-get (alist-get 'trash mu4e-marks) :action)
        (lambda (docid _msg target)
          (mu4e--server-move docid (mu4e--mark-check-target target) "-N"))))

(after! org-msg
  ;; use a monospace font in the HTML that gets sent
  (dolist (rule org-msg-enforce-css)
    (when-let ((font (assq 'font-family (nth 2 rule))))
      (setcdr font "monospace")))

  ;; keep line breaks as you type them
  (setq org-msg-options (concat org-msg-options " \\n:t")))
