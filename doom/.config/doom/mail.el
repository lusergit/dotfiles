;;; mail.el -*- lexical-binding: t; -*-

(setq user-full-name "Luca"
      user-mail-address "luca@luser.fr")

(after! mu4e
  (set-email-account! "luser"
    '((mu4e-sent-folder   . "/luser/Sent")
      (mu4e-drafts-folder . "/luser/Drafts")
      (mu4e-trash-folder  . "/luser/Trash")
      (mu4e-refile-folder . "/luser/Archive")
      (user-mail-address  . "luca@luser.fr"))
    t)

  (setq mu4e-change-filenames-when-moving t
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
  ;; keep line breaks as typed
  (setq org-msg-options (concat org-msg-options " \\n:t"))
  ;; use mail-style.css if you have exported one
  (let ((css (expand-file-name "mail-style.css" doom-user-dir)))
    (when (file-exists-p css)
      (setq org-msg-enforce-css css))))

(defun my/mail-insert-signature ()
  "Insert my sign-off at point."
  (interactive)
  (insert "Kind regards,\nLuca"))

(map! :after org-msg
      :map org-msg-edit-mode-map
      "C-c s" #'my/mail-insert-signature)

(map! :after mu4e
      :map mu4e-compose-mode-map
      "C-c s" #'my/mail-insert-signature)
