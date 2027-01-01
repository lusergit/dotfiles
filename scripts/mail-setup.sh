#!/usr/bin/env bash
# Set up mbsync + msmtp + pass + mu (for Doom Emacs mu4e) with an OVH mailbox.
# Safe to re-run: existing config files are left untouched.
set -euo pipefail

EMAIL="luca@luser.fr"
NAME="Luca"
ACCOUNT="luser"
IMAP_HOST="imap.mail.ovh.net"
SMTP_HOST="smtp.mail.ovh.net"
MAILDIR="$HOME/.mail"

say()  { printf '\n==> %s\n' "$*"; }
die()  { printf 'Error: %s\n' "$*" >&2; exit 1; }
have() { command -v "$1" >/dev/null 2>&1; }

# Write stdin to $1, unless the file already exists.
write_new() {
  if [ -e "$1" ]; then
    echo "Keeping existing $1"
    cat >/dev/null
  else
    mkdir -p "$(dirname "$1")"
    (umask 077; cat >"$1")
    echo "Created $1"
  fi
}

[ "$(id -u)" -ne 0 ] || die "run this as your normal user, not with sudo"

# ---------------------------------------------------------------- packages
say "Installing packages"
if have mbsync && have msmtp && have pass && have gpg && have mu; then
  echo "All tools are already installed"
elif have apt-get; then
  sudo apt-get update
  sudo apt-get install -y isync msmtp pass gnupg maildir-utils mu4e
elif have dnf; then
  sudo dnf install -y isync msmtp pass gnupg2 maildir-utils
elif have pacman; then
  sudo pacman -S --needed isync msmtp pass gnupg
  if ! have mu; then
    if have yay; then yay -S --needed mu
    elif have paru; then paru -S --needed mu
    else die "install 'mu' from the AUR, then run this script again"
    fi
  fi
elif have brew; then
  brew install isync msmtp pass gnupg mu
else
  die "unknown package manager: install isync, msmtp, pass, gnupg and mu by hand"
fi

# ---------------------------------------------------------------- password
say "Setting up pass"
GPG_TTY="$(tty || true)"
export GPG_TTY
STORE="${PASSWORD_STORE_DIR:-$HOME/.password-store}"

key_fpr() {
  { gpg --list-secret-keys --with-colons "<$EMAIL>" 2>/dev/null || true; } |
    awk -F: '$1 == "fpr" && !found { print $10; found = 1 }'
}

if [ ! -f "$STORE/.gpg-id" ]; then
  if [ -z "$(key_fpr)" ]; then
    echo "No GPG key for $EMAIL yet. Use that address when asked."
    gpg --full-generate-key
  fi
  FPR="$(key_fpr)"
  [ -n "$FPR" ] || die "no GPG key found for $EMAIL"
  pass init "$FPR"
fi

if [ -f "$STORE/mail/$ACCOUNT.gpg" ]; then
  echo "Password mail/$ACCOUNT already stored"
else
  echo "Enter the password of the mailbox $EMAIL"
  pass insert "mail/$ACCOUNT"
fi

# ---------------------------------------------------------------- mbsync
say "Configuring mbsync"
# isync older than 1.5 calls this option SSLType
VERSION="$(mbsync --version 2>&1 | awk '!v { v = $NF } END { print v }')"
TLS_KEY="TLSType"
if [ "$(printf '%s\n1.5.0\n' "$VERSION" | sort -V | head -n1)" != "1.5.0" ]; then
  TLS_KEY="SSLType"
fi

write_new "$HOME/.mbsyncrc" <<EOF
IMAPAccount $ACCOUNT
Host $IMAP_HOST
Port 993
User $EMAIL
PassCmd "pass show mail/$ACCOUNT"
$TLS_KEY IMAPS

IMAPStore $ACCOUNT-remote
Account $ACCOUNT

MaildirStore $ACCOUNT-local
Path $MAILDIR/$ACCOUNT/
Inbox $MAILDIR/$ACCOUNT/Inbox
SubFolders Verbatim

Channel $ACCOUNT
Far :$ACCOUNT-remote:
Near :$ACCOUNT-local:
Patterns * !Contacts !"Emailed Contacts" !Chats
Create Both
Expunge Both
SyncState *
EOF

# ---------------------------------------------------------------- msmtp
say "Configuring msmtp"
write_new "$HOME/.msmtprc" <<EOF
defaults
auth on
tls on
logfile ~/.msmtp.log

account $ACCOUNT
host $SMTP_HOST
port 465
tls_starttls off
from $EMAIL
user $EMAIL
passwordeval "pass show mail/$ACCOUNT"

account default : $ACCOUNT
EOF
chmod 600 "$HOME/.msmtprc"

# ---------------------------------------------------------------- sync, index
say "Downloading mail (the first run can take a while)"
mkdir -p "$MAILDIR/$ACCOUNT"
mbsync -a

say "Indexing with mu"
if ! mu info >/dev/null 2>&1; then
  mu init --maildir="$MAILDIR" --my-address="$EMAIL"
fi
mu index || echo "Indexing failed. If Emacs has mu4e open, quit it and run: mu index"

# ---------------------------------------------------------------- Doom
say "Writing the Doom mail config"
if [ -z "${DOOMDIR:-}" ]; then
  if [ -d "$HOME/.config/doom" ]; then DOOMDIR="$HOME/.config/doom"
  else DOOMDIR="$HOME/.doom.d"
  fi
fi

write_new "$DOOMDIR/mail.el" <<EOF
;;; mail.el -*- lexical-binding: t; -*-

(setq user-full-name "$NAME"
      user-mail-address "$EMAIL")

(after! mu4e
  (set-email-account! "$ACCOUNT"
    '((mu4e-sent-folder   . "/$ACCOUNT/Sent")
      (mu4e-drafts-folder . "/$ACCOUNT/Drafts")
      (mu4e-trash-folder  . "/$ACCOUNT/Trash")
      (mu4e-refile-folder . "/$ACCOUNT/Archive")
      (user-mail-address  . "$EMAIL"))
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
  (setq org-msg-options (concat org-msg-options " \\\\n:t"))
  ;; use mail-style.css if you have exported one
  (let ((css (expand-file-name "mail-style.css" doom-user-dir)))
    (when (file-exists-p css)
      (setq org-msg-enforce-css css))))

(defun my/mail-insert-signature ()
  "Insert my sign-off at point."
  (interactive)
  (insert "Kind regards,\n$NAME"))

(map! :after org-msg
      :map org-msg-edit-mode-map
      "C-c s" #'my/mail-insert-signature)

(map! :after mu4e
      :map mu4e-compose-mode-map
      "C-c s" #'my/mail-insert-signature)
EOF

say "Done. Remaining manual steps"
cat <<EOF
1. In $DOOMDIR/init.el, under :email, enable:   (mu4e +org)
2. In $DOOMDIR/config.el, remove any older mail settings and add:   (load! "mail")
3. Run 'doom sync' and restart Emacs.
4. Test sending:
   printf 'Subject: test\n\nhello\n' | msmtp $EMAIL
EOF
