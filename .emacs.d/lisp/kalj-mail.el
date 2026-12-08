;;; kalj-mail.el --- Email with mu4e -*- lexical-binding: t -*-

;; Split verbatim from the old ~/.emacs; loaded from ~/.emacs.d/init.el.

;;-----------------------------------------------------------------------------
;; email (mu4e)
;;-----------------------------------------------------------------------------

(require 'cl-lib)

;; get mail addresses
(defvar email-addresses (split-string (with-temp-buffer (insert-file-contents "~/.email_addresses")
                                                        (buffer-string))))
(defun kalj/get-match (key lst)
  (seq-find (lambda (s) (string-match key s)) lst))
(defun kalj/get-email (key)
  (kalj/get-match key email-addresses))

(defvar kalj-mail-address (kalj/get-email "kalj"))
(defvar hpc-mail-address (kalj/get-email "hpc"))
(defvar ubertek-mail-address (kalj/get-email "ubertek"))
(defvar gmail-mail-address (kalj/get-email "k.*gmail"))
(defvar qgmail-mail-address (kalj/get-email "q.*gmail"))

;; set main mail address
(setq user-mail-address gmail-mail-address)

(defvar kalj/mail-inboxes
  '("/main/INBOX" "/ubertek/INBOX" "/hpc/INBOX" "/gmail/INBOX" "/gmail2/INBOX")
  "Inboxes shown by the \"All inboxes\" bookmark.")

(defvar kalj/mail-spam-and-trash
  '("/gmail/[Gmail].Spam" "/gmail2/[Gmail].Spam" "/hpc/Spam"
    "/gmail/[Gmail].Trash" "/gmail2/[Gmail].Trash"
    "/main/Trash" "/hpc/Trash" "/ubertek/Trash")
  "Folders left out of the \"Unread messages\" bookmark.")

(defun kalj/maildir-query (maildirs)
  "Return a mu query matching any of MAILDIRS."
  (mapconcat (lambda (m) (concat "maildir:" m)) maildirs " OR "))

(require 'auth-source)

(defun kalj/smtp-settings (address)
  "Return (SERVER PORT STREAM) for sending mail from ADDRESS.
SERVER and PORT come from the ~/.authinfo line with \"login ADDRESS\"
and an SMTP port (587 or 465), so the server is only set there:
  machine smtp.example.com login ADDRESS port 587 password ...
STREAM follows from the port: SSL for 465, STARTTLS otherwise."
  (let ((entry (car (auth-source-search
                     :user address
                     :port '("587" "465" "submission" "smtps")
                     :require '(:host :port)
                     :max 1))))
    (if (null entry)
        (progn
          (display-warning
           'kalj-mail
           (format "No SMTP server for %s in ~/.authinfo; Emacs will ask when sending"
                   address))
          (list nil 587 'starttls))
      (let* ((port-name (format "%s" (plist-get entry :port)))
             (port (pcase port-name
                     ("submission" 587)
                     ("smtps" 465)
                     (_ (string-to-number port-name)))))
        (list (plist-get entry :host)
              port
              (if (= port 465) 'ssl 'starttls))))))

(cl-defun kalj/mu4e-make-context (name address &key sent drafts trash)
  "Make a mu4e context NAME for ADDRESS.
SENT, DRAFTS and TRASH are maildir paths.  The SMTP server and port
are looked up in ~/.authinfo, see `kalj/smtp-settings'."
  (pcase-let ((`(,smtp-server ,smtp-port ,smtp-stream) (kalj/smtp-settings address)))
   (make-mu4e-context
    :name name
    :enter-func (lambda () (mu4e-message (concat "Entering context " name)))
    :leave-func (lambda () (mu4e-message (concat "Leaving context " name)))
    :match-func (lambda (msg)
                  (when msg
                    (mu4e-message-contact-field-matches
                     msg '(:from :to :cc :bcc) address)))
    :vars `((user-mail-address . ,address)
            (mu4e-sent-folder . ,sent)
            (mu4e-drafts-folder . ,drafts)
            (mu4e-trash-folder . ,trash)
            (smtpmail-smtp-user . ,address)
            (smtpmail-smtp-server . ,smtp-server)
            (smtpmail-stream-type . ,smtp-stream)
            (smtpmail-smtp-service . ,smtp-port)
            (mu4e-user-mail-address-list . (,address))))))

(defun kalj/mu4e-goto-message-maildir ()
  "Show the maildir (folder) that the message at point is in."
  (interactive)
  (let ((maildir (mu4e-message-field (mu4e-message-at-point) :maildir)))
    (mu4e-search (format "maildir:\"%s\"" maildir))))

(use-package mu4e
  :ensure nil
  :bind ("C-c m" . mu4e)
  :config
  (setq mu4e-debug 't
        ;; Sync with mbsync, but only the folders that changed (see
        ;; ~/.mail-sync). Runs in the background every 5 minutes, which picks
        ;; up changes made elsewhere (phone, other machines).
        mu4e-get-mail-command (expand-file-name "~/.mail-sync")
        mu4e-update-interval 300
        mu4e-hide-index-messages t
        ;; mbsync keeps track of messages by file name, so a message moved to
        ;; another folder must get a new file name, or mbsync gets confused.
        mu4e-change-filenames-when-moving t
        mu4e-view-show-addresses t
        mu4e-compose-format-flowed t
        mu4e-headers-include-related nil
        mu4e-attachment-dir (expand-file-name "~/Downloads/")
        mu4e-html2text-command "w3m -T text/html" ;; alternatively "textutil -stdin -format html -convert txt -stdout"

        mu4e-maildir-shortcuts
        '((:maildir "/main/INBOX"    :key ?m)
          (:maildir "/hpc/INBOX"     :key ?h)
          (:maildir "/ubertek/INBOX" :key ?u)
          (:maildir "/gmail/INBOX"   :key ?g)
          (:maildir "/gmail2/INBOX"  :key ?q))

        mu4e-headers-fields
        '((:human-date . 12)
          (:flags . 6)
          (:mailing-list . 10)
          (:maildir . 20)
          (:from-or-to . 24)
          (:subject))

        mu4e-bookmarks
        `(( :name  "Unread messages (excl. spam & trash)"
                   :query ,(concat "flag:unread AND NOT ( "
                                   (kalj/maildir-query kalj/mail-spam-and-trash)
                                   " )")
                   :key ?u)
          ( :name "All inboxes"
                  :query ,(kalj/maildir-query kalj/mail-inboxes)
                  :key ?i)
          ( :name "Today's messages"
                  :query "date:today..now"
                  :key ?t)
          ( :name "Last 7 days"
                  :query "date:7d..now"
                  :hide-unread t
                  :key ?w)
          ( :name "Messages with images"
                  :query "mime:image/*"
                  :key ?p))

        mu4e-context-policy 'pick-first
        mu4e-compose-context-policy 'always-ask
        )
  (setq mu4e-contexts
        (list
         (kalj/mu4e-make-context "main" kalj-mail-address
                                 :sent "/main/Sent"
                                 :drafts "/main/Drafts"
                                 :trash "/main/Trash")
         (kalj/mu4e-make-context "ubertek" ubertek-mail-address
                                 :sent "/ubertek/Sent"
                                 :drafts "/ubertek/Drafts"
                                 :trash "/ubertek/Trash")
         (kalj/mu4e-make-context "hpc" hpc-mail-address
                                 :sent "/hpc/Sent"
                                 :drafts "/hpc/Drafts"
                                 :trash "/hpc/Trash")
         (kalj/mu4e-make-context "gmail" gmail-mail-address
                                 :sent "/gmail/[Gmail].Sent Mail"
                                 :drafts "/gmail/[Gmail].Drafts"
                                 :trash "/gmail/[Gmail].Trash")
         (kalj/mu4e-make-context "qgmail" qgmail-mail-address
                                 :sent "/gmail2/[Gmail].Sent Mail"
                                 :drafts "/gmail2/[Gmail].Drafts"
                                 :trash "/gmail2/[Gmail].Trash")))

  ;; Push mail: while mu4e runs, it keeps "~/.mail-sync --watch" running as a
  ;; subprocess. The watcher keeps a connection to each inbox (IMAP IDLE),
  ;; syncs as soon as mail arrives and then prints "reindex", on which mu4e
  ;; re-indexes, so new mail shows up within seconds. The watcher stops when
  ;; mu4e is quit or Emacs exits. Its output is in the buffer
  ;; " *mail-sync-watch*" (with a leading space).
  (defvar kalj/mail-watch-process nil)
  (defvar kalj/mail-watch-partial "")
  (defvar kalj/mail-watch-index-timer nil)

  (defun kalj/mail-watch-filter (proc output)
    (when (buffer-live-p (process-buffer proc))
      (with-current-buffer (process-buffer proc)
        (save-excursion
          (goto-char (point-max))
          (insert output))))
    ;; Output can arrive in pieces; only look at complete lines.
    (let* ((lines (split-string (concat kalj/mail-watch-partial output) "\n")))
      (setq kalj/mail-watch-partial (car (last lines)))
      (when (member "reindex" (butlast lines))
        ;; Several accounts may report at once: re-index once, shortly after.
        (when (timerp kalj/mail-watch-index-timer)
          (cancel-timer kalj/mail-watch-index-timer))
        (setq kalj/mail-watch-index-timer
              (run-with-timer 1 nil #'mu4e-update-index)))))

  (defun kalj/mail-watch-start (&rest _)
    (unless (process-live-p kalj/mail-watch-process)
      (setq kalj/mail-watch-partial ""
            kalj/mail-watch-process
            (make-process :name "mail-sync-watch"
                          :buffer (get-buffer-create " *mail-sync-watch*")
                          :command (list (expand-file-name "~/.mail-sync") "--watch")
                          :filter #'kalj/mail-watch-filter
                          :noquery t))))

  (defun kalj/mail-watch-stop (&rest _)
    (when (process-live-p kalj/mail-watch-process)
      (delete-process kalj/mail-watch-process)))

  (advice-add 'mu4e :after #'kalj/mail-watch-start)
  (add-hook 'mu4e-main-mode-hook #'kalj/mail-watch-start)
  (advice-add 'mu4e-quit :after #'kalj/mail-watch-stop)

  ;; After moving, deleting or flagging messages (x), sync in the background
  ;; so the changes reach the server within seconds. The short delay lets
  ;; several x in a row end up in one sync.
  (defvar kalj/mu4e-sync-timer nil)
  (defun kalj/mu4e-sync-soon (&rest _)
    (when (timerp kalj/mu4e-sync-timer)
      (cancel-timer kalj/mu4e-sync-timer))
    (setq kalj/mu4e-sync-timer
          (run-with-timer 2 nil #'mu4e-update-mail-and-index t)))
  (advice-add 'mu4e-mark-execute-all :after #'kalj/mu4e-sync-soon)

  ;; gJ opens the folder of the message at point, in the message list and in
  ;; the message view. (J, from evil-collection, asks which folder to open.)
  (evil-define-key 'normal mu4e-headers-mode-map "gJ" #'kalj/mu4e-goto-message-maildir)
  (evil-define-key 'normal mu4e-view-mode-map "gJ" #'kalj/mu4e-goto-message-maildir)

  (defun mu4e-message-contact-field-matches-me-current (msg cfield)
    (cl-find-if (lambda (cell) (mu4e-current-personal-address-p (cdr cell)))
                (mu4e-message-field msg cfield)))

  (defun mu4e-current-personal-address-p (addr)
    (when addr
      (if
          (string-match "/\\(.*\\)/" user-mail-address)
          (let ((rx (match-string 1 user-mail-address))
                (case-fold-search t))
            (if (string-match rx addr) t nil))
        (eq t (compare-strings addr nil nil user-mail-address nil nil 'case-insensitive)))
      ))

  (defun mu4e~draft-reply-construct-recipients (origmsg)
    "Determine the to/cc recipients for a reply message."
    (let* ((reply-to-self (mu4e-message-contact-field-matches-me-current origmsg :from))
           ;; reply-to-self implies reply-all
           (reply-all (or reply-to-self
                          (eq mu4e-compose-reply-recipients 'all)
                          (and (not (eq mu4e-compose-reply-recipients 'sender))
                               (mu4e~draft-reply-all-p origmsg)))))
      (progn
        (message (format "reply-to-self: %s" reply-to-self))
        (concat
         (if reply-to-self
             ;; When we're replying to ourselves, simply keep the same headers.
             (concat
              (mu4e~draft-header "To" (mu4e~draft-recipients-list-to-string
                                       (mu4e-message-field origmsg :to)))
              (mu4e~draft-header "Cc" (mu4e~draft-recipients-list-to-string
                                       (mu4e-message-field origmsg :cc))))

           ;; if there's no-one in To, copy the CC-list
           (if (zerop (length (mu4e~draft-create-to-lst origmsg)))
               (mu4e~draft-header "To" (mu4e~draft-recipients-construct
                                        :cc origmsg reply-all))
             ;; otherwise...
             (concat
              (mu4e~draft-header "To" (mu4e~draft-recipients-construct :to origmsg))
              (mu4e~draft-header "Cc" (mu4e~draft-recipients-construct :cc origmsg reply-all)))))))))
  )

(use-package smtpmail
  :ensure nil
  :defer t
  :config
  (setq smtpmail-debug-info t
        smtpmail-warn-about-unknown-extensions t))

(use-package message
  :ensure nil
  :defer t
  :config
  (setq message-send-mail-function 'smtpmail-send-it
        message-kill-buffer-on-exit t))

(provide 'kalj-mail)
;;; kalj-mail.el ends here
