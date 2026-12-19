;; -*- lexical-binding: t; -*-
(require 'request)
;; Used for exporting org to markdown format
(require 'ox-gfm)
(require 'cl)
(require 's)

(defvar zulip-rc-directory "~/.config/zuliprc.d"
  "Directory where zuliprc files for realms are stored")

(defun zulip--create-auth-header (email token)
  (format "Basic %s" (base64-encode-string
                      (format "%s:%s" email token))))

(defun zulip--get-config-path (realm)
  (expand-file-name realm zulip-rc-directory))

(defun zulip--completing-read (prompt collection)
  "Like `completing-read' (with REQUIRE-MATCH), but resolves to a
clean Ivy caller regardless of how the enclosing command was
invoked. Necessary because these calls run inside `request.el'
async :success callbacks (process filters, not a fresh command
dispatch) -- so `this-command', which `ivy-completing-read' uses to
pick a caller for display-transformer lookup, may still be whatever
it was left as after the command was originally invoked. If that was
`M-x' (`counsel-M-x'), Doom's `counsel-M-x' display transformer gets
pulled in for what's actually a plain string list: its
`counsel-M-x-transformer' checks `(symbolp alias)' to decide whether
to show an alias target, but `nil' is itself a symbol, so any
ordinary candidate with no function definition still passes that
check and gets \" (nil)\" appended."
  (let ((this-command 'zulip--completing-read))
    (completing-read prompt collection nil t)))

(defun zulip--parse-config (path)
  (with-current-buffer (find-file-noselect path)
    (let (email token)
      (goto-char (point-min))
      (re-search-forward "^email=")
      (setq email (buffer-substring (point) (line-end-position)))
      (re-search-forward "^key=")
      (setq token (buffer-substring (point) (line-end-position)))
      `(,email ,token))))

(defun zulip-send-message (realm email token stream topic message &optional type success-hook)
  "Send a MESSAGE to a given REALM, STREAM & TOPIC.

Uses EMAIL and TOKEN credentials."
  (let ((url (format "https://%s/api/v1/messages" realm)))
    (request
      url
      :type "POST"
      :data `(("type" . ,(or type "stream"))
              ("to" . ,stream)
              ("subject" . ,topic)
              ("content" . ,message))
      :headers `(("Authorization" . ,(zulip--create-auth-header email token)))
      :parser 'json-read
      :success success-hook)))

(defun zulip-update-message (realm email token message-id message &optional success-hook)
  "Update a message with new content"
  (let ((url (format "https://%s/api/v1/messages/%s" realm message-id)))
    (request
      url
      :type "PATCH"
      :data `(("content" . ,message))
      :headers `(("Authorization" . ,(zulip--create-auth-header email token)))
      :parser 'json-read
      :success success-hook)))

(defun zulip-get-messages (realm email token num_before num_after &optional anchor success-hook)
  "Get messages"
  (let* ((params `(("num_before" ,num_before)
                   ("num_after" ,num_after)
                   ,(if anchor
                        `("anchor" ,anchor)
                      `("use_first_unread_anchor" "true"))))
         (query-string (url-build-query-string params))
         (url (format "https://%s/api/v1/messages?%s" realm query-string)))
    (request
      url
      :type "GET"
      :headers `(("Authorization" . ,(zulip--create-auth-header email token)))
      :parser 'json-read
      :success success-hook)))

(defun zulip-get-all-streams (realm email token &optional success-hook)
  "Get all streams for the realm"
  (let ((url (format "https://%s/api/v1/streams" realm)))
    (request
      url
      :type "GET"
      :headers `(("Authorization" . ,(zulip--create-auth-header email token)))
      :parser 'json-read
      :success success-hook)))

(defun zulip-get-stream-id (realm email token stream-name &optional success-hook)
  "Get stream id using the name"
  (let ((url (format "https://%s/api/v1/get_stream_id?stream=%s"
                     realm
                     (url-hexify-string stream-name))))
    (request
      url
      :type "GET"
      :headers `(("Authorization" . ,(zulip--create-auth-header email token)))
      :parser 'json-read
      :success success-hook)))

(defun zulip-get-stream-topics (realm email token stream-id &optional success-hook)
  "Get topics for a stream"
  (let ((url (format "https://%s/api/v1/users/me/%s/topics" realm stream-id)))
    (request
      url
      :type "GET"
      :headers `(("Authorization" . ,(zulip--create-auth-header email token)))
      :parser 'json-read
      :success success-hook)))

(defun zulip-get-users (realm email token &optional success-hook)
  "Get all users"
  (let ((url (format "https://%s/api/v1/users" realm)))
    (request
      url
      :type "GET"
      :headers `(("Authorization" . ,(zulip--create-auth-header email token)))
      :parser 'json-read
      :success success-hook)))

;; Org specific helpers

(defun zulip-org-get-subtree-content ()
  "The subtree at point as GitHub-flavoured Markdown, for Zulip.
Exported as a string, so no buffer or window changes: this also runs
from `request.el' callbacks."
  (let ((org-export-with-toc nil)
        (org-export-with-sub-superscripts nil))
    (replace-regexp-in-string "\\\\\\([*#_]\\)" "\\1"
                              (org-no-properties (org-export-as 'gfm t t)))))

(defun zulip-org-send-message-subtree ()
  (let* ((realm (org-entry-get (point) "ZULIP_REALM"))
         (config-path (zulip--get-config-path realm))
         (auth (zulip--parse-config config-path))
         (email (car auth))
         (token (cadr auth))
         (stream (org-entry-get (point) "ZULIP_STREAM"))
         (send-to (org-entry-get (point) "ZULIP_SEND_TO"))
         (to (or send-to stream))
         (type (if send-to "private" "stream"))
         (topic (org-entry-get (point) "ZULIP_TOPIC"))
         (message (zulip-org-get-subtree-content))
         (marker (point-marker)))
    (zulip-send-message realm email token to topic message type
                        (cl-function
                         (lambda (&key data &allow-other-keys)
                           (org-with-point-at marker
                             (zulip-org-send-success-hook :data data)))))))

(defun zulip-org-update-message-subtree ()
  (let* ((realm (org-entry-get (point) "ZULIP_REALM"))
         (config-path (zulip--get-config-path realm))
         (auth (zulip--parse-config config-path))
         (email (car auth))
         (token (cadr auth))
         (message-id (org-entry-get (point) "ZULIP_MESSAGE_ID"))
         (message (zulip-org-get-subtree-content)))
    (zulip-update-message realm email token message-id message #'zulip-org-update-success-hook)))

;;;###autoload
(defun zulip-org-dwim-subtree ()
  (interactive)
  (let* ((message-id (org-entry-get (point) "ZULIP_MESSAGE_ID")))
    (if message-id
        (zulip-org-update-message-subtree)
      (zulip-org-send-message-subtree))))

(cl-defun zulip-org-send-success-hook (&key data &allow-other-keys)
  (let ((id (cdr (assoc 'id data))))
    (org-set-property "ZULIP_MESSAGE_ID" (number-to-string id)))
  (message "Successfully posted message."))

(cl-defun zulip-org-update-success-hook (&key data &allow-other-keys)
  (message "Successfully updated message."))

;;; realms

(defun zulip--select-realm ()
  (zulip--completing-read "Realm: " (directory-files zulip-rc-directory nil "\\`[^.]")))

;;;###autoload
(defun zulip-org-set-realm-subtree ()
  (interactive)
  (org-set-property "ZULIP_REALM" (zulip--select-realm)))

;;; streams

;;;###autoload
(defun zulip-org-set-stream-subtree ()
  (interactive)
  (let* ((realm (org-entry-get (point) "ZULIP_REALM"))
         (config-path (zulip--get-config-path realm))
         (auth (zulip--parse-config config-path))
         (email (car auth))
         (token (cadr auth)))
    (zulip-get-all-streams realm email token #'zulip-org-set-stream-hook)))

(cl-defun zulip-org-set-stream-hook (&key data &allow-other-keys)
  (let* ((streams (cdr (assoc 'streams data)))
         (names (mapcar (lambda (stream) (cdr (assoc 'name stream))) streams))
         (stream (zulip--completing-read "Stream: " names)))
    (org-set-property "ZULIP_STREAM" stream)))

;;;###autoload
(defun zulip-org-insert-stream-name ()
  (interactive)
  (let* ((realm (org-entry-get (point) "ZULIP_REALM"))
         (config-path (zulip--get-config-path realm))
         (auth (zulip--parse-config config-path))
         (email (car auth))
         (token (cadr auth)))
    (zulip-get-all-streams realm email token #'zulip-org-insert-stream-name-hook)))

(cl-defun zulip-org-insert-stream-name-hook (&key data &allow-other-keys)
  (let* ((streams (cdr (assoc 'streams data)))
         (names (mapcar (lambda (stream) (cdr (assoc 'name stream))) streams))
         (stream (zulip--completing-read "Stream: " names)))
    (insert (format "#**%s**" stream))))

;;;###autoload
(defun zulip-org-set-send-to-subtree ()
  (interactive)
  (let* ((realm (org-entry-get (point) "ZULIP_REALM"))
         (config-path (zulip--get-config-path realm))
         (auth (zulip--parse-config config-path))
         (email (car auth))
         (token (cadr auth)))
    (zulip-get-users realm email token #'zulip-org-set-send-to-hook)))

(cl-defun zulip-org-set-send-to-hook (&key data &allow-other-keys)
  (let* ((users (cdr (assoc 'members data)))
         (names (mapcar (lambda (user) (cons (cdr (assoc 'full_name user))
                                             (cdr (assoc 'email user))))
                        users))
         (user (zulip--completing-read "User: " names))
         (email (cdr (assoc user names))))
    (org-set-property "ZULIP_SEND_TO" email)))

;;; topics

;;;###autoload
(defun zulip-org-set-topic-subtree ()
  (interactive)
  (let* ((realm (org-entry-get (point) "ZULIP_REALM"))
         (config-path (zulip--get-config-path realm))
         (auth (zulip--parse-config config-path))
         (email (car auth))
         (token (cadr auth))
         (stream (org-entry-get (point) "ZULIP_STREAM")))
    (zulip-get-stream-id realm email token stream #'zulip-org-get-stream-id-hook)))

;;;###autoload
(defun zulip-org-set-topic-subtree-from-headline ()
  (interactive)
  (let* ((heading (org-get-heading t t t t)))
    (org-set-property "ZULIP_TOPIC" heading)))

(cl-defun zulip-org-get-stream-id-hook (&key data &allow-other-keys)
  (let* ((stream-id (cdr (assoc 'stream_id data)))
         (realm (org-entry-get (point) "ZULIP_REALM"))
         (config-path (zulip--get-config-path realm))
         (auth (zulip--parse-config config-path))
         (email (car auth))
         (token (cadr auth)))
    (zulip-get-stream-topics realm email token stream-id #'zulip-org-stream-topics-hook)))

(cl-defun zulip-org-stream-topics-hook (&key data &allow-other-keys)
  (let* ((topics (cdr (assoc 'topics data)))
         (names (mapcar (lambda (topic) (cdr (assoc 'name topic))) topics))
         (topic (zulip--completing-read "Topic: " names)))
    (org-set-property "ZULIP_TOPIC" topic)))

;;; users

;;;###autoload
(defun zulip-org-insert-mention ()
  (interactive)
  (let* ((realm (org-entry-get (point) "ZULIP_REALM"))
         (config-path (zulip--get-config-path realm))
         (auth (zulip--parse-config config-path))
         (email (car auth))
         (token (cadr auth)))
    (zulip-get-users realm email token #'zulip-org-insert-mention-hook)))

(cl-defun zulip-org-insert-mention-hook (&key data &allow-other-keys)
  (let* ((users (cdr (assoc 'members data)))
         (names (mapcar (lambda (user) (cdr (assoc 'full_name user))) users))
         (user (zulip--completing-read "User: " names)))
    (insert (format "@**%s**" user))))

;; subtree from url

;;;###autoload
(defun zulip-org-set-subtree-properties-from-url (url)
  (interactive "sURL: ")
  (let* ((parsed-url (url-generic-parse-url url))
         (realm (url-host parsed-url))
         (config-path (zulip--get-config-path realm))
         (auth (zulip--parse-config config-path))
         (email (car auth))
         (token (cadr auth))
         (target (s-split "/" (url-target parsed-url)))
         (message-id (nth 6 target)))
    (org-set-property "ZULIP_REALM" realm)
    (when message-id
      (zulip-get-messages realm email token 0 0 message-id #'zulip-org-set-subtree-properties-hook))))

(cl-defun zulip-org-set-subtree-properties-hook (&key data &allow-other-keys)
  (let* ((messages (cdr (assoc 'messages data)))
         (message (aref messages 0))
         (stream (cdr (assoc 'display_recipient message)))
         (topic (cdr (assoc 'subject message)))
         (message-id (cdr (assoc 'id message))))
    (org-set-property "ZULIP_STREAM" stream)
    (org-set-property "ZULIP_TOPIC" topic)
    (org-set-property "ZULIP_MESSAGE_ID" (number-to-string message-id))))

;;; destination wizard

;;;###autoload
(defun zulip-org-set-destination-subtree ()
  "Interactively set up where this subtree's Zulip message will be
sent: realm, then either a stream + topic or a private-message
recipient, prompting for each in turn as each prior choice's data
comes back from the API. A guided version of calling
`zulip-org-set-realm-subtree' followed by either
`zulip-org-set-stream-subtree' + `zulip-org-set-topic-subtree', or
`zulip-org-set-send-to-subtree', one at a time by hand.

The properties go on the subtree at point when this is called, even
if point has moved by the time the API answers."
  (interactive)
  (let* ((marker (point-marker))
         (realm (zulip--select-realm))
         (config-path (zulip--get-config-path realm))
         (auth (zulip--parse-config config-path))
         (email (car auth))
         (token (cadr auth))
         (type (zulip--completing-read "Message type: " '("Stream" "Private"))))
    (org-with-point-at marker (org-set-property "ZULIP_REALM" realm))
    (cl-labels
        ((topic-step (&key data &allow-other-keys)
           (let* ((topics (cdr (assoc 'topics data)))
                  (names (mapcar (lambda (topic) (cdr (assoc 'name topic))) topics))
                  (topic (zulip--completing-read "Topic: " names)))
             (org-with-point-at marker (org-set-property "ZULIP_TOPIC" topic))))
         (stream-id-step (&key data &allow-other-keys)
           (let ((stream-id (cdr (assoc 'stream_id data))))
             (zulip-get-stream-topics realm email token stream-id #'topic-step)))
         (stream-step (&key data &allow-other-keys)
           (let* ((streams (cdr (assoc 'streams data)))
                  (names (mapcar (lambda (stream) (cdr (assoc 'name stream))) streams))
                  (stream (zulip--completing-read "Stream: " names)))
             (org-with-point-at marker (org-set-property "ZULIP_STREAM" stream))
             (zulip-get-stream-id realm email token stream #'stream-id-step)))
         (user-step (&key data &allow-other-keys)
           (let* ((users (cdr (assoc 'members data)))
                  (names (mapcar (lambda (user) (cons (cdr (assoc 'full_name user))
                                                      (cdr (assoc 'email user))))
                                 users))
                  (user (zulip--completing-read "User: " names))
                  (user-email (cdr (assoc user names))))
             (org-with-point-at marker (org-set-property "ZULIP_SEND_TO" user-email)))))
      (if (string= type "Stream")
          (zulip-get-all-streams realm email token #'stream-step)
        (zulip-get-users realm email token #'user-step)))))

(provide 'zulip-helpers)
