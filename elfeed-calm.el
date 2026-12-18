;;; elfeed-calm.el --- Browse Elfeed by feed instead of by timeline  -*- lexical-binding: t; -*-

;; Author: <endisukaj@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (elfeed "4.2.1"))
;; Keywords: news

;; This file is not part of GNU Emacs.

;;; Commentary:

;; An alternative frontend for Elfeed.  `elfeed-calm' opens the Reading
;; Room: one heading per subscribed feed, the most recently published
;; feed first, so that every writer gets the same space regardless of
;; how often they publish.
;;
;; The Reading Room reads the local database only.  It never fetches,
;; and it ignores the filter and result limit of the Elfeed search
;; buffer.
;;
;; Subscriptions are the feeds in `elfeed-feeds'.  An elfeed-protocol
;; account in that list (Fever, ownCloud News and so on) stands for the
;; feeds it has delivered entries for, whose IDs are ACCOUNT::FEED-URL.

;;; Code:

(require 'cl-lib)
(require 'elfeed)

(cl-defstruct (elfeed-calm-group (:constructor elfeed-calm-group-create)
                                 (:copier nil))
  "One subscribed feed as shown in the Reading Room.
FEED-ID is the Elfeed feed ID, TITLE the display title and DATE the
publication time of the feed's newest entry, or nil without entries."
  feed-id title date)

(defun elfeed-calm-groups ()
  "Return a group for every subscribed feed, in Reading Room order.
Feeds with entries come first, the newest latest entry first; feeds
without entries follow.  Ties are broken by feed ID.

A URL in `elfeed-feeds' with a scheme like fever+https is an
elfeed-protocol account, not a feed.  Its feeds are those with stored
entries whose feed ID is ACCOUNT::FEED-URL."
  ;; LATEST maps a feed ID to the date of its newest entry, to nil while
  ;; a subscribed feed has no entry yet, or to `other' when the entries
  ;; belong to no subscription.
  (let ((latest (make-hash-table :test #'equal))
        accounts)
    (dolist (url (elfeed-feed-list t))
      (if (string-match-p "\\`[^:+]+\\+[^:+]+:" url)
          (push url accounts)
        (puthash url nil latest)))
    ;; Visit newest first, so the first entry seen per feed is its newest.
    (elfeed-db-visit (entry)
      (let ((id (elfeed-entry-feed-id entry)))
        (pcase (gethash id latest 'unseen)
          ('nil (puthash id (elfeed-entry-date entry) latest))
          ('unseen
           (puthash id
                    (if (member (car (split-string id "::")) accounts)
                        (elfeed-entry-date entry)
                      'other)
                    latest)))))
    (let ((groups
           (cl-loop for id being the hash-keys of latest using (hash-values date)
                    for feed = (elfeed-db-get-feed id)
                    unless (eq date 'other)
                    collect (elfeed-calm-group-create
                             :feed-id id
                             :title (or (elfeed-meta feed :title)
                                        (elfeed-feed-title feed)
                                        id)
                             :date date)))
          (key (lambda (group) (or (elfeed-calm-group-date group) -1.0e+INF))))
      (sort groups (lambda (a b)
                     (if (= (funcall key a) (funcall key b))
                         (string< (elfeed-calm-group-feed-id a)
                                  (elfeed-calm-group-feed-id b))
                       (> (funcall key a) (funcall key b))))))))

(defun elfeed-calm--redraw (&rest _)
  "Redraw the Reading Room in the current buffer from the database."
  (let ((inhibit-read-only t)
        (groups (elfeed-calm-groups)))
    (erase-buffer)
    (insert "Reading Room\n")
    (unless groups
      (insert "\nNo subscriptions.  Add feed URLs to `elfeed-feeds'.\n"))
    (dolist (group groups)
      (insert "\n" (propertize (concat (elfeed-calm-group-title group) "\n")
                               'elfeed-calm-feed-id
                               (elfeed-calm-group-feed-id group))))
    (goto-char (point-min))))

(define-derived-mode elfeed-calm-mode special-mode "Elfeed-Calm"
  "Major mode for the Elfeed Reading Room.
Each heading line carries its feed ID in the `elfeed-calm-feed-id'
text property."
  (setq-local revert-buffer-function #'elfeed-calm--redraw))

;;;###autoload
(defun elfeed-calm ()
  "Open the Reading Room, which lists subscribed Elfeed feeds by recency."
  (interactive)
  (switch-to-buffer (get-buffer-create "*elfeed-calm*"))
  (unless (derived-mode-p 'elfeed-calm-mode)
    (elfeed-calm-mode))
  (elfeed-calm--redraw))

(provide 'elfeed-calm)
;;; elfeed-calm.el ends here
