;;; elfeed-calm.el --- Browse Elfeed by feed instead of by timeline  -*- lexical-binding: t; -*-

;; Author: <endisukaj@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (elfeed "4.2.1"))
;; Keywords: news

;; This file is not part of GNU Emacs.

;;; Commentary:

;; An alternative frontend for Elfeed.  `elfeed-calm' opens the Reading
;; Room: one heading per subscribed feed, the most recently published
;; feed first, each followed by the feed's latest articles, so that
;; every writer gets the same space regardless of how often they
;; publish.  Each heading shows how long ago the feed last published,
;; and read articles stay in place, dimmed.  The view counts no unread
;; articles.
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

(defgroup elfeed-calm nil
  "Browse Elfeed by feed instead of by timeline."
  :group 'elfeed)

(defcustom elfeed-calm-articles-per-feed 3
  "Number of a feed's newest articles listed under its heading."
  :type 'natnum)

(defface elfeed-calm-title '((t :inherit bold :height 1.2))
  "Face for the Reading Room title line.")

(defface elfeed-calm-feed-heading '((t :inherit bold))
  "Face for a feed's title on its Reading Room heading.")

(defface elfeed-calm-age '((t :inherit shadow))
  "Face for how long ago a feed last published, on its heading.")

(defface elfeed-calm-read-article '((t :inherit shadow))
  "Face for the title of a read article in the Reading Room.")

(cl-defstruct (elfeed-calm-group (:constructor elfeed-calm-group-create)
                                 (:copier nil))
  "One subscribed feed as shown in the Reading Room.
FEED-ID is the Elfeed feed ID, TITLE the display title and DATE the
publication time of the feed's newest entry, or nil without entries.
ENTRIES are the feed's newest `elfeed-calm-articles-per-feed' entries,
newest first."
  feed-id title date entries)

(defun elfeed-calm-groups ()
  "Return a group for every subscribed feed, in Reading Room order.
Feeds with entries come first, the newest latest entry first; feeds
without entries follow.  Ties are broken by feed ID.

A URL in `elfeed-feeds' with a scheme like fever+https is an
elfeed-protocol account, not a feed.  Its feeds are those with stored
entries whose feed ID is ACCOUNT::FEED-URL."
  ;; GROUPS maps a feed ID to its group, or to nil when the feed's
  ;; entries belong to no subscription.
  (let ((groups (make-hash-table :test #'equal))
        accounts)
    (dolist (url (elfeed-feed-list t))
      (if (string-match-p "\\`[^:+]+\\+[^:+]+:" url)
          (push url accounts)
        (puthash url (elfeed-calm-group-create :feed-id url) groups)))
    ;; Visit newest first, so the first entry seen per feed is its newest.
    (elfeed-db-visit (entry)
      (let* ((id (elfeed-entry-feed-id entry))
             (group (gethash id groups 'unseen)))
        (when (eq group 'unseen)
          (setq group (puthash id
                               (when (member (car (split-string id "::"))
                                             accounts)
                                 (elfeed-calm-group-create :feed-id id))
                               groups)))
        (when group
          (cl-callf or (elfeed-calm-group-date group) (elfeed-entry-date entry))
          (when (< (length (elfeed-calm-group-entries group))
                   elfeed-calm-articles-per-feed)
            (cl-callf append (elfeed-calm-group-entries group) (list entry))))))
    (let ((groups
           (cl-loop for group being the hash-values of groups
                    when group
                    do (let* ((id (elfeed-calm-group-feed-id group))
                              (feed (elfeed-db-get-feed id)))
                         (setf (elfeed-calm-group-title group)
                               (or (elfeed-meta feed :title)
                                   (elfeed-feed-title feed)
                                   id)))
                    and collect group))
          (key (lambda (group) (or (elfeed-calm-group-date group) -1.0e+INF))))
      (sort groups (lambda (a b)
                     (if (= (funcall key a) (funcall key b))
                         (string< (elfeed-calm-group-feed-id a)
                                  (elfeed-calm-group-feed-id b))
                       (> (funcall key a) (funcall key b))))))))

(defun elfeed-calm--heading (group)
  "Return the heading line of GROUP, its age aligned to the right edge.
The age is how long ago the newest entry was published, in whole
minutes, hours, days or years.  A plain space always separates title
and age.  The stretch after it aligns the age one column short of the
window edge, where a terminal would wrap, and shrinks to nothing when
the window is too narrow."
  (concat
   (propertize (elfeed-calm-group-title group) 'face 'elfeed-calm-feed-heading)
   (when-let* ((date (elfeed-calm-group-date group))
               (minutes (floor (max 0 (- (float-time) date)) 60))
               (age (cond ((< minutes 60) (format "%dm" minutes))
                          ((< minutes (* 24 60)) (format "%dh" (/ minutes 60)))
                          ((< minutes (* 365 24 60))
                           (format "%dd" (/ minutes 24 60)))
                          (t (format "%dy" (/ minutes 365 24 60))))))
     (concat " "
             (propertize " " 'display
                         `(space :align-to (- right ,(1+ (length age)))))
             (propertize age 'face 'elfeed-calm-age)))
   "\n"))

(defun elfeed-calm--redraw (&rest _)
  "Redraw the Reading Room in the current buffer from the database."
  (let ((inhibit-read-only t)
        (groups (elfeed-calm-groups)))
    (erase-buffer)
    (insert (propertize "Reading Room" 'face 'elfeed-calm-title) "\n")
    (unless groups
      (insert "\nNo subscriptions.  Add feed URLs to `elfeed-feeds'.\n"))
    (dolist (group groups)
      (insert "\n" (propertize (elfeed-calm--heading group)
                               'elfeed-calm-feed-id
                               (elfeed-calm-group-feed-id group)))
      (dolist (entry (elfeed-calm-group-entries group))
        ;; Title as in the Elfeed search buffer, falling back to the link.
        (let ((title (or (elfeed-meta entry :title) (elfeed-entry-title entry))))
          (when (member title '(nil ""))
            (setq title (elfeed-entry-link entry)))
          (unless (memq 'unread (elfeed-entry-tags entry))
            (setq title (propertize title 'face 'elfeed-calm-read-article)))
          (insert (propertize (concat "  " title "\n")
                              'elfeed-calm-entry-id (elfeed-entry-id entry))))))
    (goto-char (point-min))))

(define-derived-mode elfeed-calm-mode special-mode "Elfeed-Calm"
  "Major mode for the Elfeed Reading Room.
Each heading line carries its feed ID in the `elfeed-calm-feed-id'
text property, and each article line its entry ID in the
`elfeed-calm-entry-id' text property.

Long lines wrap at word boundaries, so that in a narrow window a
heading's age moves to the next screen line whole."
  (setq-local revert-buffer-function #'elfeed-calm--redraw)
  (setq-local word-wrap t))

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
