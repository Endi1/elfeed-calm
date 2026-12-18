;;; elfeed-calm-test.el --- End-to-end tests for elfeed-calm  -*- lexical-binding: t; -*-

;;; Commentary:

;; Every test drives the real commands against a fresh Elfeed database
;; in a temporary directory and asserts on what the user sees.  Run with
;; "make test" from the repository root.

;;; Code:

(require 'ert)
(require 'elfeed)
(require 'elfeed-search)

(defconst elfeed-calm-test--settings-changed-by-load
  (if (featurep 'elfeed-calm)
      'loaded
    (let (settings)
      (mapatoms (lambda (symbol)
                  (when (and (boundp symbol)
                             (string-prefix-p "elfeed-" (symbol-name symbol)))
                    (push (cons symbol (default-value symbol)) settings))))
      (require 'elfeed-calm)
      (cl-loop for (symbol . value) in settings
               unless (eq (default-value symbol) value)
               collect symbol)))
  "Elfeed variables whose default value changed when loading elfeed-calm.
This is `loaded' if elfeed-calm was loaded before this file.")

(require 'elfeed-calm)

(defvar elfeed-calm-test--now nil
  "The fixture's current time, fixed so that entry dates can tie.")

(defun elfeed-calm-test--add-feed (url title days-ago)
  "Store a feed at URL titled TITLE with one entry per element of DAYS-AGO.
Each element is an entry's age in days before `elfeed-calm-test--now'."
  (let ((feed (elfeed-db-get-feed url)))
    (setf (elfeed-feed-url feed) url
          (elfeed-feed-title feed) title)
    (elfeed-db-add
     (cl-loop for days in days-ago
              for n from 1
              collect (elfeed-entry--create
                       :id (cons url (format "%s/post-%d" url n))
                       :feed-id url
                       :title (format "%s post %d" title n)
                       :link (format "%s/post-%d" url n)
                       :date (- elfeed-calm-test--now (* days 24 60 60))
                       :tags (list 'unread))))))

(defmacro elfeed-calm-test-with-fixture (&rest body)
  "Run BODY against a fresh temporary Elfeed database holding the fixture.

The fixture subscribes to:
- \"Prolific Daily\", with 60 entries, the newest an hour old;
- two feeds both titled \"Weekly Notes\" whose newest entries share one
  date, listed with the higher feed ID first;
- \"Dormant Diary\", whose newest entry is over a year old, marked
  :no-update since nobody fetches a dead blog;
- two feeds without entries or titles, listed with the higher ID first;
- an elfeed-protocol Fever account that has delivered \"Served Blog\" and
  \"Served Journal\", stored the way elfeed-protocol stores them.
The database also holds \"Former Favourite\", recent but unsubscribed,
and \"Former Served\", recent but from an account no longer subscribed.

Fetching signals an error, and BODY's Elfeed buffers are killed before
the database directory is deleted."
  (declare (indent 0) (debug t))
  `(let* ((elfeed-db nil)
          (elfeed-db-feeds nil)
          (elfeed-db-entries nil)
          (elfeed-db-index nil)
          (elfeed-db-directory (make-temp-file "elfeed-calm-test-" t))
          (elfeed-db-save-idle nil)
          (elfeed-calm-test--now (float-time))
          (elfeed-new-entry-hook nil)
          (elfeed-db-update-hook nil)
          (elfeed-feeds '("https://beta.example/feed"
                          ("fever+https://reader@fever.example/api/fever.php"
                           :api-url "https://fever.example/api/fever.php"
                           :password "secret")
                          "https://prolific.example/feed"
                          "https://silent.example/feed"
                          ("https://dormant.example/feed" :no-update t)
                          "https://alpha.example/feed"
                          "https://quiet.example/feed")))
     (unwind-protect
         (cl-letf (((symbol-function 'elfeed-update-feed)
                    (lambda (&rest _) (error "Test tried to fetch a feed")))
                   ((symbol-function 'url-retrieve)
                    (lambda (&rest _) (error "Test tried to use the network"))))
           (elfeed-calm-test--add-feed
            "https://prolific.example/feed" "Prolific Daily"
            (number-sequence 0.04 15 0.25))
           (elfeed-calm-test--add-feed
            "https://alpha.example/feed" "Weekly Notes" '(3 10 17))
           (elfeed-calm-test--add-feed
            "https://beta.example/feed" "Weekly Notes" '(3 12))
           (elfeed-calm-test--add-feed
            "https://dormant.example/feed" "Dormant Diary" '(400 430 460))
           (elfeed-calm-test--add-feed
            "https://gone.example/feed" "Former Favourite" '(0.08 1 2))
           (elfeed-calm-test--add-feed
            "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss"
            "Served Journal" '(1 2))
           (elfeed-calm-test--add-feed
            "fever+https://reader@fever.example/api/fever.php::https://blog.example/atom"
            "Served Blog" '(30 60))
           (elfeed-calm-test--add-feed
            "fever+https://old@gone.example/api/fever.php::https://blog.example/atom"
            "Former Served" '(0.5))
           ,@body)
       (dolist (name '("*elfeed-calm*" "*elfeed-search*"))
         (when (get-buffer name)
           (kill-buffer name)))
       (delete-directory elfeed-db-directory t))))

(defconst elfeed-calm-test--fixture-headings
  '(("Prolific Daily" . "https://prolific.example/feed")
    ("Served Journal"
     . "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss")
    ("Weekly Notes" . "https://alpha.example/feed")
    ("Weekly Notes" . "https://beta.example/feed")
    ("Served Blog"
     . "fever+https://reader@fever.example/api/fever.php::https://blog.example/atom")
    ("Dormant Diary" . "https://dormant.example/feed")
    ("https://quiet.example/feed" . "https://quiet.example/feed")
    ("https://silent.example/feed" . "https://silent.example/feed"))
  "Reading Room headings for the fixture, as (TEXT . FEED-ID).")

(defun elfeed-calm-test--headings ()
  "Return the heading lines of the current buffer as (TEXT . FEED-ID)."
  (save-excursion
    (goto-char (point-min))
    (cl-loop until (eobp)
             for id = (get-text-property (point) 'elfeed-calm-feed-id)
             when id collect (cons (buffer-substring-no-properties
                                    (pos-bol) (pos-eol))
                                   id)
             do (forward-line))))

(ert-deftest elfeed-calm-test-lists-subscriptions-by-recency ()
  "Headings follow the newest entry per subscribed feed, ties by feed ID.
The feeds of an elfeed-protocol account are listed like any other feed,
and the account itself is not."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (should (equal (buffer-name) "*elfeed-calm*"))
    (should (eq major-mode 'elfeed-calm-mode))
    (should buffer-read-only)
    (should-error (insert "x") :type 'buffer-read-only)
    (should (equal (buffer-substring-no-properties (point-min) (pos-eol))
                   "Reading Room"))
    (should (equal (elfeed-calm-test--headings)
                   elfeed-calm-test--fixture-headings))
    (should-not (string-match-p "Former\\|fever\\+" (buffer-string)))))

(ert-deftest elfeed-calm-test-g-redraws-from-database ()
  "Pressing g picks up entries stored since the Reading Room was opened."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--add-feed
     "https://dormant.example/feed" "Dormant Diary" '(0))
    (should (equal (car (elfeed-calm-test--headings))
                   '("Prolific Daily" . "https://prolific.example/feed")))
    (execute-kbd-macro (kbd "g"))
    (should (equal (car (elfeed-calm-test--headings))
                   '("Dormant Diary" . "https://dormant.example/feed")))))

(ert-deftest elfeed-calm-test-ignores-search-filter ()
  "A restrictive filter and result limit in the search buffer change nothing."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-search-filter "@1-day-ago +unread #1"))
      (call-interactively #'elfeed-search)
      (should (= (count-lines (point-min) (point-max)) 1))
      (call-interactively #'elfeed-calm)
      (should (equal (elfeed-calm-test--headings)
                     elfeed-calm-test--fixture-headings)))))

(ert-deftest elfeed-calm-test-empty-subscription-list ()
  "Without subscriptions the Reading Room shows a hint and no headings."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-feeds nil))
      (call-interactively #'elfeed-calm)
      (should (eq major-mode 'elfeed-calm-mode))
      (should (equal (buffer-string)
                     "Reading Room\n\nNo subscriptions.  Add feed URLs to `elfeed-feeds'.\n"))
      (should-not (elfeed-calm-test--headings)))))

(ert-deftest elfeed-calm-test-loading-changes-no-elfeed-setting ()
  "Loading elfeed-calm leaves the default value of every Elfeed variable."
  (skip-unless (not (eq elfeed-calm-test--settings-changed-by-load 'loaded)))
  (should-not elfeed-calm-test--settings-changed-by-load))

(provide 'elfeed-calm-test)
;;; elfeed-calm-test.el ends here
