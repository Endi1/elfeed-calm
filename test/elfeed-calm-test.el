;;; elfeed-calm-test.el --- End-to-end tests for elfeed-calm  -*- lexical-binding: t; -*-

;;; Commentary:

;; Every test drives the real commands against a fresh Elfeed database
;; in a temporary directory and asserts on what the user sees.  Run with
;; "make test" from the repository root.

;;; Code:

(require 'ert)
(require 'elfeed)
(require 'elfeed-search)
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
- \"Prolific Daily\", with 60 entries, the newest an hour old and read;
- two feeds both titled \"Weekly Notes\" whose newest entries share one
  date, listed with the higher feed ID first, the older entry of the
  second one untitled;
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
                    (lambda (&rest _) (error "Test tried to fetch a feed"))))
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
           (elfeed-untag (elfeed-db-get-entry
                          '("https://prolific.example/feed"
                            . "https://prolific.example/feed/post-1"))
                         'unread)
           (setf (elfeed-entry-title
                  (elfeed-db-get-entry
                   '("https://beta.example/feed"
                     . "https://beta.example/feed/post-2")))
                 nil)
           ,@body)
       (dolist (name '("*elfeed-calm*" "*elfeed-search*"))
         (when (get-buffer name)
           (kill-buffer name)))
       (delete-directory elfeed-db-directory t))))

(defconst elfeed-calm-test--fixture-view
  "Reading Room

Prolific Daily
  Prolific Daily post 1
  Prolific Daily post 2
  Prolific Daily post 3

Served Journal
  Served Journal post 1
  Served Journal post 2

Weekly Notes
  Weekly Notes post 1
  Weekly Notes post 2
  Weekly Notes post 3

Weekly Notes
  Weekly Notes post 1
  https://beta.example/feed/post-2

Served Blog
  Served Blog post 1
  Served Blog post 2

Dormant Diary
  Dormant Diary post 1
  Dormant Diary post 2
  Dormant Diary post 3

https://quiet.example/feed

https://silent.example/feed
"
  "The Reading Room's text for the fixture.")

(defun elfeed-calm-test--lines (property)
  "Return the lines of the current buffer with PROPERTY as (TEXT . VALUE)."
  (save-excursion
    (goto-char (point-min))
    (cl-loop until (eobp)
             for id = (get-text-property (point) property)
             when id collect (cons (buffer-substring-no-properties
                                    (pos-bol) (pos-eol))
                                   id)
             do (forward-line))))

(ert-deftest elfeed-calm-test-lists-subscriptions-by-recency ()
  "Headings follow the newest entry per subscribed feed, ties by feed ID.
The feeds of an elfeed-protocol account are listed like any other feed,
and the account itself is not.  Under each heading are the feed's three
newest entries, read or unread and of any age, newest first."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (should (equal (buffer-name) "*elfeed-calm*"))
    (should (eq major-mode 'elfeed-calm-mode))
    (should-error (insert "x") :type 'buffer-read-only)
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   elfeed-calm-test--fixture-view))
    (should (equal (elfeed-calm-test--lines 'elfeed-calm-feed-id)
                   '(("Prolific Daily" . "https://prolific.example/feed")
                     ("Served Journal"
                      . "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss")
                     ("Weekly Notes" . "https://alpha.example/feed")
                     ("Weekly Notes" . "https://beta.example/feed")
                     ("Served Blog"
                      . "fever+https://reader@fever.example/api/fever.php::https://blog.example/atom")
                     ("Dormant Diary" . "https://dormant.example/feed")
                     ("https://quiet.example/feed" . "https://quiet.example/feed")
                     ("https://silent.example/feed" . "https://silent.example/feed"))))
    (should (equal (seq-take (elfeed-calm-test--lines 'elfeed-calm-entry-id) 3)
                   '(("  Prolific Daily post 1" "https://prolific.example/feed"
                      . "https://prolific.example/feed/post-1")
                     ("  Prolific Daily post 2" "https://prolific.example/feed"
                      . "https://prolific.example/feed/post-2")
                     ("  Prolific Daily post 3" "https://prolific.example/feed"
                      . "https://prolific.example/feed/post-3"))))))

(ert-deftest elfeed-calm-test-g-redraws-from-database ()
  "Pressing g picks up new entries and `elfeed-calm-articles-per-feed'."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--add-feed
     "https://dormant.example/feed" "Dormant Diary" '(0))
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   elfeed-calm-test--fixture-view))
    (let ((elfeed-calm-articles-per-feed 1))
      (execute-kbd-macro (kbd "g")))
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   "Reading Room

Dormant Diary
  Dormant Diary post 1

Prolific Daily
  Prolific Daily post 1

Served Journal
  Served Journal post 1

Weekly Notes
  Weekly Notes post 1

Weekly Notes
  Weekly Notes post 1

Served Blog
  Served Blog post 1

https://quiet.example/feed

https://silent.example/feed
"))))

(ert-deftest elfeed-calm-test-ignores-search-filter ()
  "A restrictive filter and result limit in the search buffer change nothing."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-search-filter "@1-day-ago +unread #1"))
      (call-interactively #'elfeed-search)
      (should (= (count-lines (point-min) (point-max)) 1))
      (call-interactively #'elfeed-calm)
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     elfeed-calm-test--fixture-view)))))

(ert-deftest elfeed-calm-test-empty-subscription-list ()
  "Without subscriptions the Reading Room shows a hint and no headings."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-feeds nil))
      (call-interactively #'elfeed-calm)
      (should (equal (buffer-string)
                     "Reading Room\n\nNo subscriptions.  Add feed URLs to `elfeed-feeds'.\n")))))

(provide 'elfeed-calm-test)
;;; elfeed-calm-test.el ends here
