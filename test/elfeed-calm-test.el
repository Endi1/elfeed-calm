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
(require 'evil)
(require 'org-capture)

(defvar elfeed-calm-test--now nil
  "The fixture's current time, fixed so that entry dates can tie.
The clock stands still at this time while a test runs, so that the
ages shown in the Reading Room never depend on how long a test takes.")

(defun elfeed-calm-test--add-feed (url title days-ago &optional first)
  "Store a feed at URL titled TITLE with one entry per element of DAYS-AGO.
Each element is an entry's age in days before `elfeed-calm-test--now'.
The entries are numbered from FIRST, or 1, in their IDs and titles."
  (let ((feed (elfeed-db-get-feed url)))
    (setf (elfeed-feed-url feed) url
          (elfeed-feed-title feed) title)
    (elfeed-db-add
     (cl-loop for days in days-ago
              for n from (or first 1)
              collect (elfeed-entry--create
                       :id (cons url (format "%s/post-%d" url n))
                       :feed-id url
                       :title (format "%s post %d" title n)
                       :link (format "%s/post-%d" url n)
                       :date (- elfeed-calm-test--now (* days 24 60 60))
                       :tags (list 'unread))))))

(defvar elfeed-calm-test--requests nil
  "The feeds being fetched, as (URL . CALLBACK), the first asked for first.")

(defun elfeed-calm-test--hold (url callback)
  "Fetch nothing: hold URL's CALLBACK, counting the request as curl would."
  (setq elfeed-calm-test--requests
        (nconc elfeed-calm-test--requests (list (cons url callback))))
  (cl-incf elfeed-curl-queue-active)
  t)

(defun elfeed-calm-test--answer (&rest urls)
  "Answer the held requests for URLS, or all, together and in that order.
As curl does with the requests it sends together, they all stop
counting before the first one's callback runs."
  (let ((batch (if urls
                   (mapcar (lambda (url) (assoc url elfeed-calm-test--requests))
                           urls)
                 elfeed-calm-test--requests)))
    (setq elfeed-calm-test--requests
          (cl-set-difference elfeed-calm-test--requests batch))
    (cl-decf elfeed-curl-queue-active (length batch))
    (dolist (request batch)
      (funcall (cdr request) :success))))

(defun elfeed-calm-test--look ()
  "Let the time pass after which Reading Rooms look whether a fetch is done."
  (dolist (timer (copy-sequence timer-list))
    (when (eq (timer--function timer) #'elfeed-calm--await-fetch)
      (cancel-timer timer)
      (apply #'elfeed-calm--await-fetch (timer--args timer)))))

(defun elfeed-calm-test--message ()
  "Return the last message shown."
  (with-current-buffer "*Messages*"
    (save-excursion
      (goto-char (point-max))
      (buffer-substring-no-properties (pos-bol 0) (pos-eol 0)))))

(defmacro elfeed-calm-test-with-fixture (&rest body)
  "Run BODY against a fresh temporary Elfeed database holding the fixture.

The fixture subscribes to:
- \"Prolific Daily\", with 60 entries, the newest 3.6 hours old and read;
- two feeds both titled \"Weekly Notes\" whose newest entries share one
  date, listed with the higher feed ID first, the older entry of the
  second one untitled;
- \"Dormant Diary\", whose newest entry is 400 days old, marked
  :no-update since nobody fetches a dead blog;
- two feeds without entries or titles, listed with the higher ID first;
- an elfeed-protocol Fever account that has delivered \"Served Blog\" and
  \"Served Journal\", stored the way elfeed-protocol stores them.
The database also holds \"Former Favourite\", recent but unsubscribed,
and \"Former Served\", recent but from an account no longer subscribed.

`float-time' returns `elfeed-calm-test--now' throughout, 22:00 on
4 March 2026 in the local time zone, UTC+10.  No request leaves:
every feed Elfeed fetches waits for `elfeed-calm-test--answer', and a
Reading Room waiting for a fetch looks whether it is done only at
`elfeed-calm-test--look'.  Elfeed's database, new-entry, tag and
update hooks start empty, and what BODY adds to them is gone
afterwards.  `elfeed-calm-rules' starts empty.  Options are saved to
the file `custom-file' in the database directory, which is also
`user-init-file', and the properties Customize keeps on
`elfeed-calm-rules' are restored afterwards.  BODY's window
configuration is undone, its Reading Rooms stop waiting for a fetch
and its Elfeed buffers are killed before the database directory is
deleted."
  (declare (indent 0) (debug t))
  `(let* ((elfeed-db nil)
          (elfeed-db-feeds nil)
          (elfeed-db-entries nil)
          (elfeed-db-index nil)
          (elfeed-db-directory (make-temp-file "elfeed-calm-test-" t))
          (custom-file (expand-file-name "custom.el" elfeed-db-directory))
          (user-init-file custom-file)
          (elfeed-calm-rules nil)
          (elfeed-calm-test--properties
           (mapcar (lambda (property)
                     (cons property (get 'elfeed-calm-rules property)))
                   '(saved-value customized-value theme-value)))
          (elfeed-db-save-idle nil)
          ;; Redefining `float-time' must not write a native trampoline
          ;; to the user's eln-cache.
          (native-comp-enable-subr-trampolines nil)
          (elfeed-calm-test--now
           (float-time (date-to-time "2026-03-04T12:00:00Z")))
          (elfeed-new-entry-hook nil)
          (elfeed-db-update-hook nil)
          (elfeed-tag-hook nil)
          (elfeed-untag-hook nil)
          (elfeed-update-hook nil)
          (elfeed-update-init-hook nil)
          (elfeed-fetch-functions (list #'elfeed-calm-test--hold))
          (elfeed-calm-test--requests nil)
          (elfeed-use-curl t)
          (elfeed-curl-queue nil)
          (elfeed-curl-queue-active 0)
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
         (cl-letf (((getenv "TZ") "<+10>-10")
                   ((symbol-function 'float-time)
                    (let ((float-time (symbol-function 'float-time)))
                      (lambda (&optional time)
                        (if time
                            (funcall float-time time)
                          elfeed-calm-test--now)))))
           (elfeed-calm-test--add-feed
            "https://prolific.example/feed" "Prolific Daily"
            (number-sequence 0.15 15 0.25))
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
           (save-window-excursion ,@body))
       (pcase-dolist (`(,property . ,value) elfeed-calm-test--properties)
         (put 'elfeed-calm-rules property value))
       (cancel-function-timers #'elfeed-calm--await-fetch)
       (dolist (name '("*elfeed-calm*" "*elfeed-calm-archive*"
                       "*elfeed-calm-directory*" "*elfeed-calm-preview*"
                       "*elfeed-calm-favorites*" "*elfeed-calm-saved*"
                       "*elfeed-search*" "*elfeed-entry*" "*elfeed-log*"))
         (when (get-buffer name)
           (kill-buffer name)))
       (delete-directory elfeed-db-directory t))))

(defconst elfeed-calm-test--fixture-view
  "Reading Room

▾ Prolific Daily  3h
  Prolific Daily post 1
  Prolific Daily post 2
  Prolific Daily post 3

▾ Served Journal  1d
  Served Journal post 1
  Served Journal post 2

▾ Weekly Notes  3d
  Weekly Notes post 1
  Weekly Notes post 2
  Weekly Notes post 3

▾ Weekly Notes  3d
  Weekly Notes post 1
  https://beta.example/feed/post-2

▾ Served Blog  30d
  Served Blog post 1
  Served Blog post 2

▾ Dormant Diary  1y
  Dormant Diary post 1
  Dormant Diary post 2
  Dormant Diary post 3

  https://quiet.example/feed

  https://silent.example/feed
"
  "The Reading Room's text for the fixture.
Between a feed's title and its age are a plain space and a space
displayed as a stretch to the age's right-aligned position.")

(defun elfeed-calm-test--runs (property)
  "Return the runs of text in the current buffer with PROPERTY.
Each run is (TEXT . VALUE), in buffer order."
  (cl-loop for start = (point-min) then end
           while (< start (point-max))
           for end = (next-single-property-change start property nil
                                                  (point-max))
           for value = (get-text-property start property)
           when value collect (cons (buffer-substring-no-properties start end)
                                    value)))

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
    (should (equal (elfeed-calm-test--runs 'elfeed-calm-feed-id)
                   '(("▾ Prolific Daily  3h\n" . "https://prolific.example/feed")
                     ("▾ Served Journal  1d\n"
                      . "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss")
                     ("▾ Weekly Notes  3d\n" . "https://alpha.example/feed")
                     ("▾ Weekly Notes  3d\n" . "https://beta.example/feed")
                     ("▾ Served Blog  30d\n"
                      . "fever+https://reader@fever.example/api/fever.php::https://blog.example/atom")
                     ("▾ Dormant Diary  1y\n" . "https://dormant.example/feed")
                     ("  https://quiet.example/feed\n" . "https://quiet.example/feed")
                     ("  https://silent.example/feed\n" . "https://silent.example/feed"))))
    (should (equal (seq-take (elfeed-calm-test--runs 'elfeed-calm-entry-id) 3)
                   '(("  Prolific Daily post 1\n" "https://prolific.example/feed"
                      . "https://prolific.example/feed/post-1")
                     ("  Prolific Daily post 2\n" "https://prolific.example/feed"
                      . "https://prolific.example/feed/post-2")
                     ("  Prolific Daily post 3\n" "https://prolific.example/feed"
                      . "https://prolific.example/feed/post-3"))))))

(ert-deftest elfeed-calm-test-faces-and-aligned-ages ()
  "The title, feed titles, ages and read articles have their own faces.
Each heading's age, compact as in 3h, 1d, 30d or 1y, follows a plain
space and a stretch to one column short of the right window edge.
Lines wrap at word boundaries, so an age that does not fit moves to
the next screen line whole.  The faces inherit standard faces instead
of setting colours."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (should word-wrap)
    (should (equal (elfeed-calm-test--runs 'face)
                   '(("Reading Room" . elfeed-calm-title)
                     ("Prolific Daily" . elfeed-calm-feed-heading)
                     ("3h" . elfeed-calm-age)
                     ("Prolific Daily post 1" . elfeed-calm-read-article)
                     ("Served Journal" . elfeed-calm-feed-heading)
                     ("1d" . elfeed-calm-age)
                     ("Weekly Notes" . elfeed-calm-feed-heading)
                     ("3d" . elfeed-calm-age)
                     ("Weekly Notes" . elfeed-calm-feed-heading)
                     ("3d" . elfeed-calm-age)
                     ("Served Blog" . elfeed-calm-feed-heading)
                     ("30d" . elfeed-calm-age)
                     ("Dormant Diary" . elfeed-calm-feed-heading)
                     ("1y" . elfeed-calm-age)
                     ("https://quiet.example/feed" . elfeed-calm-feed-heading)
                     ("https://silent.example/feed" . elfeed-calm-feed-heading))))
    (should (equal (remove '(" " . (space :align-to 2))
                           (elfeed-calm-test--runs 'display))
                   '((" " . (space :align-to (- right 3)))
                     (" " . (space :align-to (- right 3)))
                     (" " . (space :align-to (- right 3)))
                     (" " . (space :align-to (- right 3)))
                     (" " . (space :align-to (- right 4)))
                     (" " . (space :align-to (- right 3))))))
    (dolist (face '(elfeed-calm-title elfeed-calm-feed-heading
                    elfeed-calm-age elfeed-calm-read-article))
      (should (eq (face-attribute face :foreground) 'unspecified))
      (should (eq (face-attribute face :background) 'unspecified))
      (should (memq (face-attribute face :inherit) '(bold shadow))))))

(ert-deftest elfeed-calm-test-dims-read-articles-in-place ()
  "Read articles keep their place and are dimmed; nothing counts unread.
An article marked read from Lisp is dimmed where it is at once, and
one marked unread again is no longer dimmed.  Neither the header line
nor the mode line shows a count."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-tag (elfeed-db-get-entry
                 '("https://prolific.example/feed"
                   . "https://prolific.example/feed/post-1"))
                'unread)
    (elfeed-untag (elfeed-db-get-entry
                   '("https://beta.example/feed"
                     . "https://beta.example/feed/post-2"))
                  'unread)
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   elfeed-calm-test--fixture-view))
    (should (equal (seq-filter (lambda (run)
                                 (eq (cdr run) 'elfeed-calm-read-article))
                               (elfeed-calm-test--runs 'face))
                   '(("https://beta.example/feed/post-2"
                      . elfeed-calm-read-article))))
    (should-not header-line-format)
    (should-not (local-variable-p 'mode-line-format))
    (should (equal mode-name "Elfeed-Calm"))
    (should-not mode-line-process)))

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
  "Without subscriptions the Reading Room shows a hint and no headings.
G has nothing to fetch then, and is done at the first look."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-feeds nil))
      (call-interactively #'elfeed-calm)
      (should (equal (buffer-string)
                     "Reading Room\n\nNo subscriptions.  Add feed URLs to `elfeed-feeds'.\n"))
      (execute-kbd-macro (kbd "G"))
      (elfeed-calm-test--look)
      (should (equal (elfeed-calm-test--message) "Fetching feeds...done")))))

;;; Keyboard use

(defun elfeed-calm-test--line ()
  "Return the text of the current line."
  (buffer-substring-no-properties (pos-bol) (pos-eol)))

(defun elfeed-calm-test--goto (text)
  "Move point to the start of the first line reading TEXT.
Return the entry of that line, if it is an article."
  (goto-char (point-min))
  (re-search-forward (concat "^" (regexp-quote text) "$"))
  (forward-line 0)
  (when-let* ((id (get-text-property (point) 'elfeed-calm-entry-id)))
    (elfeed-db-get-entry id)))

(defun elfeed-calm-test--entry (feed n)
  "Return the Nth entry of the fixture feed with URL FEED."
  (elfeed-db-get-entry (cons feed (format "%s/post-%d" feed n))))

(defun elfeed-calm-test--dimmed (&optional buffer)
  "Return the titles dimmed as read in the Reading Room, in buffer order.
BUFFER is the Reading Room's buffer, by default *elfeed-calm*."
  (with-current-buffer (or buffer "*elfeed-calm*")
    (cl-loop for (text . face) in (elfeed-calm-test--runs 'face)
             when (eq face 'elfeed-calm-read-article) collect text)))

(defun elfeed-calm-test--room-line ()
  "Return the text of the Reading Room's line at its point."
  (with-current-buffer "*elfeed-calm*"
    (elfeed-calm-test--line)))

(ert-deftest elfeed-calm-test-article-navigation ()
  "n and p move to the start of the next and previous article line.
They skip headings and blank lines, crossing feeds.  At the last or
first article they stay put and say so."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (execute-kbd-macro (kbd "n"))
    (should (equal (elfeed-calm-test--line) "  Prolific Daily post 1"))
    (should (bolp))
    (execute-kbd-macro (kbd "n n n"))
    (should (equal (elfeed-calm-test--line) "  Served Journal post 1"))
    (execute-kbd-macro (kbd "p"))
    (should (equal (elfeed-calm-test--line) "  Prolific Daily post 3"))
    (execute-kbd-macro (kbd "p p"))
    (should (equal (should-error (execute-kbd-macro (kbd "p")))
                   '(user-error "No previous article")))
    (should (equal (elfeed-calm-test--line) "  Prolific Daily post 1"))
    (should (bolp))
    (elfeed-calm-test--goto "  https://quiet.example/feed")
    (execute-kbd-macro (kbd "p"))
    (should (equal (elfeed-calm-test--line) "  Dormant Diary post 3"))
    (should (equal (should-error (execute-kbd-macro (kbd "n")))
                   '(user-error "No next article")))
    (should (equal (elfeed-calm-test--line) "  Dormant Diary post 3"))
    (should (bolp))))

(ert-deftest elfeed-calm-test-feed-navigation ()
  "N and P move to the next and previous feed heading.
At the last or first heading they stay put and say so."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (execute-kbd-macro (kbd "N"))
    (should (equal (elfeed-calm-test--line) "▾ Prolific Daily  3h"))
    (should (bolp))
    (elfeed-calm-test--goto "  Served Blog post 2")
    (execute-kbd-macro (kbd "P"))
    (should (equal (elfeed-calm-test--line) "▾ Served Blog  30d"))
    (execute-kbd-macro (kbd "N N N"))
    (should (equal (elfeed-calm-test--line) "  https://silent.example/feed"))
    (should (equal (should-error (execute-kbd-macro (kbd "N")))
                   '(user-error "No next feed")))
    (should (equal (elfeed-calm-test--line) "  https://silent.example/feed"))
    (elfeed-calm-test--goto "▾ Prolific Daily  3h")
    (should (equal (should-error (execute-kbd-macro (kbd "P")))
                   '(user-error "No previous feed")))
    (should (equal (elfeed-calm-test--line) "▾ Prolific Daily  3h"))))

(ert-deftest elfeed-calm-test-jump-to-feed ()
  "j moves to the heading of a feed chosen with completion.
The two feeds titled Weekly Notes are both offered, told apart by
their feed IDs; a unique title is offered as it is."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (execute-kbd-macro (kbd "j Dorm TAB RET"))
    (should (equal (elfeed-calm-test--line) "▾ Dormant Diary  1y"))
    (should (bolp))
    (execute-kbd-macro (kbd "j Weekly TAB b TAB RET"))
    (should (equal (get-text-property (point) 'elfeed-calm-feed-id)
                   "https://beta.example/feed"))
    (should (bolp))
    (execute-kbd-macro
     (kbd "j Weekly SPC Notes SPC (https://alpha.example/feed) RET"))
    (should (equal (get-text-property (point) 'elfeed-calm-feed-id)
                   "https://alpha.example/feed"))))

(ert-deftest elfeed-calm-test-open-marks-read ()
  "RET opens the article on point's line in Elfeed's article view.
It marks the article read, dimmed in place in the Reading Room; u in
the article undims it again.  On a line without an article or feed RET
is an error."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (let ((window (selected-window))
          (entry (elfeed-calm-test--goto "  Served Journal post 1")))
      (execute-kbd-macro (kbd "RET"))
      (should (eq (selected-window) window))
      (should (equal (buffer-name) "*elfeed-entry*"))
      (should (string-prefix-p "Title: Served Journal post 1\n" (buffer-string)))
      (should-not (elfeed-tagged-p 'unread entry))
      (should (equal (elfeed-calm-test--dimmed)
                     '("Prolific Daily post 1" "Served Journal post 1")))
      (execute-kbd-macro (kbd "u"))
      (should (elfeed-tagged-p 'unread entry))
      (should (equal (elfeed-calm-test--dimmed) '("Prolific Daily post 1"))))
    (switch-to-buffer "*elfeed-calm*")
    (dolist (line '("Reading Room" ""))
      (elfeed-calm-test--goto line)
      (should (equal (should-error (execute-kbd-macro (kbd "RET")))
                     '(user-error "No article on this line")))
      (should (equal (buffer-name) "*elfeed-calm*")))))

(ert-deftest elfeed-calm-test-article-walks-reading-room ()
  "In an article opened from the Reading Room, n and p follow its lines.
They cross feeds in the Reading Room's order, mark each article shown
read, dimmed at once, and move the Reading Room's point along.  Past
either end they stay on the article and say so.  SPC and DEL go on to
the next or previous article past the end or start of the current one."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Served Journal post 2")
    (execute-kbd-macro (kbd "RET n"))
    (should (eq elfeed-show-entry
                (elfeed-calm-test--entry "https://alpha.example/feed" 1)))
    (should (equal (elfeed-calm-test--dimmed)
                   '("Prolific Daily post 1" "Served Journal post 2"
                     "Weekly Notes post 1")))
    (execute-kbd-macro (kbd "p p p"))
    (should (string-prefix-p "Title: Prolific Daily post 3\n" (buffer-string)))
    (should (equal (elfeed-calm-test--room-line) "  Prolific Daily post 3"))
    (should (equal (elfeed-calm-test--dimmed)
                   '("Prolific Daily post 1" "Prolific Daily post 3"
                     "Served Journal post 1" "Served Journal post 2"
                     "Weekly Notes post 1")))
    (execute-kbd-macro (kbd "p p"))
    (should (equal (should-error (execute-kbd-macro (kbd "p")))
                   '(user-error "No previous article")))
    (should (string-prefix-p "Title: Prolific Daily post 1\n" (buffer-string)))
    (should (equal (elfeed-calm-test--room-line) "  Prolific Daily post 1"))
    (execute-kbd-macro (kbd "SPC"))
    (should (string-prefix-p "Title: Prolific Daily post 2\n" (buffer-string)))
    (should (equal (elfeed-calm-test--room-line) "  Prolific Daily post 2"))
    (execute-kbd-macro (kbd "DEL"))
    (should (string-prefix-p "Title: Prolific Daily post 1\n" (buffer-string)))
    (should (eobp))
    (execute-kbd-macro (kbd "q"))
    (elfeed-calm-test--goto "  Dormant Diary post 2")
    (execute-kbd-macro (kbd "RET n"))
    (should (equal (should-error (execute-kbd-macro (kbd "n")))
                   '(user-error "No next article")))
    (should (string-prefix-p "Title: Dormant Diary post 3\n" (buffer-string)))
    (should (equal (elfeed-calm-test--room-line) "  Dormant Diary post 3"))))

(ert-deftest elfeed-calm-test-quit-returns-to-reading-room ()
  "Quitting an article selects the Reading Room's window and spot again.
Without moving to another article point is exactly where it was.  The
Reading Room comes back even if another buffer was shown in the
article's window meanwhile, which `quit-window' alone would return to."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Served Journal post 1")
    (forward-char 5)
    (let ((window (selected-window))
          (pos (point)))
      (execute-kbd-macro
       (kbd "RET C-x b *Messages* RET C-x b *elfeed-entry* RET q"))
      (should (eq (selected-window) window))
      (should (equal (buffer-name) "*elfeed-calm*"))
      (should (= (point) pos)))))

(ert-deftest elfeed-calm-test-article-in-other-window ()
  "An `elfeed-show-entry-switch' that uses another window is respected.
In a frame already split, with an article opened from search in the
other window, the article reuses that window, and the Reading Room
stays in its own, whose point follows the articles shown.  Next goes
on from the article shown, even after the reader moves point in the
Reading Room.  Quitting shows search in the other window again and
selects the Reading Room's, which `quit-window' alone would not."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-show-entry-switch #'pop-to-buffer))
      (call-interactively #'elfeed-calm)
      (let ((window (selected-window))
            (other (split-window)))
        (with-selected-window other
          (let ((elfeed-show-entry-switch #'switch-to-buffer))
            (call-interactively #'elfeed-search)
            (execute-kbd-macro (kbd "RET"))))
        (elfeed-calm-test--goto "  Served Journal post 1")
        (execute-kbd-macro (kbd "RET"))
        (should (eq (selected-window) other))
        (should (equal (buffer-name) "*elfeed-entry*"))
        (should (eq (window-buffer window) (get-buffer "*elfeed-calm*")))
        (execute-kbd-macro (kbd "n"))
        (should (equal (with-selected-window window (elfeed-calm-test--line))
                       "  Served Journal post 2"))
        (with-selected-window window
          (elfeed-calm-test--goto "  Dormant Diary post 1"))
        (execute-kbd-macro (kbd "n"))
        (should (eq elfeed-show-entry
                    (elfeed-calm-test--entry "https://alpha.example/feed" 1)))
        (execute-kbd-macro (kbd "n q"))
        (should (eq (selected-window) window))
        (should (equal (buffer-name) "*elfeed-calm*"))
        (should (equal (elfeed-calm-test--line) "  Weekly Notes post 2"))
        (should (eq (window-buffer other) (get-buffer "*elfeed-search*")))))))

(ert-deftest elfeed-calm-test-preview-keeps-unread ()
  "SPC shows the article in another window and leaves it unread.
It does so even when `display-buffer-alist' sends Elfeed's article
buffer to the selected window.  The Reading Room's window stays
selected with point in place."
  (elfeed-calm-test-with-fixture
    (let ((display-buffer-alist
           '(("\\`\\*elfeed-entry\\*\\'" display-buffer-same-window))))
      (call-interactively #'elfeed-calm)
      (let* ((window (selected-window))
             (entry (elfeed-calm-test--goto "  Served Journal post 1"))
             (pos (point)))
        (execute-kbd-macro (kbd "SPC"))
        (should (eq (selected-window) window))
        (should (equal (buffer-name) "*elfeed-calm*"))
        (should (= (point) pos))
        (let ((article (get-buffer-window "*elfeed-entry*")))
          (should article)
          (should-not (eq article window))
          (should (eq (buffer-local-value 'elfeed-show-entry (window-buffer article))
                      entry))
          (should (elfeed-tagged-p 'unread entry))
          (should (equal (elfeed-calm-test--dimmed) '("Prolific Daily post 1"))))))))

(ert-deftest elfeed-calm-test-browse-marks-read ()
  "b sends the article's link to the browser and marks the article read."
  (elfeed-calm-test-with-fixture
    (let* ((urls nil)
           (browse-url-browser-function (lambda (url &rest _) (push url urls))))
      (call-interactively #'elfeed-calm)
      (let ((entry (elfeed-calm-test--goto "  Dormant Diary post 2"))
            (pos (point)))
        (execute-kbd-macro (kbd "b"))
        (should (equal urls '("https://dormant.example/feed/post-2")))
        (should-not (elfeed-tagged-p 'unread entry))
        (should (equal (elfeed-calm-test--dimmed)
                       '("Prolific Daily post 1" "Dormant Diary post 2")))
        (should (equal (buffer-name) "*elfeed-calm*"))
        (should (= (point) pos))))))

(ert-deftest elfeed-calm-test-toggle-unread ()
  "u toggles the article's unread tag, dimming it in place, then moves on.
Point goes to the next article, across feeds, and stays on the last."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (let ((entry (elfeed-calm-test--goto "  Prolific Daily post 1")))
      (execute-kbd-macro (kbd "u"))
      (should (elfeed-tagged-p 'unread entry))
      (should-not (elfeed-calm-test--dimmed))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily post 2"))
      (execute-kbd-macro (kbd "p u"))
      (should-not (elfeed-tagged-p 'unread entry))
      (should (equal (elfeed-calm-test--dimmed) '("Prolific Daily post 1")))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily post 2")))
    (let ((entry (elfeed-calm-test--goto "  Prolific Daily post 3")))
      (execute-kbd-macro (kbd "u"))
      (should-not (elfeed-tagged-p 'unread entry))
      (should (equal (elfeed-calm-test--line) "  Served Journal post 1")))
    (let ((entry (elfeed-calm-test--goto "  Dormant Diary post 3")))
      (execute-kbd-macro (kbd "u"))
      (should-not (elfeed-tagged-p 'unread entry))
      (should (equal (elfeed-calm-test--line) "  Dormant Diary post 3")))))

(ert-deftest elfeed-calm-test-article-commands-on-other-keys ()
  "Elfeed's article commands are taken over on whatever keys they are.
Here, as with evil-collection, `elfeed-show-next' and `elfeed-show-prev'
are on g j and g k, and Z Z quits with `kill-current-buffer', leaving
point on the line of the article shown last."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-show-mode-map (define-keymap
                                  "g j" #'elfeed-show-next
                                  "g k" #'elfeed-show-prev
                                  "Z Z" #'kill-current-buffer)))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "  Served Journal post 1")
      (execute-kbd-macro (kbd "RET g j g k g j g j"))
      (let ((entry elfeed-show-entry))
        (should (eq entry
                    (elfeed-calm-test--entry "https://alpha.example/feed" 1)))
        (execute-kbd-macro (kbd "Z Z"))
        (should-not (get-buffer "*elfeed-entry*"))
        (should (equal (get-text-property (point) 'elfeed-calm-entry-id)
                       (elfeed-entry-id entry)))))))

(ert-deftest elfeed-calm-test-search-articles-unaffected ()
  "After the Reading Room, an article opened from search navigates by search."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Served Journal post 1")
    (execute-kbd-macro (kbd "RET q"))
    (call-interactively #'elfeed-search)
    (goto-char (point-min))
    (let ((second (save-excursion
                    (forward-line 1)
                    (get-text-property (point) 'elfeed-entry))))
      (execute-kbd-macro (kbd "RET n"))
      (should (equal (buffer-name) "*elfeed-entry*"))
      (should (eq elfeed-show-entry second))
      (execute-kbd-macro (kbd "q"))
      (should (equal (buffer-name) "*elfeed-search*"))
      (should (equal (elfeed-calm-test--room-line) "  Served Journal post 1")))))

;;; Folding

(defconst elfeed-calm-test--folded-view
  "Reading Room

▸ Prolific Daily  3h

▸ Served Journal  1d

▸ Weekly Notes  3d

▸ Weekly Notes  3d

▸ Served Blog  30d

▸ Dormant Diary  1y

  https://quiet.example/feed

  https://silent.example/feed
"
  "The Reading Room's text for the fixture with every feed folded.")

(defun elfeed-calm-test--view ()
  "Return the text of the current buffer."
  (buffer-substring-no-properties (point-min) (point-max)))

(ert-deftest elfeed-calm-test-fold-feed ()
  "TAB folds the current feed to its heading and unfolds it again.
Folding from an article leaves point on the feed's heading.  A feed
without articles has nothing to fold, and elsewhere there is no feed."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Served Journal post 2")
    (execute-kbd-macro (kbd "TAB"))
    (should (equal (elfeed-calm-test--line) "▸ Served Journal  1d"))
    (should (bolp))
    (execute-kbd-macro (kbd "TAB"))
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))
    (should (equal (elfeed-calm-test--line) "▾ Served Journal  1d"))
    (elfeed-calm-test--goto "  https://quiet.example/feed")
    (should (equal (should-error (execute-kbd-macro (kbd "TAB")))
                   '(user-error "This feed has no articles")))
    (dolist (line '("Reading Room" ""))
      (elfeed-calm-test--goto line)
      (should (equal (should-error (execute-kbd-macro (kbd "TAB")))
                     '(user-error "No feed on this line"))))))

(ert-deftest elfeed-calm-test-fold-all-feeds ()
  "S-TAB folds every feed if any is unfolded, and otherwise unfolds all.
From an article, point ends on that article's feed heading."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Weekly Notes post 2")
    (execute-kbd-macro (kbd "<backtab>"))
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--folded-view))
    (should (equal (elfeed-calm-test--line) "▸ Weekly Notes  3d"))
    (should (equal (get-text-property (point) 'elfeed-calm-feed-id)
                   "https://alpha.example/feed"))
    (execute-kbd-macro (kbd "<backtab>"))
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))
    (elfeed-calm-test--goto "  Served Blog post 1")
    (execute-kbd-macro (kbd "<backtab> TAB <backtab>"))
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--folded-view))
    (execute-kbd-macro (kbd "<backtab>"))
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))
    (should (equal (elfeed-calm-test--line) "▾ Served Blog  30d"))))

(ert-deftest elfeed-calm-test-fold-keeps-window ()
  "Folding or unfolding leaves point's line on its row of the window.
If the feed's heading was above the window, it comes to the top row."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (set-window-start nil (progn (elfeed-calm-test--goto "  Served Journal post 1")
                                 (point)))
    (forward-line 1)
    (execute-kbd-macro (kbd "TAB"))
    (should (equal (buffer-substring-no-properties (window-start) (point))
                   ""))
    (should (equal (elfeed-calm-test--line) "▸ Served Journal  1d"))
    (set-window-start nil (progn (elfeed-calm-test--goto "▾ Served Blog  30d")
                                 (point)))
    (elfeed-calm-test--goto "  Dormant Diary post 2")
    (execute-kbd-macro (kbd "<backtab>"))
    (should (equal (buffer-substring-no-properties (window-start) (point))
                   "▸ Weekly Notes  3d\n\n▸ Served Blog  30d\n\n"))
    (execute-kbd-macro (kbd "<backtab>"))
    (should (equal (buffer-substring-no-properties (window-start) (point))
                   "▾ Served Blog  30d
  Served Blog post 1
  Served Blog post 2

"))))

(ert-deftest elfeed-calm-test-folds-belong-to-buffer ()
  "Each Reading Room buffer keeps its own folds, by feed, across redraws.
A feed stays folded after g, even when it moves, and after reopening
the Reading Room; another feed of the same title does not.  Another
Reading Room buffer starts unfolded."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "▾ Dormant Diary  1y")
    (execute-kbd-macro (kbd "TAB"))
    (elfeed-calm-test--goto "▾ Weekly Notes  3d")
    (execute-kbd-macro (kbd "TAB"))
    (elfeed-calm-test--add-feed
     "https://dormant.example/feed" "Dormant Diary" '(0.01))
    (execute-kbd-macro (kbd "g"))
    (let ((view "Reading Room

▸ Dormant Diary  14m

▾ Prolific Daily  3h
  Prolific Daily post 1
  Prolific Daily post 2
  Prolific Daily post 3

▾ Served Journal  1d
  Served Journal post 1
  Served Journal post 2

▸ Weekly Notes  3d

▾ Weekly Notes  3d
  Weekly Notes post 1
  https://beta.example/feed/post-2

▾ Served Blog  30d
  Served Blog post 1
  Served Blog post 2

  https://quiet.example/feed

  https://silent.example/feed
"))
      (should (equal (elfeed-calm-test--view) view))
      (call-interactively #'elfeed-calm)
      (should (equal (elfeed-calm-test--view) view))
      (let ((old (current-buffer)))
        (unwind-protect
            (progn
              (rename-buffer "old Reading Room")
              (call-interactively #'elfeed-calm)
              (should (equal (buffer-name) "*elfeed-calm*"))
              (should-not (string-search "▸" (elfeed-calm-test--view)))
              (with-current-buffer old
                (should (equal (elfeed-calm-test--view) view))))
          (kill-buffer old))))))

(ert-deftest elfeed-calm-test-navigation-skips-folded ()
  "n and p skip folded feeds; other keys work on folded feeds as before.
Past the last or first unfolded article n and p stay put and say so.
N, P and j reach folded headings, and the article keys other than RET
say there is no article on them."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Served Journal post 1")
    (execute-kbd-macro (kbd "TAB"))
    (elfeed-calm-test--goto "  Prolific Daily post 3")
    (execute-kbd-macro (kbd "TAB n"))
    (should (equal (should-error (execute-kbd-macro (kbd "p")))
                   '(user-error "No previous article")))
    (should (equal (elfeed-calm-test--line) "  Weekly Notes post 1"))
    (elfeed-calm-test--goto "  Dormant Diary post 1")
    (execute-kbd-macro (kbd "TAB p"))
    (should (equal (should-error (execute-kbd-macro (kbd "n")))
                   '(user-error "No next article")))
    (should (equal (elfeed-calm-test--line) "  Served Blog post 2"))
    (goto-char (point-min))
    (execute-kbd-macro (kbd "N N"))
    (should (equal (elfeed-calm-test--line) "▸ Served Journal  1d"))
    (execute-kbd-macro (kbd "P"))
    (should (equal (elfeed-calm-test--line) "▸ Prolific Daily  3h"))
    (execute-kbd-macro (kbd "j Served SPC J TAB RET"))
    (should (equal (elfeed-calm-test--line) "▸ Served Journal  1d"))
    (dolist (key '("SPC" "b" "u"))
      (should (equal (should-error (execute-kbd-macro (kbd key)))
                     '(user-error "No article on this line"))))
    (should (equal (buffer-name) "*elfeed-calm*"))
    (should-not (get-buffer "*elfeed-entry*"))))

(ert-deftest elfeed-calm-test-article-walk-skips-folded ()
  "An article's n and p skip folded feeds, even its own once folded.
If the shown article's feed is folded after it was shown, n and p go on
from that feed's heading, wherever the Reading Room's point has moved,
and quitting puts point on that heading."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (let ((window (selected-window)))
      (elfeed-calm-test--goto "  Served Journal post 2")
      (execute-kbd-macro (kbd "SPC TAB"))
      (elfeed-calm-test--goto "▾ Dormant Diary  1y")
      (execute-kbd-macro (kbd "C-x o p"))
      (should (string-prefix-p "Title: Prolific Daily post 3\n" (buffer-string)))
      (execute-kbd-macro (kbd "n"))
      (should (eq elfeed-show-entry
                  (elfeed-calm-test--entry "https://alpha.example/feed" 1)))
      (should (equal (elfeed-calm-test--room-line) "  Weekly Notes post 1"))
      (execute-kbd-macro (kbd "C-x o TAB"))
      (elfeed-calm-test--goto "▾ Dormant Diary  1y")
      (execute-kbd-macro (kbd "C-x o q"))
      (should (eq (selected-window) window))
      (should (equal (buffer-name) "*elfeed-calm*"))
      (should (equal (elfeed-calm-test--line) "▸ Weekly Notes  3d"))
      (should (equal (get-text-property (point) 'elfeed-calm-feed-id)
                     "https://alpha.example/feed")))))

(ert-deftest elfeed-calm-test-read-state-while-folded ()
  "An article marked read while its feed is folded is dimmed once unfolded."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Served Journal post 1")
    (execute-kbd-macro (kbd "SPC TAB C-x o - C-a C-k unread RET C-x o TAB"))
    (should (equal (elfeed-calm-test--dimmed)
                   '("Prolific Daily post 1" "Served Journal post 1")))))

;;; Updates and refreshing

(ert-deftest elfeed-calm-test-updates-wait-for-refresh ()
  "Database updates change nothing in the Reading Room until g.
A fetch adding entries, a feed's new title and a feed's first entry
leave the text as it was, even in a feed unfolded afterwards.  Then g
shows the new order and articles.  Point stays on its article,
wherever that moved, and on its row of the window.  In another window
on the Reading Room, an article that is no longer listed gives way to
its feed's heading, on the same row."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "▾ Served Journal  1d")
    (execute-kbd-macro (kbd "TAB"))
    (let ((folded (elfeed-calm-test--view)))
      (elfeed-calm-test--add-feed
       "https://alpha.example/feed" "Weekly Notes" '(0.02) 4)
      (elfeed-calm-test--add-feed
       "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss"
       "Served Journal" '(0.5) 3)
      (elfeed-calm-test--add-feed
       "https://dormant.example/feed" "Dormant Daybook" nil)
      (elfeed-calm-test--add-feed
       "https://quiet.example/feed" "Quiet Quarterly" '(5))
      (should (equal (elfeed-calm-test--view) folded)))
    (execute-kbd-macro (kbd "TAB"))
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))
    (let ((other (split-window)))
      (with-selected-window other
        (set-window-start other (progn (elfeed-calm-test--goto
                                        "  Weekly Notes post 3")
                                       (point))))
      (set-window-start nil (progn (elfeed-calm-test--goto "▾ Weekly Notes  3d")
                                   (point)))
      (elfeed-calm-test--goto "  Weekly Notes post 1")
      (execute-kbd-macro (kbd "g"))
      (should (equal (elfeed-calm-test--view) "Reading Room

▾ Weekly Notes  28m
  Weekly Notes post 4
  Weekly Notes post 1
  Weekly Notes post 2

▾ Prolific Daily  3h
  Prolific Daily post 1
  Prolific Daily post 2
  Prolific Daily post 3

▾ Served Journal  12h
  Served Journal post 3
  Served Journal post 1
  Served Journal post 2

▾ Weekly Notes  3d
  Weekly Notes post 1
  https://beta.example/feed/post-2

▾ Quiet Quarterly  5d
  Quiet Quarterly post 1

▾ Served Blog  30d
  Served Blog post 1
  Served Blog post 2

▾ Dormant Daybook  1y
  Dormant Diary post 1
  Dormant Diary post 2
  Dormant Diary post 3

  https://silent.example/feed
"))
      (should (equal (buffer-substring-no-properties (window-start) (point))
                     "  Weekly Notes post 4\n"))
      (with-selected-window other
        (should (equal (elfeed-calm-test--line) "▾ Weekly Notes  28m"))
        (should (= (window-start) (point)))))))

(ert-deftest elfeed-calm-test-read-status-from-elsewhere ()
  "Read status changed outside the Reading Room shows at once, in place.
Marking an article read and unread with r and u in the Elfeed search
buffer dims and undims it in every Reading Room, as does a sync that
changes tags without running Elfeed's tag hooks and then adds entries,
the way elfeed-protocol does.  Adding or removing another tag with +
or - leaves it as it is.  Neither point nor the window moves."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (rename-buffer "old Reading Room")
    (let ((old (current-buffer)))
      (unwind-protect
          (progn
            (call-interactively #'elfeed-calm)
            (set-window-start nil (progn (elfeed-calm-test--goto
                                          "▾ Served Journal  1d")
                                         (point)))
            (elfeed-calm-test--goto "  Served Journal post 2")
            (let ((pos (point))
                  (start (window-start))
                  (search (split-window)))
              (with-selected-window search
                (call-interactively #'elfeed-search)
                (re-search-forward "Served Journal post 1")
                (execute-kbd-macro (kbd "r p + star RET")))
              (dolist (buffer (list old (current-buffer)))
                (should (equal (elfeed-calm-test--dimmed buffer)
                               '("Prolific Daily post 1"
                                 "Served Journal post 1"))))
              (with-selected-window search
                (goto-char (point-min))
                (re-search-forward "Served Journal post 1")
                (execute-kbd-macro (kbd "u p - star RET")))
              (dolist (buffer (list old (current-buffer)))
                (should (equal (elfeed-calm-test--dimmed buffer)
                               '("Prolific Daily post 1"))))
              ;; Before Elfeed 4, `elfeed-untag-1' changed the tags
              ;; without running the tag hooks.
              (let ((entry (elfeed-calm-test--entry
                            "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss"
                            2)))
                (setf (elfeed-entry-tags entry)
                      (remq 'unread (elfeed-entry-tags entry))))
              (elfeed-calm-test--add-feed
               "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss"
               "Served Journal" '(0.5) 3)
              (dolist (buffer (list old (current-buffer)))
                (should (equal (elfeed-calm-test--dimmed buffer)
                               '("Prolific Daily post 1"
                                 "Served Journal post 2"))))
              (should (= (point) pos))
              (should (= (window-start) start))))
        (kill-buffer old)))))

(ert-deftest elfeed-calm-test-refresh-finds-feeds ()
  "After g, point on a heading stays on that feed's heading.
It does so even below a heading of another feed that reads the same.
On a blank line it stays above the heading that followed it, on the
title line and at the end of the buffer it stays there, and on a feed
no longer subscribed it goes to the first line.  Reopening the Reading
Room with \\[elfeed-calm] does what g does, keeping point on its article,
and so does a redraw from Lisp while no window shows the Reading Room."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  https://beta.example/feed/post-2")
    (forward-line -2)
    (elfeed-calm-test--add-feed
     "fever+https://reader@fever.example/api/fever.php::https://blog.example/atom"
     "Served Blog" '(0.5) 3)
    (execute-kbd-macro (kbd "g"))
    (should (equal (get-text-property (point) 'elfeed-calm-feed-id)
                   "https://beta.example/feed"))
    (elfeed-calm-test--goto "▾ Dormant Diary  1y")
    (forward-line -1)
    (elfeed-calm-test--add-feed
     "https://dormant.example/feed" "Dormant Diary" '(0.1) 4)
    (execute-kbd-macro (kbd "g"))
    (should (= (line-number-at-pos) 2))
    (goto-char (point-min))
    (execute-kbd-macro (kbd "g"))
    (should (bobp))
    (execute-kbd-macro (kbd "M-> g"))
    (should (eobp))
    (elfeed-calm-test--goto "  Dormant Diary post 2")
    (setq elfeed-feeds (remove '("https://dormant.example/feed" :no-update t)
                               elfeed-feeds))
    (execute-kbd-macro (kbd "g"))
    (should (bobp))
    (elfeed-calm-test--goto "  Served Journal post 2")
    (execute-kbd-macro (kbd "C-x b *Messages* RET"))
    (elfeed-calm-test--add-feed
     "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss"
     "Served Journal" '(0.01) 3)
    (call-interactively #'elfeed-calm)
    (should (equal (buffer-substring-no-properties (point-min) (point))
                   "Reading Room

▾ Served Journal  14m
  Served Journal post 3
  Served Journal post 1
"))
    (execute-kbd-macro (kbd "C-x b *Messages* RET"))
    (elfeed-calm-test--add-feed
     "https://quiet.example/feed" "Quiet Quarterly" '(0.001))
    (with-current-buffer "*elfeed-calm*"
      (revert-buffer)
      (should (equal (elfeed-calm-test--line) "  Served Journal post 2")))))

(ert-deftest elfeed-calm-test-article-outlives-refresh ()
  "An article whose line a refresh dropped goes on from its feed heading.
Quitting it puts point on that heading, and its p goes on from there."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (let ((window (selected-window)))
      (elfeed-calm-test--goto "  Served Journal post 2")
      (let ((elfeed-calm-articles-per-feed 1))
        (execute-kbd-macro (kbd "SPC g")))
      (should (equal (elfeed-calm-test--view) "Reading Room

▾ Prolific Daily  3h
  Prolific Daily post 1

▾ Served Journal  1d
  Served Journal post 1

▾ Weekly Notes  3d
  Weekly Notes post 1

▾ Weekly Notes  3d
  Weekly Notes post 1

▾ Served Blog  30d
  Served Blog post 1

▾ Dormant Diary  1y
  Dormant Diary post 1

  https://quiet.example/feed

  https://silent.example/feed
"))
      (elfeed-calm-test--goto "▾ Dormant Diary  1y")
      (execute-kbd-macro (kbd "C-x o q"))
      (should (eq (selected-window) window))
      (should (equal (elfeed-calm-test--line) "▾ Served Journal  1d"))
      (execute-kbd-macro (kbd "g"))
      (elfeed-calm-test--goto "  Served Journal post 2")
      (let ((elfeed-calm-articles-per-feed 1))
        (execute-kbd-macro (kbd "SPC g")))
      (elfeed-calm-test--goto "▾ Dormant Diary  1y")
      (execute-kbd-macro (kbd "C-x o p"))
      (should (string-prefix-p "Title: Prolific Daily post 1\n" (buffer-string)))
      (should (equal (elfeed-calm-test--room-line) "  Prolific Daily post 1")))))

;;; Fetching

(ert-deftest elfeed-calm-test-update ()
  "G redraws, fetches every feed and redraws again once none is left.
Until a look finds no request left the view stays as it is, however
many feeds have answered and whatever they brought, even once the
count of requests is 0 while feeds sent together are still to answer.
The last redraw keeps point on its article, on the same row, and a
folded feed folded.  A fetch started elsewhere redraws nothing.  G
while one runs redraws, says so, and redraws once when it ends, even
if pressed twice.  A Reading Room killed while waiting stops quietly."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "▾ Served Blog  30d")
    (execute-kbd-macro (kbd "TAB"))
    (elfeed-calm-test--goto "  Weekly Notes post 2")
    (set-window-start nil (pos-bol -2))
    (elfeed-calm-test--add-feed
     "https://dormant.example/feed" "Dormant Diary" '(0.01) 4)
    (execute-kbd-macro (kbd "G"))
    (should (equal (elfeed-calm-test--message) "Fetching feeds..."))
    (should (string-prefix-p "Reading Room\n\n▾ Dormant Diary  14m\n"
                             (elfeed-calm-test--view)))
    (let ((view (elfeed-calm-test--view)))
      (elfeed-calm-test--add-feed
       "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss"
       "Served Journal" '(0.005) 3)
      (elfeed-calm-test--answer "https://prolific.example/feed"
                                "https://beta.example/feed")
      (elfeed-calm-test--look)
      (should (equal (elfeed-calm-test--view) view)))
    (add-function :before (alist-get "https://quiet.example/feed"
                                     elfeed-calm-test--requests nil nil #'equal)
                  (lambda (_)
                    (elfeed-calm-test--add-feed
                     "https://quiet.example/feed" "Quiet Quarterly" '(0.001))))
    (elfeed-calm-test--answer "https://alpha.example/feed"
                              "https://silent.example/feed"
                              "fever+https://reader@fever.example/api/fever.php"
                              "https://quiet.example/feed")
    (elfeed-calm-test--look)
    (should (equal (elfeed-calm-test--message) "Fetching feeds...done"))
    (should (string-prefix-p "Reading Room

▾ Quiet Quarterly  1m
  Quiet Quarterly post 1

▾ Served Journal  7m
  Served Journal post 3
  Served Journal post 1
  Served Journal post 2

▾ Dormant Diary  14m
" (elfeed-calm-test--view)))
    (should (string-search "\n▸ Served Blog  30d\n" (elfeed-calm-test--view)))
    (should (equal (elfeed-calm-test--line) "  Weekly Notes post 2"))
    (should (= (count-lines (window-start) (pos-bol)) 3))
    (let ((view (elfeed-calm-test--view)))
      (elfeed-update)
      (elfeed-calm-test--add-feed
       "https://silent.example/feed" "Silent Type" '(0.0005))
      (elfeed-calm-test--answer)
      (elfeed-calm-test--look)
      (should (equal (elfeed-calm-test--view) view)))
    (elfeed-update)
    (should (equal (should-error (execute-kbd-macro (kbd "G")))
                   '(user-error "Update already running")))
    (should (string-prefix-p "Reading Room\n\n▾ Silent Type  0m\n"
                             (elfeed-calm-test--view)))
    (should-error (execute-kbd-macro (kbd "G")))
    (elfeed-calm-test--add-feed
     "https://alpha.example/feed" "Weekly Notes" '(0.0001) 4)
    (elfeed-calm-test--answer)
    (elfeed-calm-test--look)
    (should (string-prefix-p "Reading Room\n\n▾ Weekly Notes  0m\n"
                             (elfeed-calm-test--view)))
    (should (equal (elfeed-calm-test--message) "Fetching feeds...done"))
    (execute-kbd-macro (kbd "G"))
    (kill-buffer "*elfeed-calm*")
    (elfeed-calm-test--answer)
    (elfeed-calm-test--look)
    (should (equal (elfeed-calm-test--message) "Fetching feeds..."))
    (should-not (cl-find #'elfeed-calm--await-fetch timer-list
                         :key #'timer--function))))

(ert-deftest elfeed-calm-test-evil-update-in-archive ()
  "In a feed's archive, g r in evil's normal state fetches too.
The archive shows the feed's article fetched meanwhile once no request
is left, and the Reading Room it came from stays as it was."
  (elfeed-calm-test-with-fixture
    (unwind-protect
        (progn
          (evil-mode 1)
          (call-interactively #'elfeed-calm)
          (elfeed-calm-test--goto "▾ Prolific Daily  3h")
          (execute-kbd-macro (kbd "RET"))
          (execute-kbd-macro (kbd "g r"))
          (elfeed-calm-test--add-feed
           "https://prolific.example/feed" "Prolific Daily" '(0.005) 61)
          (elfeed-calm-test--answer)
          (elfeed-calm-test--look)
          (should (string-search "\n  Prolific Daily post 61\n"
                                 (elfeed-calm-test--view)))
          (with-current-buffer "*elfeed-calm*"
            (should-not (string-search "post 61" (elfeed-calm-test--view)))))
      (evil-mode -1))))

(ert-deftest elfeed-calm-test-evil-normal-state-keys ()
  "With `evil-mode', the Reading Room's normal state has its own keys.
g j and g k move by article, ] ] and [ [ by feed, and J jumps to a
feed, while j and k still move by line.  TAB folds a feed, as does
S-TAB all feeds.  g O previews an article, RET opens it, g o and g x
browse it and u toggles it unread; SPC is left to evil.  g r redraws,
keeping point on its article, and q, Z Z and Z Q quit."
  (elfeed-calm-test-with-fixture
    (unwind-protect
        (let* ((urls nil)
               (browse-url-browser-function (lambda (url &rest _) (push url urls))))
          (evil-mode 1)
          (call-interactively #'elfeed-calm)
          (should (eq evil-state 'normal))
          (execute-kbd-macro (kbd "g j g j"))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily post 2"))
          (execute-kbd-macro (kbd "] ]"))
          (should (equal (elfeed-calm-test--line) "▾ Served Journal  1d"))
          (execute-kbd-macro (kbd "k"))
          (should (equal (elfeed-calm-test--line) ""))
          (execute-kbd-macro (kbd "j"))
          (should (equal (elfeed-calm-test--line) "▾ Served Journal  1d"))
          (execute-kbd-macro (kbd "g k"))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily post 3"))
          (execute-kbd-macro (kbd "[ ["))
          (should (equal (elfeed-calm-test--line) "▾ Prolific Daily  3h"))
          (execute-kbd-macro (kbd "J Dorm TAB RET"))
          (should (equal (elfeed-calm-test--line) "▾ Dormant Diary  1y"))
          (execute-kbd-macro (kbd "TAB"))
          (should (equal (elfeed-calm-test--line) "▸ Dormant Diary  1y"))
          (execute-kbd-macro (kbd "<backtab>"))
          (should (equal (elfeed-calm-test--view) elfeed-calm-test--folded-view))
          (execute-kbd-macro (kbd "<backtab>"))
          (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))
          (elfeed-calm-test--goto "  Prolific Daily post 1")
          (execute-kbd-macro (kbd "u"))
          (should-not (elfeed-calm-test--dimmed))
          (elfeed-calm-test--goto "  Dormant Diary post 2")
          (execute-kbd-macro (kbd "g o"))
          (elfeed-calm-test--goto "  Dormant Diary post 3")
          (execute-kbd-macro (kbd "g x"))
          (should (equal urls '("https://dormant.example/feed/post-3"
                                "https://dormant.example/feed/post-2")))
          (should (equal (elfeed-calm-test--dimmed)
                         '("Dormant Diary post 2" "Dormant Diary post 3")))
          (elfeed-calm-test--goto "  Dormant Diary post 2")
          (elfeed-calm-test--add-feed
           "https://dormant.example/feed" "Dormant Diary" '(0.01) 4)
          (execute-kbd-macro (kbd "g r"))
          (should (equal (elfeed-calm-test--line) "  Dormant Diary post 2"))
          (let* ((window (selected-window))
                 (room (current-buffer))
                 (entry (elfeed-calm-test--goto "  Served Journal post 1"))
                 (pos (point)))
            (execute-kbd-macro (kbd "SPC"))
            (should (= (point) (1+ pos)))
            (should-not (get-buffer "*elfeed-entry*"))
            (execute-kbd-macro (kbd "g O"))
            (should (eq (selected-window) window))
            (should (eq (buffer-local-value 'elfeed-show-entry
                                            (get-buffer "*elfeed-entry*"))
                        entry))
            (should (elfeed-tagged-p 'unread entry))
            (execute-kbd-macro (kbd "RET"))
            (should (eq (window-buffer window) (get-buffer "*elfeed-entry*")))
            (should-not (elfeed-tagged-p 'unread entry))
            (dolist (key '("q" "Z Z" "Z Q"))
              (switch-to-buffer room)
              (execute-kbd-macro (kbd key))
              (should (window-live-p window))
              (should-not (eq (window-buffer window) room)))))
      (evil-mode -1))))

;; A feed's archive

(defun elfeed-calm-test--prolific-archive (shown &optional filter)
  "Return the text of Prolific Daily's archive showing SHOWN articles.
SHOWN is at least 17, so that February has begun.  FILTER is the
archive's filter, if any."
  (cl-flet ((posts (from to)
              (mapconcat (lambda (n) (format "  Prolific Daily post %d\n" n))
                         (number-sequence from to))))
    (concat "Prolific Daily\n"
            (if filter (format "Filter: %s\n" filter) "")
            "\nMarch 2026\n" (posts 1 16)
            "\nFebruary 2026\n" (posts 17 shown)
            (if (< shown 60) (format "  … %d older articles\n" (- 60 shown))
              ""))))

(ert-deftest elfeed-calm-test-archive-lists-feed-history ()
  "RET on a feed's heading lists all its stored articles in its archive.
The archive replaces the Reading Room in its window, read-only, with
the feed's title, then the articles newest first under a heading per
month of local time.  It shows more than the Reading Room's articles per
feed, ignores the search buffer's filter and leaves it unchanged.
Articles of the same date come in the order Elfeed keeps them.  A
folded heading opens the archive too.  Without filtered articles TAB
says so, and the other folding and feed jumping keys do nothing in an
archive.  An archive always opens at its top, wherever the archive
last shown had point and window start."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-search-filter "@1-day-ago +unread #1")
          (elfeed-calm-articles-per-feed 2))
      (call-interactively #'elfeed-search)
      (call-interactively #'elfeed-calm)
      (let ((window (selected-window)))
        (elfeed-calm-test--goto "▾ Prolific Daily  3h")
        (execute-kbd-macro (kbd "RET"))
        (should (eq (selected-window) window))
        (should (equal (buffer-name) "*elfeed-calm-archive*"))
        (should buffer-read-only)
        (should (equal (elfeed-calm-test--view)
                       (elfeed-calm-test--prolific-archive 60)))
        (should (equal (elfeed-calm-test--line) "Prolific Daily"))
        (should (equal (elfeed-calm-test--runs 'face)
                       '(("Prolific Daily" . elfeed-calm-title)
                         ("March 2026" . elfeed-calm-feed-heading)
                         ("Prolific Daily post 1" . elfeed-calm-read-article)
                         ("February 2026" . elfeed-calm-feed-heading))))
        (elfeed-calm-test--goto "  Prolific Daily post 2")
        (should (equal (should-error (execute-kbd-macro (kbd "TAB")))
                       '(user-error "No filtered articles")))
        (dolist (key '("<backtab>" "j"))
          (execute-kbd-macro (kbd key))
          (should (equal (elfeed-calm-test--view)
                         (elfeed-calm-test--prolific-archive 60)))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily post 2")))
        (should (equal elfeed-search-filter "@1-day-ago +unread #1"))
        (set-window-start nil (progn (elfeed-calm-test--goto
                                      "  Prolific Daily post 22")
                                     (point)))
        (elfeed-calm-test--goto "  Prolific Daily post 24")
        (execute-kbd-macro (kbd "q"))
        (should (equal (buffer-name) "*elfeed-calm*"))
        (execute-kbd-macro (kbd "TAB"))
        (should (equal (elfeed-calm-test--line) "▸ Prolific Daily  3h"))
        (execute-kbd-macro (kbd "RET"))
        (should (equal (elfeed-calm-test--view)
                       (elfeed-calm-test--prolific-archive 60)))
        (should (equal (elfeed-calm-test--line) "Prolific Daily"))
        (should (= (window-start) (point-min)))
        (execute-kbd-macro (kbd "M-> q"))
        (elfeed-calm-test--add-feed
         "https://alpha.example/feed" "Weekly Notes" '(10) 4)
        (execute-kbd-macro
         (kbd "j Weekly SPC Notes SPC (https://alpha.example/feed) RET RET"))
        (should (equal (elfeed-calm-test--line) "Weekly Notes"))
        (should (= (window-start) (point-min)))
        (should (equal (elfeed-calm-test--view)
                       "Weekly Notes

March 2026
  Weekly Notes post 1

February 2026
  Weekly Notes post 4
  Weekly Notes post 2
  Weekly Notes post 3
"))))))

(ert-deftest elfeed-calm-test-archive-of-each-feed ()
  "Each archive holds its own feed's articles, told apart by feed ID.
Of two feeds with one title, each archive has only its feed's articles,
an untitled one shown by its link.  A feed served through an
elfeed-protocol account has its own archive, without the articles of
the same feed from another account.  A feed without articles has no
archive."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (execute-kbd-macro
     (kbd "j Weekly SPC Notes SPC (https://beta.example/feed) RET RET"))
    (should (equal (elfeed-calm-test--view)
                   "Weekly Notes

March 2026
  Weekly Notes post 1

February 2026
  https://beta.example/feed/post-2
"))
    (execute-kbd-macro (kbd "q"))
    (elfeed-calm-test--goto "▾ Served Blog  30d")
    (execute-kbd-macro (kbd "RET"))
    (should (equal (elfeed-calm-test--view)
                   "Served Blog

February 2026
  Served Blog post 1

January 2026
  Served Blog post 2
"))
    (execute-kbd-macro (kbd "q"))
    (elfeed-calm-test--goto "  https://silent.example/feed")
    (should (equal (should-error (execute-kbd-macro (kbd "RET")))
                   '(user-error "This feed has no articles")))
    (should (equal (buffer-name) "*elfeed-calm*"))))

(ert-deftest elfeed-calm-test-archive-pages ()
  "An archive shows `elfeed-calm-archive-page-size' articles at a time.
A last line counts the articles not yet shown.  Moving down past the
last article shown, or RET on that line, shows the next page below the
text already there, the month continuing under its heading.  The pages
come from the entries read on opening, so an article added since does
not show.  N and P move by month."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-calm-archive-page-size 25))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "▾ Prolific Daily  3h")
      (execute-kbd-macro (kbd "RET"))
      (should (equal (elfeed-calm-test--view)
                     (elfeed-calm-test--prolific-archive 25)))
      (execute-kbd-macro (kbd "N"))
      (should (equal (elfeed-calm-test--line) "March 2026"))
      (execute-kbd-macro (kbd "N"))
      (should (equal (elfeed-calm-test--line) "February 2026"))
      (should (equal (should-error (execute-kbd-macro (kbd "P P")))
                     '(user-error "No previous month")))
      (should (equal (elfeed-calm-test--line) "March 2026"))
      (execute-kbd-macro (kbd "M-> p"))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily post 25"))
      (should (equal (elfeed-calm-test--view)
                     (elfeed-calm-test--prolific-archive 25)))
      (execute-kbd-macro (kbd "n"))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily post 26"))
      (should (bolp))
      (should (equal (elfeed-calm-test--view)
                     (elfeed-calm-test--prolific-archive 50)))
      (elfeed-calm-test--add-feed
       "https://prolific.example/feed" "Prolific Daily" '(0.01) 61)
      (elfeed-calm-test--goto "  … 10 older articles")
      (execute-kbd-macro (kbd "RET"))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily post 51"))
      (should (equal (elfeed-calm-test--view)
                     (elfeed-calm-test--prolific-archive 60)))
      (should (equal (should-error (execute-kbd-macro (kbd "N")))
                     '(user-error "No next month"))))))

(ert-deftest elfeed-calm-test-archive-refresh ()
  "g in an archive re-reads its feed, keeping point and what was shown.
It shows every article shown before, even if new articles push them
further down, with point and the window staying on the same article,
month heading or line of older articles."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-calm-archive-page-size 25))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "▾ Prolific Daily  3h")
      (execute-kbd-macro (kbd "RET"))
      (elfeed-calm-test--goto "  Prolific Daily post 25")
      (execute-kbd-macro (kbd "n"))
      (set-window-start nil (progn (elfeed-calm-test--goto
                                    "  Prolific Daily post 20")
                                   (point)))
      (elfeed-calm-test--goto "  Prolific Daily post 30")
      (elfeed-calm-test--add-feed
       "https://prolific.example/feed" "Prolific Daily" '(0.01 0.02) 61)
      (execute-kbd-macro (kbd "g"))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily post 30"))
      (should (equal (buffer-substring-no-properties (window-start) (point))
                     (mapconcat (lambda (n) (format "  Prolific Daily post %d\n" n))
                                (number-sequence 20 29))))
      (should (equal (elfeed-calm-test--view)
                     (replace-regexp-in-string
                      "^March 2026\n"
                      "\\&  Prolific Daily post 61\n  Prolific Daily post 62\n"
                      (elfeed-calm-test--prolific-archive 50))))
      (dolist (line '("February 2026" "  … 10 older articles"))
        (set-window-start nil (progn (elfeed-calm-test--goto
                                      "  Prolific Daily post 14")
                                     (point)))
        (elfeed-calm-test--goto line)
        (let ((above (buffer-substring-no-properties (window-start) (point))))
          (execute-kbd-macro (kbd "g"))
          (should (equal (elfeed-calm-test--line) line))
          (should (equal (buffer-substring-no-properties (window-start) (point))
                         above)))))))

(ert-deftest elfeed-calm-test-archive-search ()
  "/ shows only the archive's articles matching an Elfeed search filter.
The filter searches the feed's whole history, not only the pages
shown, and shows above the articles.  Without matches the archive
says so.  It shows the first page of matches, however many pages
were shown before, and every window showing it comes back to its
top, with point on its title.  Limit and age filters work as in Elfeed.
/ starts from the current filter, which accepted as is stays the
same, and an empty one shows every article again.  The search
buffer's filter stays as it is."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-calm-archive-page-size 25))
      (call-interactively #'elfeed-search)
      (let ((filter elfeed-search-filter))
        (call-interactively #'elfeed-calm)
        (elfeed-calm-test--goto "▾ Prolific Daily  3h")
        (execute-kbd-macro (kbd "RET"))
        (elfeed-calm-test--goto "  … 35 older articles")
        (execute-kbd-macro (kbd "RET"))
        (let ((other (split-window)))
          (dolist (window (list other (selected-window)))
            (with-selected-window window
              (set-window-start nil (progn (elfeed-calm-test--goto
                                            "  Prolific Daily post 20")
                                           (point)))
              (elfeed-calm-test--goto "  Prolific Daily post 22")))
          (execute-kbd-macro (kbd "/ post RET"))
          (dolist (window (list other (selected-window)))
            (should (= (window-start window) (point-min)))
            (should (= (window-point window) (point-min))))
          (delete-window other))
        (should (equal (elfeed-calm-test--view)
                       (elfeed-calm-test--prolific-archive 25 "post")))
        (execute-kbd-macro (kbd "/ C-a C-k post-5 RET"))
        (should (equal (elfeed-calm-test--view)
                       (concat "Prolific Daily\nFilter: post-5\n"
                               "\nMarch 2026\n  Prolific Daily post 5\n"
                               "\nFebruary 2026\n"
                               (mapconcat (lambda (n)
                                            (format "  Prolific Daily post %d\n" n))
                                          (number-sequence 50 59)))))
        (should (equal (elfeed-calm-test--line) "Prolific Daily"))
        (let ((view (elfeed-calm-test--view)))
          (execute-kbd-macro (kbd "/ RET"))
          (should (equal (elfeed-calm-test--view) view)))
        (execute-kbd-macro (kbd "/ -unread RET"))
        (should (equal (elfeed-calm-test--view)
                       "Prolific Daily
Filter: post-5 -unread

No articles match.
"))
        (execute-kbd-macro (kbd "/ C-a C-k #26 RET"))
        (should (equal (elfeed-calm-test--view)
                       (string-replace
                        "35 older articles" "1 older article"
                        (elfeed-calm-test--prolific-archive 25 "#26"))))
        (execute-kbd-macro (kbd "/ C-a C-k @2-days-ago SPC -unread RET"))
        (should (equal (elfeed-calm-test--view)
                       "Prolific Daily
Filter: @2-days-ago -unread

March 2026
  Prolific Daily post 1
"))
        (execute-kbd-macro (kbd "/ C-a C-k RET"))
        (should (equal (elfeed-calm-test--view)
                       (elfeed-calm-test--prolific-archive 25)))
        (should (equal elfeed-search-filter filter))
        (should (equal (buffer-local-value 'elfeed-search-filter
                                           (get-buffer "*elfeed-search*"))
                       filter))))))

(ert-deftest elfeed-calm-test-archive-articles ()
  "An archive's articles open, preview, browse and toggle as in the Reading Room.
Read status shows at once in the archive and the Reading Room.  An
article's n and p walk the archive's articles across months and pages,
only those matching its filter, and quitting returns to the archive on
the article last shown."
  (elfeed-calm-test-with-fixture
    (let* ((elfeed-calm-archive-page-size 25)
           (urls nil)
           (browse-url-browser-function (lambda (url &rest _) (push url urls))))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "▾ Prolific Daily  3h")
      (execute-kbd-macro (kbd "RET"))
      (let ((window (selected-window))
            (archive (current-buffer)))
        (elfeed-calm-test--goto "  Prolific Daily post 2")
        (execute-kbd-macro (kbd "RET"))
        (should (eq (selected-window) window))
        (should (string-prefix-p "Title: Prolific Daily post 2\n" (buffer-string)))
        (dolist (buffer (list archive (get-buffer "*elfeed-calm*")))
          (should (equal (elfeed-calm-test--dimmed buffer)
                         '("Prolific Daily post 1" "Prolific Daily post 2"))))
        (execute-kbd-macro (kbd "q"))
        (should (eq (window-buffer window) archive))
        (should (equal (elfeed-calm-test--line) "  Prolific Daily post 2"))
        (execute-kbd-macro (kbd "n u"))
        (should (equal (elfeed-calm-test--dimmed "*elfeed-calm*")
                       '("Prolific Daily post 1" "Prolific Daily post 2"
                         "Prolific Daily post 3")))
        (should (equal (elfeed-calm-test--line) "  Prolific Daily post 4"))
        (execute-kbd-macro (kbd "p u"))
        (elfeed-calm-test--goto "  Prolific Daily post 16")
        (execute-kbd-macro (kbd "RET n"))
        (should (string-prefix-p "Title: Prolific Daily post 17\n" (buffer-string)))
        (should (equal (with-current-buffer archive (elfeed-calm-test--line))
                       "  Prolific Daily post 17"))
        (execute-kbd-macro (kbd "q"))
        (elfeed-calm-test--goto "  Prolific Daily post 25")
        (execute-kbd-macro (kbd "RET n"))
        (should (string-prefix-p "Title: Prolific Daily post 26\n" (buffer-string)))
        (should (equal (with-current-buffer archive (elfeed-calm-test--view))
                       (elfeed-calm-test--prolific-archive 50)))
        (execute-kbd-macro (kbd "p q"))
        (should (equal (elfeed-calm-test--line) "  Prolific Daily post 25"))
        (should (equal (elfeed-calm-test--dimmed archive)
                       '("Prolific Daily post 1" "Prolific Daily post 2"
                         "Prolific Daily post 16" "Prolific Daily post 17"
                         "Prolific Daily post 25" "Prolific Daily post 26")))
        (elfeed-calm-test--goto "  Prolific Daily post 30")
        (execute-kbd-macro (kbd "SPC"))
        (should (eq (selected-window) window))
        (should (equal (elfeed-calm-test--line) "  Prolific Daily post 30"))
        (should (elfeed-tagged-p 'unread (elfeed-calm-test--entry
                                          "https://prolific.example/feed" 30)))
        (should (string-prefix-p "Title: Prolific Daily post 30\n"
                                 (with-current-buffer "*elfeed-entry*"
                                   (buffer-string))))
        (delete-other-windows)
        (execute-kbd-macro (kbd "n b"))
        (should (equal urls '("https://prolific.example/feed/post-31")))
        (should (member "Prolific Daily post 31" (elfeed-calm-test--dimmed archive)))
        (execute-kbd-macro (kbd "/ post-5 RET n RET"))
        (should (string-prefix-p "Title: Prolific Daily post 5\n" (buffer-string)))
        (execute-kbd-macro (kbd "n n"))
        (should (string-prefix-p "Title: Prolific Daily post 51\n" (buffer-string)))
        (execute-kbd-macro (kbd "q"))
        (should (eq (window-buffer window) archive))
        (should (equal (elfeed-calm-test--line) "  Prolific Daily post 51"))))))

(ert-deftest elfeed-calm-test-archive-quit-returns ()
  "q in an archive returns to the feed's heading in the Reading Room.
The heading is back on its row of the window, even if the Reading Room
was refreshed meanwhile and its lines moved.  q in another window
showing the archive returns to the window it was opened from.  If the
Reading Room is gone, q just quits the archive."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (let ((window (selected-window)))
      (set-window-start nil (progn (elfeed-calm-test--goto "▾ Served Blog  30d")
                                   (point)))
      (elfeed-calm-test--goto "▾ Dormant Diary  1y")
      (let ((above (buffer-substring-no-properties (window-start) (point))))
        (execute-kbd-macro (kbd "RET n n q"))
        (should (eq (selected-window) window))
        (should (equal (buffer-name) "*elfeed-calm*"))
        (should (equal (elfeed-calm-test--line) "▾ Dormant Diary  1y"))
        (should (equal (buffer-substring-no-properties (window-start) (point))
                       above))
        (execute-kbd-macro (kbd "RET"))
        (elfeed-calm-test--add-feed
         "https://quiet.example/feed" "Quiet Quarterly" '(40))
        (select-window (split-window))
        (switch-to-buffer "*elfeed-calm*")
        (execute-kbd-macro (kbd "g"))
        (switch-to-buffer "*elfeed-calm-archive*")
        (execute-kbd-macro (kbd "q"))
        (should (eq (selected-window) window))
        (should (equal (elfeed-calm-test--line) "▾ Dormant Diary  1y"))
        (should (equal (buffer-substring-no-properties (window-start) (point))
                       "
▾ Quiet Quarterly  40d
  Quiet Quarterly post 1

"))
        (execute-kbd-macro (kbd "RET"))
        (kill-buffer "*elfeed-calm*")
        (execute-kbd-macro (kbd "q"))
        (should (window-live-p window))
        (should-not (eq (window-buffer window)
                        (get-buffer "*elfeed-calm-archive*")))))))

(ert-deftest elfeed-calm-test-archive-evil-normal-state-keys ()
  "With `evil-mode', an archive's normal state has the Reading Room's keys.
RET opens the archive from a heading and an article from it, g j and
g k move by article, across pages, ] ] and [ [ by month, g O previews,
g o and g x browse, u toggles unread, s saves and g r refreshes.  S
searches, leaving / to evil's search.  J does nothing, TAB says there are no
filtered articles to fold and e no rule to edit, and q, Z Z and Z Q
return to the Reading Room."
  (elfeed-calm-test-with-fixture
    (unwind-protect
        (let* ((elfeed-calm-archive-page-size 25)
               (urls nil)
               (browse-url-browser-function (lambda (url &rest _) (push url urls))))
          (evil-mode 1)
          (call-interactively #'elfeed-calm)
          (elfeed-calm-test--goto "▾ Prolific Daily  3h")
          (execute-kbd-macro (kbd "RET"))
          (should (equal (buffer-name) "*elfeed-calm-archive*"))
          (should (eq evil-state 'normal))
          (execute-kbd-macro (kbd "g j g j"))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily post 2"))
          (execute-kbd-macro (kbd "g k"))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily post 1"))
          (execute-kbd-macro (kbd "] ]"))
          (should (equal (elfeed-calm-test--line) "February 2026"))
          (execute-kbd-macro (kbd "[ ["))
          (should (equal (elfeed-calm-test--line) "March 2026"))
          (execute-kbd-macro (kbd "J"))
          (should (equal (elfeed-calm-test--line) "March 2026"))
          (should (equal (should-error (execute-kbd-macro (kbd "TAB")))
                         '(user-error "No filtered articles")))
          (execute-kbd-macro (kbd "g j"))
          (should (equal (should-error (execute-kbd-macro (kbd "e")))
                         '(user-error "No rule excludes this article")))
          (elfeed-calm-test--goto "  Prolific Daily post 25")
          (execute-kbd-macro (kbd "g j"))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily post 26"))
          (execute-kbd-macro (kbd "u"))
          (should (equal (elfeed-calm-test--dimmed "*elfeed-calm-archive*")
                         '("Prolific Daily post 1" "Prolific Daily post 26")))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily post 27"))
          (execute-kbd-macro (kbd "g o g j g x"))
          (should (equal urls '("https://prolific.example/feed/post-28"
                                "https://prolific.example/feed/post-27")))
          (execute-kbd-macro (kbd "g j g O"))
          (should (equal (buffer-name) "*elfeed-calm-archive*"))
          (should (string-prefix-p "Title: Prolific Daily post 29\n"
                                   (with-current-buffer "*elfeed-entry*"
                                     (buffer-string))))
          (delete-other-windows)
          (execute-kbd-macro (kbd "g r"))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily post 29"))
          (should (equal (elfeed-calm-test--view)
                         (elfeed-calm-test--prolific-archive 50)))
          (execute-kbd-macro (kbd "/ post SPC 4 2 RET"))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily post 42"))
          (execute-kbd-macro (kbd "s"))
          (should (equal (elfeed-calm-test--line) "★ Prolific Daily post 42"))
          (execute-kbd-macro (kbd "S post-5 RET"))
          (should (equal (elfeed-calm-test--line) "Prolific Daily"))
          (should (equal (buffer-substring-no-properties (pos-bol 2) (pos-eol 2))
                         "Filter: post-5"))
          (execute-kbd-macro (kbd "g j RET"))
          (should (string-prefix-p "Title: Prolific Daily post 5\n" (buffer-string)))
          (switch-to-buffer "*elfeed-calm-archive*")
          (dolist (key '("q" "Z Z" "Z Q"))
            (execute-kbd-macro (kbd key))
            (should (equal (buffer-name) "*elfeed-calm*"))
            (should (equal (elfeed-calm-test--line) "▾ Prolific Daily  3h"))
            (execute-kbd-macro (kbd "RET"))
            (should (equal (buffer-name) "*elfeed-calm-archive*"))))
      (evil-mode -1))))

;;; Tiers

(defun elfeed-calm-test--set-tier (keys)
  "Run M-x elfeed-calm-set-tier and type KEYS at its prompts.
Return the prompts the command showed."
  (let* ((prompts nil)
         (minibuffer-setup-hook
          (cons (lambda () (push (minibuffer-prompt) prompts))
                minibuffer-setup-hook)))
    (execute-kbd-macro (kbd (concat "M-x elfeed-calm-set-tier RET " keys)))
    (cdr (nreverse prompts))))

(ert-deftest elfeed-calm-test-tiers-split-into-sections ()
  "Tiers set from a heading or an article split the Reading Room.
Favorites, Regular and Casual each start under a heading, recency
order within each, a Casual feed showing one article and a Library
feed nowhere, not even in j.  A section without feeds has no heading.
The tier prompt names the feed and defaults to its current tier.
Away from any feed the command reads a feed among all subscriptions,
which brings a Library feed back, and leaves point where it is.  With
every feed Regular again the view is the tierless one."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Served Journal post 2")
    (should (equal (elfeed-calm-test--set-tier "Cas TAB RET")
                   '("Tier of Served Journal (default Regular): ")))
    (elfeed-calm-test--goto "▾ Dormant Diary  1y")
    (elfeed-calm-test--set-tier "Favorites RET")
    (elfeed-calm-test--goto "  https://quiet.example/feed")
    (elfeed-calm-test--set-tier "Casual RET")
    (goto-char (point-min))
    (elfeed-calm-test--set-tier "Prolific TAB RET Library RET")
    (should (bobp))
    (should (equal (elfeed-calm-test--view) "Reading Room

Favorites

▾ Dormant Diary  1y
  Dormant Diary post 1
  Dormant Diary post 2
  Dormant Diary post 3

Regular

▾ Weekly Notes  3d
  Weekly Notes post 1
  Weekly Notes post 2
  Weekly Notes post 3

▾ Weekly Notes  3d
  Weekly Notes post 1
  https://beta.example/feed/post-2

▾ Served Blog  30d
  Served Blog post 1
  Served Blog post 2

  https://silent.example/feed

Casual

▾ Served Journal  1d
  Served Journal post 1

  https://quiet.example/feed
"))
    (let ((minibuffer-message-timeout 0))
      (execute-kbd-macro (kbd "j Prolific RET C-g")))
    (should (bobp))
    (should (equal (elfeed-calm-test--set-tier "Dormant TAB RET RET")
                   '("Feed: " "Tier of Dormant Diary (default Favorites): ")))
    (should (string-prefix-p "Reading Room\n\nFavorites\n\n▾ Dormant Diary  1y\n"
                             (elfeed-calm-test--view)))
    (elfeed-calm-test--set-tier "Prolific TAB RET Regular RET")
    (elfeed-calm-test--set-tier "Dormant TAB RET Regular RET")
    (elfeed-calm-test--set-tier "Served SPC J TAB RET Regular RET")
    (elfeed-calm-test--set-tier "https://q TAB RET Regular RET")
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))))

(ert-deftest elfeed-calm-test-tiers-belong-to-feed-ids ()
  "Each feed ID has its own tier, saved with Elfeed's database.
Of two feeds sharing a title, the second alone becomes a Favorite, and
a feed of an elfeed-protocol account is Casual on its own.  The tiers
survive Elfeed saving and reloading its database.  A subscription
added later is Regular at the next g."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  https://beta.example/feed/post-2")
    (elfeed-calm-test--set-tier "Favorites RET")
    (elfeed-calm-test--goto "▾ Served Blog  30d")
    (elfeed-calm-test--set-tier "Casual RET")
    (let ((view "Reading Room

Favorites

▾ Weekly Notes  3d
  Weekly Notes post 1
  https://beta.example/feed/post-2

Regular

▾ Prolific Daily  3h
  Prolific Daily post 1
  Prolific Daily post 2
  Prolific Daily post 3

▾ Served Journal  1d
  Served Journal post 1
  Served Journal post 2

▾ Weekly Notes  3d
  Weekly Notes post 1
  Weekly Notes post 2
  Weekly Notes post 3

▾ Dormant Diary  1y
  Dormant Diary post 1
  Dormant Diary post 2
  Dormant Diary post 3

  https://quiet.example/feed

  https://silent.example/feed

Casual

▾ Served Blog  30d
  Served Blog post 1
"))
      (should (equal (elfeed-calm-test--view) view))
      (elfeed-db-save)
      (kill-buffer "*elfeed-calm*")
      (setq elfeed-db nil elfeed-db-feeds nil elfeed-db-entries nil
            elfeed-db-index nil)
      (elfeed-db-load)
      (call-interactively #'elfeed-calm)
      (should (equal (elfeed-calm-test--view) view)))
    (push "https://new.example/feed" elfeed-feeds)
    (elfeed-calm-test--add-feed "https://new.example/feed" "New Voice" '(0.5))
    (execute-kbd-macro (kbd "g"))
    (should (string-search "Regular

▾ Prolific Daily  3h
  Prolific Daily post 1
  Prolific Daily post 2
  Prolific Daily post 3

▾ New Voice  12h
  New Voice post 1

▾ Served Journal  1d
" (elfeed-calm-test--view)))))

(ert-deftest elfeed-calm-test-set-tier-keeps-place ()
  "Setting a tier keeps point on its article or feed, on the same row.
An article no longer listed gives way to its feed's heading, and a
folded feed stays folded.  A feed sent to the Library leaves point on
the heading of the feed after it, or before it if none follows."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (cl-flet ((set-tier (line tier)
                (elfeed-calm-test--goto line)
                (set-window-start nil (pos-bol -2))
                (elfeed-calm-test--set-tier (concat tier " RET"))
                (should (= (count-lines (window-start) (pos-bol)) 3))))
      (set-tier "  Weekly Notes post 2" "Favorites")
      (should (equal (elfeed-calm-test--line) "  Weekly Notes post 2"))
      (set-tier "  Dormant Diary post 3" "Casual")
      (should (equal (elfeed-calm-test--line) "▾ Dormant Diary  1y"))
      (elfeed-calm-test--goto "▾ Served Blog  30d")
      (execute-kbd-macro (kbd "TAB"))
      (set-tier "▸ Served Blog  30d" "Favorites")
      (should (equal (elfeed-calm-test--line) "▸ Served Blog  30d"))
      (set-tier "  Served Journal post 2" "Library")
      (should (equal (get-text-property (point) 'elfeed-calm-feed-id)
                     "https://beta.example/feed"))
      (set-tier "  Dormant Diary post 1" "Library")
      (should (equal (elfeed-calm-test--line) "  https://silent.example/feed"))
      (should (equal (elfeed-calm-test--view) "Reading Room

Favorites

▾ Weekly Notes  3d
  Weekly Notes post 1
  Weekly Notes post 2
  Weekly Notes post 3

▸ Served Blog  30d

Regular

▾ Prolific Daily  3h
  Prolific Daily post 1
  Prolific Daily post 2
  Prolific Daily post 3

▾ Weekly Notes  3d
  Weekly Notes post 1
  https://beta.example/feed/post-2

  https://quiet.example/feed

  https://silent.example/feed
")))))

(ert-deftest elfeed-calm-test-section-headings ()
  "Section headings have their own face and hold no feed or article.
n, p, N and P pass over them, folding and RET there say there is no
feed or article, and g keeps point on one, or on the blank line
above it.  A tier set from Lisp shows at the next g."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "▾ Dormant Diary  1y")
    (elfeed-calm-test--set-tier "Favorites RET")
    (should (equal (seq-take (elfeed-calm-test--runs 'face) 3)
                   '(("Reading Room" . elfeed-calm-title)
                     ("Favorites" . elfeed-calm-section-heading)
                     ("Dormant Diary" . elfeed-calm-feed-heading))))
    (should (eq (face-attribute 'elfeed-calm-section-heading :foreground)
                'unspecified))
    (should (equal (face-attribute 'elfeed-calm-section-heading :inherit)
                   '(shadow bold)))
    (elfeed-calm-test--goto "  Dormant Diary post 3")
    (execute-kbd-macro (kbd "n"))
    (should (equal (elfeed-calm-test--line) "  Prolific Daily post 1"))
    (execute-kbd-macro (kbd "p"))
    (should (equal (elfeed-calm-test--line) "  Dormant Diary post 3"))
    (execute-kbd-macro (kbd "N"))
    (should (equal (elfeed-calm-test--line) "▾ Prolific Daily  3h"))
    (execute-kbd-macro (kbd "P"))
    (should (equal (elfeed-calm-test--line) "▾ Dormant Diary  1y"))
    (elfeed-calm-test--goto "Regular")
    (should (equal (should-error (execute-kbd-macro (kbd "TAB")))
                   '(user-error "No feed on this line")))
    (should (equal (should-error (execute-kbd-macro (kbd "RET")))
                   '(user-error "No article on this line")))
    (setf (elfeed-meta (elfeed-db-get-feed "https://alpha.example/feed")
                       :elfeed-calm-tier)
          'favorites)
    (should (string-prefix-p "Reading Room\n\nFavorites\n\n▾ Dormant Diary  1y\n"
                             (elfeed-calm-test--view)))
    (execute-kbd-macro (kbd "g"))
    (should (equal (elfeed-calm-test--line) "Regular"))
    (should (string-prefix-p "Reading Room\n\nFavorites\n\n▾ Weekly Notes  3d\n"
                             (elfeed-calm-test--view)))
    (forward-line -1)
    (execute-kbd-macro (kbd "g"))
    (should (equal (buffer-substring-no-properties (pos-bol) (pos-eol 2))
                   "\nRegular"))))

(ert-deftest elfeed-calm-test-casual-feed-elsewhere ()
  "A Casual feed's archive has its whole history.
Without Favorites, the Regular section still starts under its heading.
An article walk from the Reading Room passes through the Casual feed's
one article and stops there.  The tier command does nothing in an
archive."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "▾ Prolific Daily  3h")
    (elfeed-calm-test--set-tier "Casual RET")
    (should (string-prefix-p "Reading Room\n\nRegular\n\n▾ Served Journal  1d\n"
                             (elfeed-calm-test--view)))
    (execute-kbd-macro (kbd "RET"))
    (should (equal (elfeed-calm-test--view)
                   (elfeed-calm-test--prolific-archive 60)))
    (should (equal (should-error (elfeed-calm-test--set-tier ""))
                   '(user-error
                     "Tiers are set in the Reading Room, not in an archive")))
    (execute-kbd-macro (kbd "q"))
    (elfeed-calm-test--goto "  https://silent.example/feed")
    (execute-kbd-macro (kbd "p RET n"))
    (should (string-prefix-p "Title: Prolific Daily post 1\n" (buffer-string)))
    (should (equal (should-error (execute-kbd-macro (kbd "n")))
                   '(user-error "No next article")))
    (execute-kbd-macro (kbd "p"))
    (should (string-prefix-p "Title: Dormant Diary post 3\n" (buffer-string)))))

(ert-deftest elfeed-calm-test-all-in-library ()
  "With every subscription in the Library the Reading Room says so."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-feeds '("https://alpha.example/feed")))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "▾ Weekly Notes  3d")
      (elfeed-calm-test--set-tier "Library RET")
      (should (equal (elfeed-calm-test--view) "Reading Room

Every subscription is in the Library.  Bring one back with t, or from the directory (d).
")))))

;;; The directory

(defconst elfeed-calm-test--directory-view
  "Directory

  Dormant Diary  1y
  https://quiet.example/feed
  https://silent.example/feed
  Prolific Daily  3h
  Served Blog  30d
  Served Journal  1d
  Weekly Notes  3d
  Weekly Notes  3d
"
  "The directory's text for the fixture, every feed Regular.")

(defconst elfeed-calm-test--tiered-directory-view
  "Directory

Favorites
  Dormant Diary  1y

Regular
  https://quiet.example/feed
  https://silent.example/feed
  Served Blog  30d
  Weekly Notes  3d

Casual
  Served Journal  1d

Library
  Prolific Daily  3h
  Weekly Notes  3d
"
  "The directory's text for the fixture with the tiers of
`elfeed-calm-test--set-fixture-tiers'.")

(defun elfeed-calm-test--set-fixture-tiers ()
  "Set tiers from the Reading Room with M-x elfeed-calm-set-tier.
Dormant Diary becomes a Favorite, Served Journal Casual, and Prolific
Daily and the first Weekly Notes go to the Library."
  (elfeed-calm-test--goto "▾ Dormant Diary  1y")
  (elfeed-calm-test--set-tier "Favorites RET")
  (elfeed-calm-test--goto "▾ Served Journal  1d")
  (elfeed-calm-test--set-tier "Casual RET")
  (elfeed-calm-test--goto "▾ Prolific Daily  3h")
  (elfeed-calm-test--set-tier "Library RET")
  (elfeed-calm-test--goto "  Weekly Notes post 3")
  (elfeed-calm-test--set-tier "Library RET"))

(ert-deftest elfeed-calm-test-directory-lists-subscriptions ()
  "d opens the directory: every subscription, by title within tiers.
It replaces the Reading Room in its window, read-only, and lists every
subscribed feed on a line of its own, untitled ones by feed ID, in the
order of their titles ignoring case, two feeds of one title by feed ID.
Each line shows how long ago its feed published, as in the Reading
Room.  Once a feed is not Regular, the feeds are under a heading per
tier, Library feeds included, in tier order and by title within each."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (let ((window (selected-window)))
      (execute-kbd-macro (kbd "d"))
      (should (eq (selected-window) window))
      (should (equal (buffer-name) "*elfeed-calm-directory*"))
      (should (eq major-mode 'elfeed-calm-directory-mode))
      (should-error (insert "x") :type 'buffer-read-only)
      (should (bobp))
      (should (equal (elfeed-calm-test--view)
                     elfeed-calm-test--directory-view))
      (should (equal (last (mapcar #'cdr (elfeed-calm-test--runs
                                          'elfeed-calm-feed-id))
                           2)
                     '("https://alpha.example/feed"
                       "https://beta.example/feed")))
      (should (equal (seq-take (elfeed-calm-test--runs 'face) 4)
                     '(("Directory" . elfeed-calm-title)
                       ("Dormant Diary" . elfeed-calm-feed-heading)
                       ("1y" . elfeed-calm-age)
                       ("https://quiet.example/feed" . elfeed-calm-feed-heading))))
      (should (equal (seq-take (elfeed-calm-test--runs 'display) 1)
                     '((" " . (space :align-to (- right 3))))))
      (execute-kbd-macro (kbd "q"))
      (elfeed-calm-test--set-fixture-tiers)
      (execute-kbd-macro (kbd "d"))
      (should (equal (elfeed-calm-test--view)
                     elfeed-calm-test--tiered-directory-view)))))

(ert-deftest elfeed-calm-test-directory-navigation ()
  "In the directory n and p move by feed, N and P by tier, j to a feed.
At either end they stay put and say so.  j offers every subscription,
Library feeds included.  The folding keys do nothing."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--set-fixture-tiers)
    (execute-kbd-macro (kbd "d n"))
    (should (equal (elfeed-calm-test--line) "  Dormant Diary  1y"))
    (should (bolp))
    (execute-kbd-macro (kbd "n n"))
    (should (equal (elfeed-calm-test--line) "  https://silent.example/feed"))
    (execute-kbd-macro (kbd "p p"))
    (should (equal (should-error (execute-kbd-macro (kbd "p")))
                   '(user-error "No previous feed")))
    (should (equal (elfeed-calm-test--line) "  Dormant Diary  1y"))
    (execute-kbd-macro (kbd "N"))
    (should (equal (elfeed-calm-test--line) "Regular"))
    (execute-kbd-macro (kbd "N N"))
    (should (equal (elfeed-calm-test--line) "Library"))
    (should (equal (should-error (execute-kbd-macro (kbd "N")))
                   '(user-error "No next section")))
    (execute-kbd-macro (kbd "n n"))
    (should (equal (get-text-property (point) 'elfeed-calm-feed-id)
                   "https://alpha.example/feed"))
    (should (equal (should-error (execute-kbd-macro (kbd "n")))
                   '(user-error "No next feed")))
    (execute-kbd-macro (kbd "P"))
    (should (equal (elfeed-calm-test--line) "Library"))
    (execute-kbd-macro (kbd "P P P"))
    (should (equal (elfeed-calm-test--line) "Favorites"))
    (should (equal (should-error (execute-kbd-macro (kbd "P")))
                   '(user-error "No previous section")))
    (execute-kbd-macro (kbd "j Prolific TAB RET"))
    (should (equal (elfeed-calm-test--line) "  Prolific Daily  3h"))
    (execute-kbd-macro
     (kbd "j Weekly SPC Notes SPC (https://beta.example/feed) RET"))
    (should (equal (get-text-property (point) 'elfeed-calm-feed-id)
                   "https://beta.example/feed"))
    (dolist (key '("TAB" "<backtab>"))
      (execute-kbd-macro (kbd key))
      (should (equal (elfeed-calm-test--view)
                     elfeed-calm-test--tiered-directory-view))
      (should (equal (get-text-property (point) 'elfeed-calm-feed-id)
                     "https://beta.example/feed")))))

(ert-deftest elfeed-calm-test-directory-opens-archive ()
  "RET on a feed in the directory opens its archive, q goes back.
The archive of a Library feed opens too.  Quitting the archive puts
point on the feed's line, on the row it was on.  A feed without
articles has no archive."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--set-fixture-tiers)
    (execute-kbd-macro (kbd "d"))
    (let ((window (selected-window)))
      (set-window-start nil (progn (elfeed-calm-test--goto "Casual") (point)))
      (elfeed-calm-test--goto "  Prolific Daily  3h")
      (execute-kbd-macro (kbd "RET"))
      (should (eq (selected-window) window))
      (should (equal (buffer-name) "*elfeed-calm-archive*"))
      (should (equal (elfeed-calm-test--view)
                     (elfeed-calm-test--prolific-archive 60)))
      (execute-kbd-macro (kbd "n n q"))
      (should (eq (selected-window) window))
      (should (equal (buffer-name) "*elfeed-calm-directory*"))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily  3h"))
      (should (equal (buffer-substring-no-properties (window-start) (point))
                     "Casual\n  Served Journal  1d\n\nLibrary\n"))
      (elfeed-calm-test--goto "  https://quiet.example/feed")
      (should (equal (should-error (execute-kbd-macro (kbd "RET")))
                     '(user-error "This feed has no articles"))))))

(ert-deftest elfeed-calm-test-directory-quit-returns ()
  "q in the directory returns to the window and buffer it came from.
The Reading Room comes back with point and window start as they were,
even after an archive was visited from the directory, and d in the
directory, which redraws it, keeps that.  Opened from an archive or
another buffer, the directory returns there.  If that buffer is gone,
q just quits."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (let ((window (selected-window)))
      (set-window-start nil (progn (elfeed-calm-test--goto "▾ Served Journal  1d")
                                   (point)))
      (elfeed-calm-test--goto "  Weekly Notes post 2")
      (let ((pos (point))
            (start (window-start)))
        (execute-kbd-macro (kbd "d"))
        (elfeed-calm-test--goto "  Served Blog  30d")
        (execute-kbd-macro (kbd "RET q d q"))
        (should (eq (selected-window) window))
        (should (equal (buffer-name) "*elfeed-calm*"))
        (should (= (point) pos))
        (should (= (window-start) start))))
    (switch-to-buffer "*Messages*")
    (call-interactively #'elfeed-calm-directory)
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--directory-view))
    (execute-kbd-macro (kbd "q"))
    (should (equal (buffer-name) "*Messages*"))
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "▾ Dormant Diary  1y")
    (execute-kbd-macro (kbd "RET n d q"))
    (should (equal (buffer-name) "*elfeed-calm-archive*"))
    (should (equal (elfeed-calm-test--line) "  Dormant Diary post 1"))
    (execute-kbd-macro (kbd "q"))
    (execute-kbd-macro (kbd "d"))
    (kill-buffer "*elfeed-calm*")
    (execute-kbd-macro (kbd "q"))
    (should-not (equal (buffer-name) "*elfeed-calm-directory*"))))

(ert-deftest elfeed-calm-test-directory-refresh ()
  "The directory stays as drawn until g, which keeps point on its feed.
A feed's new title and a new subscription change nothing until g,
which shows them in title order, with point on the same feed, wherever
it moved, on the same row.  G fetches every feed and redraws once the
fetch is done."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (execute-kbd-macro (kbd "d"))
    (elfeed-calm-test--add-feed
     "https://silent.example/feed" "A Silent Type" '(2))
    (push "https://new.example/feed" elfeed-feeds)
    (elfeed-calm-test--add-feed "https://new.example/feed" "New Voice" '(0.5))
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--directory-view))
    (set-window-start nil (progn (elfeed-calm-test--goto "  Dormant Diary  1y")
                                 (point)))
    (elfeed-calm-test--goto "  https://silent.example/feed")
    (execute-kbd-macro (kbd "g"))
    (should (equal (elfeed-calm-test--view) "Directory

  A Silent Type  2d
  Dormant Diary  1y
  https://quiet.example/feed
  New Voice  12h
  Prolific Daily  3h
  Served Blog  30d
  Served Journal  1d
  Weekly Notes  3d
  Weekly Notes  3d
"))
    (should (equal (elfeed-calm-test--line) "  A Silent Type  2d"))
    (should (equal (buffer-substring-no-properties (window-start) (point))
                   "Directory\n\n"))
    (elfeed-calm-test--goto "  Served Blog  30d")
    (execute-kbd-macro (kbd "G"))
    (should (equal (elfeed-calm-test--message) "Fetching feeds..."))
    (elfeed-calm-test--add-feed
     "fever+https://reader@fever.example/api/fever.php::https://blog.example/atom"
     "Served Blog" '(0.01) 3)
    (should (string-search "  Served Blog  30d\n" (elfeed-calm-test--view)))
    (elfeed-calm-test--answer)
    (elfeed-calm-test--look)
    (should (equal (elfeed-calm-test--message) "Fetching feeds...done"))
    (should (equal (elfeed-calm-test--line) "  Served Blog  14m"))))

(ert-deftest elfeed-calm-test-directory-set-tier ()
  "M-x elfeed-calm-set-tier in the directory acts on the feed on its line.
A Library feed comes back, a feed sent to the Library stays listed,
and point stays on the feed, in its new tier, on the same row."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--set-fixture-tiers)
    (execute-kbd-macro (kbd "d"))
    (elfeed-calm-test--goto "  Prolific Daily  3h")
    (set-window-start nil (pos-bol -1))
    (should (equal (elfeed-calm-test--set-tier "Favorites RET")
                   '("Tier of Prolific Daily (default Library): ")))
    (should (equal (elfeed-calm-test--line) "  Prolific Daily  3h"))
    (should (= (count-lines (window-start) (pos-bol)) 2))
    (elfeed-calm-test--goto "  Served Blog  30d")
    (elfeed-calm-test--set-tier "Library RET")
    (should (equal (elfeed-calm-test--line) "  Served Blog  30d"))
    (should (equal (elfeed-calm-test--view) "Directory

Favorites
  Dormant Diary  1y
  Prolific Daily  3h

Regular
  https://quiet.example/feed
  https://silent.example/feed
  Weekly Notes  3d

Casual
  Served Journal  1d

Library
  Served Blog  30d
  Weekly Notes  3d
"))))

(ert-deftest elfeed-calm-test-directory-empty ()
  "Without subscriptions the directory shows a hint and no feeds."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-feeds nil))
      (call-interactively #'elfeed-calm-directory)
      (should (equal (elfeed-calm-test--view)
                     "Directory\n\nNo subscriptions.  Add feed URLs to `elfeed-feeds'.\n")))))

(ert-deftest elfeed-calm-test-directory-evil-normal-state-keys ()
  "With `evil-mode', d opens the directory in normal state too.
There g j and g k move by feed, ] ] and [ [ by tier and J jumps to a
feed, while j and k still move by line.  RET opens a feed's archive,
whose q returns to the directory, g r redraws, keeping point on its
feed, and q, Z Z and Z Q return to the Reading Room."
  (elfeed-calm-test-with-fixture
    (unwind-protect
        (progn
          (evil-mode 1)
          (call-interactively #'elfeed-calm)
          (elfeed-calm-test--set-fixture-tiers)
          (elfeed-calm-test--goto "▾ Served Blog  30d")
          (dolist (key '("q" "Z Z" "Z Q"))
            (execute-kbd-macro (kbd "d"))
            (should (equal (buffer-name) "*elfeed-calm-directory*"))
            (should (eq evil-state 'normal))
            (execute-kbd-macro (kbd key))
            (should (equal (buffer-name) "*elfeed-calm*"))
            (should (equal (elfeed-calm-test--line) "▾ Served Blog  30d")))
          (execute-kbd-macro (kbd "d g j"))
          (should (equal (elfeed-calm-test--line) "  Dormant Diary  1y"))
          (execute-kbd-macro (kbd "j"))
          (should (equal (elfeed-calm-test--line) ""))
          (execute-kbd-macro (kbd "k g j"))
          (should (equal (elfeed-calm-test--line) "  https://quiet.example/feed"))
          (execute-kbd-macro (kbd "g k"))
          (should (equal (elfeed-calm-test--line) "  Dormant Diary  1y"))
          (execute-kbd-macro (kbd "] ] ] ]"))
          (should (equal (elfeed-calm-test--line) "Casual"))
          (execute-kbd-macro (kbd "[ ["))
          (should (equal (elfeed-calm-test--line) "Regular"))
          (execute-kbd-macro (kbd "J Prolific TAB RET"))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily  3h"))
          (execute-kbd-macro (kbd "RET"))
          (should (equal (buffer-name) "*elfeed-calm-archive*"))
          (execute-kbd-macro (kbd "q"))
          (should (equal (buffer-name) "*elfeed-calm-directory*"))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily  3h"))
          (elfeed-calm-test--add-feed
           "https://prolific.example/feed" "A Prolific Daily" '(0.01) 61)
          (execute-kbd-macro (kbd "g r"))
          (should (equal (elfeed-calm-test--line) "  A Prolific Daily  14m"))
          (should (string-search "\nLibrary\n  A Prolific Daily  14m\n  Weekly"
                                 (elfeed-calm-test--view))))
      (evil-mode -1))))

;;; Tier keys

(defun elfeed-calm-test--press (keys line message)
  "Type KEYS, then check that point is on LINE, on the screen row it was.
Check too that the echo area says MESSAGE."
  (let ((row (count-lines (window-start) (pos-bol))))
    (execute-kbd-macro (kbd keys))
    (should (equal (elfeed-calm-test--line) line))
    (should (= (count-lines (window-start) (pos-bol)) row))
    (should (equal (elfeed-calm-test--message) message))))

(defconst elfeed-calm-test--served-journal
  "▾ Served Journal  1d
  Served Journal post 1
  Served Journal post 2

"
  "The lines of Served Journal in `elfeed-calm-test--fixture-view'.")

(ert-deftest elfeed-calm-test-promote-and-demote ()
  "> and < move the feed on a heading or article line one tier up or down.
The Reading Room is redrawn at once, with point on the same line of
the feed, in its new section, on the same row, so that pressing again
acts on the same feed, and the echo area names the feed and its new
tier.  A feed demoted to the Library leaves point on its neighbour's
heading.  Promoting a Favorite changes nothing and says so."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "▾ Served Journal  1d")
    (set-window-start nil (pos-bol -2))
    (elfeed-calm-test--press ">" "▾ Served Journal  1d"
                             "Served Journal: Favorites")
    (should (string-prefix-p (concat "Reading Room\n\nFavorites\n\n"
                                     elfeed-calm-test--served-journal
                                     "Regular\n\n▾ Prolific Daily  3h\n")
                             (elfeed-calm-test--view)))
    (let ((view (elfeed-calm-test--view))
          (pos (point)))
      (should (equal (should-error (execute-kbd-macro (kbd ">")))
                     '(user-error "Already in Favorites")))
      (should (equal (elfeed-calm-test--view) view))
      (should (= (point) pos)))
    (elfeed-calm-test--press "<" "▾ Served Journal  1d"
                             "Served Journal: Regular")
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))
    (elfeed-calm-test--press "<" "▾ Served Journal  1d" "Served Journal: Casual")
    (should (string-suffix-p "\nCasual\n\n▾ Served Journal  1d\n  Served Journal post 1\n"
                             (elfeed-calm-test--view)))
    (elfeed-calm-test--press "<" "  https://silent.example/feed"
                             "Served Journal: Library")
    (let ((view (string-replace elfeed-calm-test--served-journal ""
                                elfeed-calm-test--fixture-view)))
      (should (equal (elfeed-calm-test--view) view))
      (elfeed-calm-test--goto "  Prolific Daily post 1")
      (set-window-start nil (pos-bol -2))
      (elfeed-calm-test--press "<" "  Prolific Daily post 1"
                               "Prolific Daily: Casual")
      (should (string-suffix-p
               "\nCasual\n\n▾ Prolific Daily  3h\n  Prolific Daily post 1\n"
               (elfeed-calm-test--view)))
      (elfeed-calm-test--press ">" "  Prolific Daily post 1"
                               "Prolific Daily: Regular")
      (should (equal (elfeed-calm-test--view) view)))))

(ert-deftest elfeed-calm-test-toggle-favorite ()
  "* makes the feed on a heading or article line a Favorite, or Regular again.
From Regular or Casual it goes to Favorites, from Favorites to Regular,
and the echo area says so."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  https://beta.example/feed/post-2")
    (set-window-start nil (pos-bol -2))
    (let ((favorite "Reading Room

Favorites

▾ Weekly Notes  3d
  Weekly Notes post 1
  https://beta.example/feed/post-2

Regular

▾ Prolific Daily  3h
"))
      (elfeed-calm-test--press "*" "  https://beta.example/feed/post-2"
                               "Weekly Notes: Favorites")
      (should (string-prefix-p favorite (elfeed-calm-test--view)))
      (elfeed-calm-test--press "*" "  https://beta.example/feed/post-2"
                               "Weekly Notes: Regular")
      (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))
      (elfeed-calm-test--press "<" "▾ Weekly Notes  3d" "Weekly Notes: Casual")
      (elfeed-calm-test--press "*" "▾ Weekly Notes  3d" "Weekly Notes: Favorites")
      (should (string-prefix-p favorite (elfeed-calm-test--view))))))

(ert-deftest elfeed-calm-test-library-keeps-everything ()
  "m, or < step by step, sends a feed to the Library and nothing else.
The feed leaves the Reading Room, with point on its neighbour's
heading and the echo area naming it.  It stays subscribed, its entries
stay stored with their read state, standard Elfeed search finds them,
the directory lists it and its archive has its whole history.  > in
the directory brings it back to the Reading Room."
  (elfeed-calm-test-with-fixture
    (cl-flet ((stored ()
                (let (entries)
                  (elfeed-db-visit (entry)
                    (push (cons (elfeed-entry-id entry)
                                (elfeed-entry-tags entry))
                          entries))
                  entries)))
      (let ((feeds (copy-tree elfeed-feeds))
            (entries (stored)))
        (call-interactively #'elfeed-calm)
        (elfeed-calm-test--goto "  Served Blog post 2")
        (set-window-start nil (pos-bol -2))
        (elfeed-calm-test--press "m" "▾ Dormant Diary  1y" "Served Blog: Library")
        (elfeed-calm-test--goto "▾ Prolific Daily  3h")
        (set-window-start nil (point-min))
        (elfeed-calm-test--press "<" "▾ Prolific Daily  3h" "Prolific Daily: Casual")
        (elfeed-calm-test--press "<" "  https://silent.example/feed"
                                 "Prolific Daily: Library")
        (should-not (string-match-p "Prolific\\|Served Blog"
                                    (elfeed-calm-test--view)))
        (should (equal elfeed-feeds feeds))
        (should (equal (stored) entries)))
      (let ((elfeed-search-filter "=Prolific\\|Served.Blog"))
        (call-interactively #'elfeed-search)
        (should (= (count-lines (point-min) (point-max)) 62))))
    (call-interactively #'elfeed-calm)
    (execute-kbd-macro (kbd "d"))
    (should (string-suffix-p "\nLibrary\n  Prolific Daily  3h\n  Served Blog  30d\n"
                             (elfeed-calm-test--view)))
    (elfeed-calm-test--goto "  Served Blog  30d")
    (execute-kbd-macro (kbd "RET"))
    (should (equal (elfeed-calm-test--view) "Served Blog

February 2026
  Served Blog post 1

January 2026
  Served Blog post 2
"))
    (execute-kbd-macro (kbd "q"))
    (elfeed-calm-test--goto "  Prolific Daily  3h")
    (elfeed-calm-test--press ">" "  Prolific Daily  3h" "Prolific Daily: Casual")
    (execute-kbd-macro (kbd "q g"))
    (should (string-suffix-p
             "\nCasual\n\n▾ Prolific Daily  3h\n  Prolific Daily post 1\n"
             (elfeed-calm-test--view)))))

(ert-deftest elfeed-calm-test-tier-keys-in-directory ()
  "In the directory the tier keys act on the feed on point's line.
The feed stays listed, in its new tier, with point on it on the same
row, even in the Library.  Demoting a Library feed changes nothing
and says so."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--set-fixture-tiers)
    (execute-kbd-macro (kbd "d"))
    (elfeed-calm-test--goto "  Prolific Daily  3h")
    (set-window-start nil (pos-bol -2))
    (let ((pos (point)))
      (should (equal (should-error (execute-kbd-macro (kbd "<")))
                     '(user-error "Already in the Library")))
      (should (equal (elfeed-calm-test--view)
                     elfeed-calm-test--tiered-directory-view))
      (should (= (point) pos)))
    (dolist (step '((">" . "Casual") (">" . "Regular") (">" . "Favorites")
                    ("*" . "Regular") ("*" . "Favorites") ("<" . "Regular")
                    ("m" . "Library")))
      (elfeed-calm-test--press (car step) "  Prolific Daily  3h"
                               (concat "Prolific Daily: " (cdr step)))
      (should (string-search (format "\n%s\n" (cdr step))
                             (elfeed-calm-test--view))))
    (should (equal (elfeed-calm-test--view)
                   elfeed-calm-test--tiered-directory-view))
    (execute-kbd-macro (kbd "t Fav TAB RET"))
    (should (equal (elfeed-calm-test--line) "  Prolific Daily  3h"))
    (should (string-prefix-p
             "Directory\n\nFavorites\n  Dormant Diary  1y\n  Prolific Daily  3h\n"
             (elfeed-calm-test--view)))
    ;; The Reading Room, not redrawn since, still has Served Blog in
    ;; Regular, but < starts from the tier it is in.
    (elfeed-calm-test--goto "  Served Blog  30d")
    (execute-kbd-macro (kbd "* q"))
    (elfeed-calm-test--goto "▾ Served Blog  30d")
    (set-window-start nil (pos-bol -2))
    (elfeed-calm-test--press "<" "▾ Served Blog  30d" "Served Blog: Regular")))

(ert-deftest elfeed-calm-test-tier-keys-need-a-feed ()
  "Away from a feed, the tier keys other than t change nothing and say so.
On the title line, a blank line or a section heading of the Reading
Room or directory, they ask for nothing.  t there reads the feed with
completion, then its tier."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (execute-kbd-macro (kbd "t Dorm TAB RET Cas TAB RET"))
    (should (bobp))
    (should (string-suffix-p "\nCasual\n\n▾ Dormant Diary  1y\n  Dormant Diary post 1\n"
                             (elfeed-calm-test--view)))
    (dolist (lines '(("Reading Room" "" "Regular" "Casual")
                     ("Directory" "Regular" "Casual")))
      (let ((view (elfeed-calm-test--view)))
        (dolist (line lines)
          (elfeed-calm-test--goto line)
          (let ((pos (point)))
            (dolist (key '(">" "<" "*" "m"))
              (should (equal (should-error (execute-kbd-macro (kbd key)))
                             '(user-error "No feed on this line")))
              (should (equal (elfeed-calm-test--view) view))
              (should (= (point) pos))))))
      (execute-kbd-macro (kbd "d")))))

(ert-deftest elfeed-calm-test-tier-keys-refused-in-archive ()
  "In an archive the tier keys change no tier and say so."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "▾ Prolific Daily  3h")
    (execute-kbd-macro (kbd "RET"))
    (elfeed-calm-test--goto "  Prolific Daily post 2")
    (dolist (key '("t" ">" "<" "*" "m"))
      (should (equal (should-error (execute-kbd-macro (kbd key)))
                     '(user-error
                       "Tiers are set in the Reading Room, not in an archive")))
      (should (equal (elfeed-calm-test--view)
                     (elfeed-calm-test--prolific-archive 60))))
    (execute-kbd-macro (kbd "q g"))
    (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))))

(ert-deftest elfeed-calm-test-tier-keys-evil-normal-state ()
  "With `evil-mode', the tier keys are the same in normal state.
They replace evil's t, >, <, * and m in the Reading Room and the
directory."
  (elfeed-calm-test-with-fixture
    (unwind-protect
        (progn
          (evil-mode 1)
          (call-interactively #'elfeed-calm)
          (should (eq evil-state 'normal))
          (elfeed-calm-test--goto "▾ Served Journal  1d")
          (set-window-start nil (pos-bol -2))
          (elfeed-calm-test--press ">" "▾ Served Journal  1d"
                                   "Served Journal: Favorites")
          (elfeed-calm-test--press "<" "▾ Served Journal  1d"
                                   "Served Journal: Regular")
          (elfeed-calm-test--press "*" "▾ Served Journal  1d"
                                   "Served Journal: Favorites")
          (execute-kbd-macro (kbd "t Cas TAB RET"))
          (should (string-suffix-p "\nCasual\n\n▾ Served Journal  1d\n  Served Journal post 1\n"
                                   (elfeed-calm-test--view)))
          (elfeed-calm-test--press "m" "  https://silent.example/feed"
                                   "Served Journal: Library")
          (execute-kbd-macro (kbd "d"))
          (elfeed-calm-test--goto "  Served Journal  1d")
          (set-window-start nil (pos-bol -2))
          (dolist (step '((">" . "Casual") ("*" . "Favorites") ("<" . "Regular")
                          ("m" . "Library")))
            (elfeed-calm-test--press (car step) "  Served Journal  1d"
                                     (concat "Served Journal: " (cdr step))))
          (execute-kbd-macro (kbd "t Reg TAB RET"))
          (should (equal (elfeed-calm-test--view)
                         elfeed-calm-test--directory-view)))
      (evil-mode -1))))

;;; Exclusion rules

(ert-deftest elfeed-calm-test-rules-exclude-articles ()
  "A feed's rules hide the articles they match from the Reading Room.
Each kind of rule hides its articles and no others, regexps ignoring
case, and the next articles not excluded take the slots, the newest
one for a Casual feed.  The feed's age and place follow its newest
article not excluded, in the Reading Room and the directory.  A feed
whose every article is excluded is listed without articles or age,
after those with articles, and RET still opens its archive.  Rules
leave other feeds alone, of the same title too, and a feed of an
elfeed-protocol account has rules of its own.  The archive, in its
Filtered section, and Elfeed search still list the excluded articles,
whose tags stay as they were.
n and p, and next in an opened article, pass over excluded articles."
  (elfeed-calm-test-with-fixture
    ;; Prolific Daily's post 2 gets the podcast tag, post 3 a guest among
    ;; its authors and post 8 an author whose email, not name, starts
    ;; with guest.  Posts 1 to 4 have content of 4 words and posts 5 to
    ;; 9 of 2, 3, 6, 5 and 4 words, post 6's only once its markup,
    ;; holding more words, is gone.  Served Blog is Casual.
    (let* ((prolific "https://prolific.example/feed")
           (blog "fever+https://reader@fever.example/api/fever.php::https://blog.example/atom")
           (elfeed-calm-rules
            `((,prolific (title . "PROLIFIC DAILY POST 1$") (tag . podcast)
                         (author . "^guest") (url . "/POST-4$")
                         (shorter-than . 3) (longer-than . 5))
              ("https://alpha.example/feed" (title . "post 1"))
              (,blog (title . "post 1"))
              ("https://dormant.example/feed" (url . "dormant"))))
           tags)
      (elfeed-tag (elfeed-calm-test--entry prolific 2) 'podcast)
      (setf (elfeed-meta (elfeed-calm-test--entry prolific 3) :authors)
            '((:name "Staff") (:name "Guest Writer"))
            (elfeed-meta (elfeed-calm-test--entry prolific 8) :authors)
            '((:name "Staff" :email "guest@prolific.example"))
            (elfeed-meta (elfeed-db-get-feed blog) :elfeed-calm-tier) 'casual)
      (cl-loop for n from 1
               for content in (append (make-list 4 "Four words of content")
                                      '("<p>Two words</p>"
                                        "<p>Three <a href=\"x y z\">small</a> words.</p>"
                                        "<p>one two three four five six</p>"
                                        "one two three four five"
                                        "<p>one <em>two</em>\nthree four</p>"))
               do (setf (elfeed-entry-content (elfeed-calm-test--entry prolific n))
                        (elfeed-ref content)))
      (elfeed-db-visit (entry)
        (push (elfeed-entry-tags entry) tags))
      (call-interactively #'elfeed-calm)
      (should (equal (elfeed-calm-test--view) "Reading Room

Regular

▾ Served Journal  1d
  Served Journal post 1
  Served Journal post 2

▾ Prolific Daily  1d
  Prolific Daily post 6
  Prolific Daily post 8
  Prolific Daily post 9

▾ Weekly Notes  3d
  Weekly Notes post 1
  https://beta.example/feed/post-2

▾ Weekly Notes  10d
  Weekly Notes post 2
  Weekly Notes post 3

  Dormant Diary

  https://quiet.example/feed

  https://silent.example/feed

Casual

▾ Served Blog  60d
  Served Blog post 2
"))
      (execute-kbd-macro (kbd "d"))
      (should (equal (elfeed-calm-test--view) "Directory

Regular
  Dormant Diary
  https://quiet.example/feed
  https://silent.example/feed
  Prolific Daily  1d
  Served Journal  1d
  Weekly Notes  10d
  Weekly Notes  3d

Casual
  Served Blog  60d
"))
      (execute-kbd-macro (kbd "q"))
      (elfeed-calm-test--goto "  Dormant Diary")
      (should (equal (should-error (execute-kbd-macro (kbd "TAB")))
                     '(user-error "This feed has no articles")))
      (execute-kbd-macro (kbd "RET"))
      (should (equal (elfeed-calm-test--view) "Dormant Diary

▸ Filtered (3)
"))
      (execute-kbd-macro (kbd "q"))
      (let ((elfeed-search-filter "=Prolific\\|Dormant"))
        (call-interactively #'elfeed-search)
        (should (= (count-lines (point-min) (point-max)) 63)))
      (should (equal (let (now)
                       (elfeed-db-visit (entry)
                         (push (elfeed-entry-tags entry) now))
                       now)
                     tags))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "  Prolific Daily post 6")
      (execute-kbd-macro (kbd "n"))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily post 8"))
      (execute-kbd-macro (kbd "p RET n"))
      (should (string-prefix-p "Title: Prolific Daily post 8\n" (buffer-string))))))

;;; The Filtered section

(defun elfeed-calm-test--filter-prolific ()
  "Return rules excluding Prolific Daily's posts 1 to 5 and 7.
Post 1 gets the podcast tag too, post 2 the podcast tag alone and post 3
a guest among its authors.  Every post has content of 4 words but post
5, of 1, and post 7, of 6 once its markup is gone."
  (let ((prolific "https://prolific.example/feed"))
    (elfeed-tag (elfeed-calm-test--entry prolific 1) 'podcast)
    (elfeed-tag (elfeed-calm-test--entry prolific 2) 'podcast)
    (setf (elfeed-meta (elfeed-calm-test--entry prolific 3) :authors)
          '((:name "Staff") (:name "Guest Writer")))
    (dotimes (n 60)
      (setf (elfeed-entry-content (elfeed-calm-test--entry prolific (1+ n)))
            (elfeed-ref (pcase (1+ n)
                          (5 "<p>Word</p>")
                          (7 "<p>one <em>two</em> three four five six</p>")
                          (_ "Four words of content")))))
    `((,prolific (title . "post 1$") (tag . podcast) (author . "^guest")
                 (url . "/POST-4$") (shorter-than . 3) (longer-than . 5))
      ("https://dormant.example/feed" (url . "dormant")))))

(ert-deftest elfeed-calm-test-archive-filtered-section ()
  "An archive lists the articles its feed's rules exclude under Filtered.
The section precedes the months, folded, with the count of its
articles, and N stops at its heading.  TAB anywhere unfolds it, newest
first, each article explained by the first rule that excludes it, the
explanation keeping its face as read state changes, and folds it
again, point inside it going to its heading and elsewhere staying on
its line.  TAB does not refresh: an entry stored meanwhile shows at g.
Months, pages and the count of older articles are of the other
articles.  The fold survives g and /, which filters both sections, a
result limit counting both, and the section is folded when an archive
opens.  A feed whose every article is excluded has an archive of the
section alone, from the directory too."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-calm-rules (elfeed-calm-test--filter-prolific))
          (elfeed-calm-archive-page-size 5)
          (folded "Prolific Daily

▸ Filtered (6)

March 2026
  Prolific Daily post 6
  Prolific Daily post 8
  Prolific Daily post 9
  Prolific Daily post 10
  Prolific Daily post 11
  … 49 older articles
"))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "▾ Prolific Daily  1d")
      (execute-kbd-macro (kbd "RET"))
      (should (equal (elfeed-calm-test--view) folded))
      (execute-kbd-macro (kbd "N"))
      (should (equal (elfeed-calm-test--line) "▸ Filtered (6)"))
      (execute-kbd-macro (kbd "n"))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily post 6"))
      (elfeed-calm-test--add-feed "https://prolific.example/feed"
                                  "Prolific Daily" '(0) 99)
      (elfeed-tag (elfeed-calm-test--entry "https://prolific.example/feed" 99)
                  'podcast)
      (execute-kbd-macro (kbd "TAB"))
      (should (equal (elfeed-calm-test--view)
                     (string-replace "▸ Filtered (6)\n" "▾ Filtered (6)
  Prolific Daily post 1 — title matches \"post 1$\"
  Prolific Daily post 2 — tagged podcast
  Prolific Daily post 3 — author Guest Writer matches \"^guest\"
  Prolific Daily post 4 — link matches \"/POST-4$\"
  Prolific Daily post 5 — 1 word, shorter than 3
  Prolific Daily post 7 — 6 words, longer than 5
" folded)))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily post 6"))
      (should (equal (seq-take (elfeed-calm-test--runs 'face) 4)
                     '(("Prolific Daily" . elfeed-calm-title)
                       ("Filtered (6)" . elfeed-calm-feed-heading)
                       ("Prolific Daily post 1" . elfeed-calm-read-article)
                       (" — title matches \"post 1$\"" . elfeed-calm-explanation))))
      (execute-kbd-macro (kbd "p"))
      (should (equal (elfeed-calm-test--line)
                     "  Prolific Daily post 7 — 6 words, longer than 5"))
      (elfeed-calm-test--goto "  Prolific Daily post 1 — title matches \"post 1$\"")
      (execute-kbd-macro (kbd "u"))
      (should (equal (seq-take (elfeed-calm-test--runs 'face) 3)
                     '(("Prolific Daily" . elfeed-calm-title)
                       ("Filtered (6)" . elfeed-calm-feed-heading)
                       (" — title matches \"post 1$\"" . elfeed-calm-explanation))))
      (elfeed-calm-test--goto "March 2026")
      (forward-line -1)
      (execute-kbd-macro (kbd "TAB"))
      (should (equal (buffer-substring-no-properties (pos-bol 0) (pos-eol 2))
                     "▸ Filtered (6)\n\nMarch 2026"))
      (set-window-start nil (point-min))
      (execute-kbd-macro (kbd "TAB"))
      (should (equal (buffer-substring-no-properties (window-start) (point))
                     "  Prolific Daily post 4 — link matches \"/POST-4$\"
  Prolific Daily post 5 — 1 word, shorter than 3
  Prolific Daily post 7 — 6 words, longer than 5
"))
      (elfeed-calm-test--goto "  … 49 older articles")
      (execute-kbd-macro (kbd "RET"))
      (elfeed-calm-test--goto
       "  Prolific Daily post 3 — author Guest Writer matches \"^guest\"")
      (execute-kbd-macro (kbd "g"))
      (should (equal (elfeed-calm-test--line)
                     "  Prolific Daily post 3 — author Guest Writer matches \"^guest\""))
      (should (string-prefix-p "Prolific Daily

▾ Filtered (7)
  Prolific Daily post 99 — tagged podcast
  Prolific Daily post 1 — title matches \"post 1$\"
" (elfeed-calm-test--view)))
      (should (string-suffix-p "  Prolific Daily post 16\n  … 44 older articles\n"
                               (elfeed-calm-test--view)))
      (execute-kbd-macro (kbd "TAB"))
      (should (equal (elfeed-calm-test--line) "▸ Filtered (7)"))
      (execute-kbd-macro (kbd "TAB / post.[2-6]$ RET"))
      (should (equal (elfeed-calm-test--view) "Prolific Daily
Filter: post.[2-6]$

▾ Filtered (4)
  Prolific Daily post 2 — tagged podcast
  Prolific Daily post 3 — author Guest Writer matches \"^guest\"
  Prolific Daily post 4 — link matches \"/POST-4$\"
  Prolific Daily post 5 — 1 word, shorter than 3

March 2026
  Prolific Daily post 6
"))
      (execute-kbd-macro (kbd "/ C-a C-k post.6$ RET"))
      (should (equal (elfeed-calm-test--view) "Prolific Daily
Filter: post.6$

March 2026
  Prolific Daily post 6
"))
      (execute-kbd-macro (kbd "/ C-a C-k #3 RET"))
      (should (equal (elfeed-calm-test--view) "Prolific Daily
Filter: #3

▾ Filtered (3)
  Prolific Daily post 99 — tagged podcast
  Prolific Daily post 1 — title matches \"post 1$\"
  Prolific Daily post 2 — tagged podcast
"))
      (execute-kbd-macro (kbd "q RET"))
      (should (equal (elfeed-calm-test--view)
                     (string-replace "(6)" "(7)" folded)))
      (execute-kbd-macro (kbd "q d"))
      (elfeed-calm-test--goto "  Dormant Diary")
      (execute-kbd-macro (kbd "RET TAB"))
      (should (equal (elfeed-calm-test--view) "Dormant Diary

▾ Filtered (3)
  Dormant Diary post 1 — link matches \"dormant\"
  Dormant Diary post 2 — link matches \"dormant\"
  Dormant Diary post 3 — link matches \"dormant\"
")))))

(defun elfeed-calm-test--saved-rules ()
  "Return `elfeed-calm-rules' as the next Emacs session starts with it.
That session loads `custom-file', as an init file would, then this
package."
  (with-temp-buffer
    (call-process (expand-file-name invocation-name invocation-directory)
                  nil '(t nil) nil "-Q" "--batch" "-l" custom-file
                  "--eval" (format "(setq load-path '%S)" load-path)
                  "-l" "elfeed-calm" "--eval" "(prin1 elfeed-calm-rules)")
    (car (read-from-string (buffer-string)))))

(ert-deftest elfeed-calm-test-archive-edit-rule ()
  "e on an excluded article edits or removes the rule that excludes it.
It reads the rule as Lisp from the rule as it is, and sets and saves
`elfeed-calm-rules' with the new rule in the old one's place, or
without it on empty input, along with a feed left without rules.  The
archive is redrawn with point on the article, the Reading Room only at
its g.  A value the option does not accept is refused, the rules
unchanged."
  (elfeed-calm-test-with-fixture
    (setq elfeed-calm-rules (elfeed-calm-test--filter-prolific))
    (let ((prolific "https://prolific.example/feed")
          (room (progn (call-interactively #'elfeed-calm)
                       (elfeed-calm-test--view))))
      (elfeed-calm-test--goto "▾ Prolific Daily  1d")
      (execute-kbd-macro (kbd "RET TAB"))
      (elfeed-calm-test--goto "  Prolific Daily post 2 — tagged podcast")
      (execute-kbd-macro (kbd "e C-e C-b M-DEL video RET"))
      (should (equal elfeed-calm-rules
                     `((,prolific (title . "post 1$") (tag . video)
                                  (author . "^guest") (url . "/POST-4$")
                                  (shorter-than . 3) (longer-than . 5))
                       ("https://dormant.example/feed" (url . "dormant")))))
      (should (equal (elfeed-calm-test--line) "  Prolific Daily post 2"))
      (let ((rules elfeed-calm-rules))
        (elfeed-calm-test--goto
         "  Prolific Daily post 1 — title matches \"post 1$\"")
        (dolist (input '("(title SPC . SPC \"[\")" "(title"))
          (should (equal (should-error
                          (execute-kbd-macro
                           (kbd (concat "e C-a C-k " input " RET"))))
                         `(user-error
                           ,(format "Not a rule: %s"
                                    (string-replace " SPC " " " input))))))
        (should (eq elfeed-calm-rules rules)))
      (execute-kbd-macro (kbd "e C-a C-k RET"))
      (should (equal (car elfeed-calm-rules)
                     `(,prolific (tag . video) (author . "^guest")
                                 (url . "/POST-4$") (shorter-than . 3)
                                 (longer-than . 5))))
      (execute-kbd-macro (kbd "q"))
      (elfeed-calm-test--goto "  Dormant Diary")
      (execute-kbd-macro (kbd "RET TAB n e C-a C-k RET"))
      (should (equal (mapcar #'car elfeed-calm-rules) (list prolific)))
      (execute-kbd-macro (kbd "q"))
      (should (equal (elfeed-calm-test--view) room))
      (execute-kbd-macro (kbd "g"))
      (elfeed-calm-test--goto "▾ Dormant Diary  1y")
      (should (equal (elfeed-calm-test--saved-rules) elfeed-calm-rules)))))

(ert-deftest elfeed-calm-test-rules-apply-at-redraw ()
  "A rule set, or a tag a rule matches, shows at the next g.
Until then the Reading Room stays as drawn.  At g the article goes,
the next one takes its slot, the heading's age follows, and point on
the article falls back to its feed's heading."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-calm-rules nil))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "  Prolific Daily post 2")
      (setq elfeed-calm-rules '(("https://prolific.example/feed"
                                 (title . "post 1$") (tag . podcast))))
      (elfeed-tag (elfeed-calm-test--entry "https://prolific.example/feed" 2)
                  'podcast)
      (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))
      (execute-kbd-macro (kbd "g"))
      (should (equal (elfeed-calm-test--line) "▾ Prolific Daily  15h"))
      (should (string-prefix-p "Reading Room

▾ Prolific Daily  15h
  Prolific Daily post 3
  Prolific Daily post 4
  Prolific Daily post 5

▾ Served Journal  1d
" (elfeed-calm-test--view))))))

;;; Excluding an article

(defun elfeed-calm-test--exclude (keys)
  "Press x and type KEYS at its prompts.
Return an element per prompt shown, in order: (PROMPT INPUT SHOWN),
where INPUT is the input the prompt started from and SHOWN the
completions it offered, or else the text of *elfeed-calm-preview*,
with its properties, from its window's point on if another window
than the one x was pressed in shows it."
  (let* ((shown nil)
         (minibuffer-setup-hook
          (cons (lambda ()
                  (push (list (minibuffer-prompt) (minibuffer-contents)
                              (if minibuffer-completion-table
                                  (all-completions "" minibuffer-completion-table)
                                (when-let* ((window (get-buffer-window
                                                     "*elfeed-calm-preview*")))
                                  (unless (eq window (minibuffer-selected-window))
                                    (with-current-buffer (window-buffer window)
                                      (buffer-substring (window-point window)
                                                        (point-max)))))))
                        shown))
                minibuffer-setup-hook)))
    (execute-kbd-macro (kbd (concat "x " keys)))
    (nreverse shown)))

(defun elfeed-calm-test--tags ()
  "Return the tags of every stored entry, newest first."
  (let (tags)
    (elfeed-db-visit (entry)
      (push (elfeed-entry-tags entry) tags))
    (nreverse tags)))

(ert-deftest elfeed-calm-test-exclude-article ()
  "x adds a rule excluding the article on this line to its feed's rules.
The rules offered match the article's title, each of its tags but
unread, each of its authors and its link, whole, and its length one
word either side, but none for a missing title or fewer than no
words; the title's is the default.  The rule chosen is edited as
Lisp, then the feed's stored articles it matches show, newest first,
from the feed's title in another window until y adds it after the feed's
rules and saves `elfeed-calm-rules' for the next session.  The
Reading Room is redrawn, point on the feed's heading once the article
goes.  No entry is deleted or tagged."
  (elfeed-calm-test-with-fixture
    (let* ((prolific "https://prolific.example/feed")
           (dormant '("https://dormant.example/feed" (tag . nothing)))
           (post-2 (elfeed-calm-test--entry prolific 2)))
      (elfeed-tag (elfeed-calm-test--entry prolific 1) 'podcast)
      (elfeed-tag post-2 'podcast)
      (setf (elfeed-meta post-2 :authors) '((:name "Ann Lee"))
            (elfeed-entry-content post-2) (elfeed-ref "<p>Two <em>words</em></p>"))
      (setq elfeed-calm-rules `((,prolific (title . "post 9$")) ,dormant))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "  Prolific Daily post 2")
      (let ((tags (elfeed-calm-test--tags))
            shown)
        (should (equal (setq shown (elfeed-calm-test--exclude "(ta TAB RET RET y"))
                       `(("Rule to add (default (title . \"^Prolific Daily post 2$\")): "
                          ""
                          ("(title . \"^Prolific Daily post 2$\")"
                           "(tag . podcast)"
                           "(author . \"^Ann Lee$\")"
                           "(url . \"^https://prolific\\\\.example/feed/post-2$\")"
                           "(shorter-than . 3)"
                           "(longer-than . 1)"))
                         ("Rule: " "(tag . podcast)" nil)
                         ("Add this rule? (y or n) " "" "Prolific Daily
Rule: (tag . podcast)

▾ Filtered (2)
  Prolific Daily post 1 — tagged podcast
  Prolific Daily post 2 — tagged podcast
"))))
        (should (eq (get-text-property 0 'face (nth 2 (nth 2 shown)))
                    'elfeed-calm-title))
        (should (equal elfeed-calm-rules
                       `((,prolific (title . "post 9$") (tag . podcast)) ,dormant)))
        (should (equal (elfeed-calm-test--line) "▾ Prolific Daily  15h"))
        (should (string-prefix-p "Reading Room

▾ Prolific Daily  15h
  Prolific Daily post 3
  Prolific Daily post 4
  Prolific Daily post 5

▾ Served Journal  1d
" (elfeed-calm-test--view)))
        (elfeed-calm-test--goto "  Prolific Daily post 3")
        (elfeed-calm-test--exclude "RET C-a C-k (shorter-than SPC . SPC 10) RET y")
        (should (equal (car elfeed-calm-rules)
                       `(,prolific (title . "post 9$") (tag . podcast)
                                   (shorter-than . 10))))
        (should (equal (elfeed-calm-test--saved-rules) elfeed-calm-rules))
        (should (equal (elfeed-calm-test--line) "  Prolific Daily"))
        (should (equal (elfeed-calm-test--tags) tags))
        (elfeed-calm-test--goto "  https://beta.example/feed/post-2")
        (should (equal (car (elfeed-calm-test--exclude "C-g"))
                       '("Rule to add (default (url . \"^https://beta\\\\.example/feed/post-2$\")): "
                         ""
                         ("(url . \"^https://beta\\\\.example/feed/post-2$\")"
                          "(shorter-than . 1)"))))))))

(ert-deftest elfeed-calm-test-exclude-declined ()
  "Declining, cancelling or refusing x changes nothing.
After n at the preview, C-g at any of x's prompts, or empty input for
the rule, which is not a removal here, the rules are as they were and
unsaved, the Reading Room is as drawn, point and the windows as they
were, and the preview is gone.  x works on articles only."
  (elfeed-calm-test-with-fixture
    (setq elfeed-calm-rules '(("https://prolific.example/feed" (title . "post 9$"))))
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Prolific Daily post 2")
    (let ((rules elfeed-calm-rules)
          (view (elfeed-calm-test--view))
          (pos (point))
          (window (selected-window)))
      (should (nth 2 (nth 2 (elfeed-calm-test--exclude "RET RET n"))))
      (dolist (keys '("C-g" "RET C-g" "RET RET C-g"))
        (elfeed-calm-test--exclude keys))
      (should (equal (should-error (elfeed-calm-test--exclude "RET C-a C-k RET"))
                     '(user-error "Not a rule: ")))
      (should (eq elfeed-calm-rules rules))
      (should-not (file-exists-p custom-file))
      (should (equal (elfeed-calm-test--view) view))
      (should (= (point) pos))
      (should (one-window-p))
      (should (eq (selected-window) window))
      (should-not (get-buffer "*elfeed-calm-preview*"))
      (elfeed-calm-test--goto "▾ Prolific Daily  3h")
      (should (equal (should-error (execute-kbd-macro (kbd "x")))
                     '(user-error "No article on this line"))))))

(ert-deftest elfeed-calm-test-exclude-in-archive ()
  "x in an archive redraws the archive alone.
The article goes to the Filtered section, point to its month's
heading when the section is folded and staying on the article when it
is not.  The Reading Room is left as drawn."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-calm-archive-page-size 3)
          (room (progn (call-interactively #'elfeed-calm)
                       (elfeed-calm-test--view))))
      (elfeed-calm-test--goto "▾ Prolific Daily  3h")
      (execute-kbd-macro (kbd "RET"))
      (elfeed-calm-test--goto "  Prolific Daily post 2")
      (elfeed-calm-test--exclude "RET RET y")
      (should (equal (elfeed-calm-test--view) "Prolific Daily

▸ Filtered (1)

March 2026
  Prolific Daily post 1
  Prolific Daily post 3
  Prolific Daily post 4
  … 56 older articles
"))
      (should (equal (elfeed-calm-test--line) "March 2026"))
      (execute-kbd-macro (kbd "TAB"))
      (elfeed-calm-test--goto "  Prolific Daily post 3")
      (elfeed-calm-test--exclude "(u TAB RET RET y")
      (should (equal (elfeed-calm-test--line)
                     "  Prolific Daily post 3 — link matches \"^https://prolific\\\\.example/feed/post-3$\""))
      (should (equal (with-current-buffer "*elfeed-calm*" (elfeed-calm-test--view))
                     room)))))

(ert-deftest elfeed-calm-test-exclude-evil-normal-state ()
  "With `evil-mode', x adds a rule in normal state too."
  (elfeed-calm-test-with-fixture
    (unwind-protect
        (progn
          (evil-mode 1)
          (call-interactively #'elfeed-calm)
          (should (eq evil-state 'normal))
          (elfeed-calm-test--goto "  Prolific Daily post 2")
          (elfeed-calm-test--exclude "RET RET y")
          (should (equal elfeed-calm-rules
                         '(("https://prolific.example/feed"
                            (title . "^Prolific Daily post 2$"))))))
      (evil-mode -1))))

;;; Switching views

(defun elfeed-calm-test--open-view (view)
  "Open VIEW, a symbol, the way a user would from the Reading Room."
  (call-interactively #'elfeed-calm)
  (pcase view
    ('archive (elfeed-calm-test--goto "▾ Served Blog  30d")
              (execute-kbd-macro (kbd "RET")))
    ('directory (execute-kbd-macro (kbd "d")))
    ('favorites (call-interactively #'elfeed-calm-favorites))
    ('saved (call-interactively #'elfeed-calm-saved))))

(defun elfeed-calm-test--check-switches (prefix keys)
  "From every view, type PREFIX and each of KEYS and check the view.
KEYS has a character for each of the five views.  The view opens in
the selected window, with its buffer, mode and title."
  (dolist (view '(room archive directory favorites saved))
    (pcase-dolist (`(,index ,name ,mode ,title)
                   '((0 "*elfeed-calm*" elfeed-calm-mode "Reading Room")
                     (1 "*elfeed-calm-directory*" elfeed-calm-directory-mode
                      "Directory")
                     (2 "*elfeed-search*" elfeed-search-mode nil)
                     (3 "*elfeed-calm-favorites*" elfeed-calm-favorites-mode
                      "Favorites")
                     (4 "*elfeed-calm-saved*" elfeed-calm-saved-mode "Saved")))
      (elfeed-calm-test--open-view view)
      (let ((window (selected-window)))
        (execute-kbd-macro (kbd (format "%s%c" prefix (aref keys index))))
        (should (eq (selected-window) window))
        (should (equal (buffer-name) name))
        (should (eq major-mode mode))
        (when title
          (should (string-prefix-p (concat title "\n")
                                   (elfeed-calm-test--view))))))))

(ert-deftest elfeed-calm-test-switch-views ()
  "1 to 5 switch every view to the Reading Room, directory, Elfeed's
search buffer, Favorites and Saved, in the selected window.  6 stays
unbound, a digit argument, for Highlights.  3 is the search buffer
even with `elfeed-entry-point' set to `elfeed-calm'."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-entry-point #'elfeed-calm))
      (elfeed-calm-test--check-switches "" "12345"))
    (elfeed-calm-test--open-view 'room)
    (should (eq (key-binding (kbd "6")) #'digit-argument))))

(ert-deftest elfeed-calm-test-switch-views-evil-normal-state ()
  "With `evil-mode', g t and r, d, e, f or s switch views in normal state.
The digits stay evil's counts, and g t h stays unbound, for Highlights."
  (elfeed-calm-test-with-fixture
    (unwind-protect
        (progn
          (evil-mode 1)
          (elfeed-calm-test--check-switches "g t " "rdefs")
          (elfeed-calm-test--open-view 'favorites)
          (should (eq evil-state 'normal))
          (elfeed-calm-test--open-view 'room)
          (should-not (commandp (key-binding (kbd "g t h"))))
          (elfeed-calm-test--goto "▾ Prolific Daily  3h")
          (execute-kbd-macro (kbd "2 j"))
          (should (equal (elfeed-calm-test--line) "  Prolific Daily post 2")))
      (evil-mode -1))))

(ert-deftest elfeed-calm-test-views-keep-their-state ()
  "Each view has a buffer of its own, with its own point and folds.
Switching back to a view finds it as it was left, redrawn."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (dolist (heading '("▾ Served Blog  30d" "▾ Dormant Diary  1y"))
      (elfeed-calm-test--goto heading)
      (execute-kbd-macro (kbd "*")))
    (elfeed-calm-test--goto "  Served Journal post 2")
    (execute-kbd-macro (kbd "4"))
    (elfeed-calm-test--goto "▾ Served Blog  30d")
    (execute-kbd-macro (kbd "TAB n"))
    (should (equal (elfeed-calm-test--line) "  Dormant Diary post 1"))
    (execute-kbd-macro (kbd "1"))
    (should (equal (elfeed-calm-test--line) "  Served Journal post 2"))
    (should (string-search "\n▾ Served Blog  30d\n  Served Blog post 1\n"
                           (elfeed-calm-test--view)))
    (execute-kbd-macro (kbd "4"))
    (should (equal (elfeed-calm-test--line) "  Dormant Diary post 1"))
    (should (equal (elfeed-calm-test--view) "Favorites

▸ Served Blog  30d

▾ Dormant Diary  1y
  Dormant Diary post 1
  Dormant Diary post 2
  Dormant Diary post 3
"))))

;;; Favorites

(ert-deftest elfeed-calm-test-favorites ()
  "4 shows the Reading Room narrowed to its Favorites, with its keys.
Favorites come in recency order with the articles their rules leave,
without a tier heading.  A feed leaving Favorites leaves the view at
once, point going to the next feed, or the one before the last, and
read state follows along."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (dolist (heading '("▾ Dormant Diary  1y" "▾ Served Blog  30d"
                       "▾ Served Journal  1d"))
      (elfeed-calm-test--goto heading)
      (execute-kbd-macro (kbd "*")))
    (setq elfeed-calm-rules
          '(("https://dormant.example/feed" (title . "post 2$"))))
    (execute-kbd-macro (kbd "4"))
    (should (equal (elfeed-calm-test--view) "Favorites

▾ Served Journal  1d
  Served Journal post 1
  Served Journal post 2

▾ Served Blog  30d
  Served Blog post 1
  Served Blog post 2

▾ Dormant Diary  1y
  Dormant Diary post 1
  Dormant Diary post 3
"))
    (elfeed-calm-test--goto "  Served Blog post 1")
    (execute-kbd-macro (kbd "RET"))
    (should (equal (buffer-name) "*elfeed-entry*"))
    (execute-kbd-macro (kbd "q"))
    (should (equal (buffer-name) "*elfeed-calm-favorites*"))
    (should (equal (elfeed-calm-test--dimmed "*elfeed-calm-favorites*")
                   '("Served Blog post 1")))
    (elfeed-calm-test--goto "  Served Journal post 2")
    (execute-kbd-macro (kbd "<"))
    (should (equal (elfeed-calm-test--line) "▾ Served Blog  30d"))
    (execute-kbd-macro (kbd "N m"))
    (should (equal (elfeed-calm-test--line) "▾ Served Blog  30d"))
    (execute-kbd-macro (kbd "*"))
    (should (equal (elfeed-calm-test--view) "Favorites

No Favorites.  Make a feed one with * in the Reading Room or directory.
"))))

;;; Saved

(ert-deftest elfeed-calm-test-saved ()
  "5 lists every stored article tagged saved, by feed, with the view's keys.
An article tagged saved with Elfeed's + is listed, and so are saved
articles beyond a feed's latest, of a Library feed, of a feed no
longer subscribed, and excluded by rules, whose content is not read.
Each feed shows all its saved articles, newest first, and feeds come
in the order of their newest saved article, each line starting with
★.  Untagging takes the ★ off at once and the article out at the next
g."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (execute-kbd-macro (kbd "5"))
    (should (equal (elfeed-calm-test--view) "Saved

No saved articles.  Save one with s on its line in any view.
"))
    (execute-kbd-macro (kbd "3"))
    (goto-char (point-min))
    (search-forward "Former Favourite post 1")
    (execute-kbd-macro (kbd "+ saved RET"))
    (let ((prolific "https://prolific.example/feed"))
      (dolist (entry `((,prolific . 1) (,prolific . 40) (,prolific . 2)
                       ("https://dormant.example/feed" . 3)
                       ("fever+https://reader@fever.example/api/fever.php::https://journal.example/rss" . 2)))
        (elfeed-tag (elfeed-calm-test--entry (car entry) (cdr entry)) 'saved))
      (setq elfeed-calm-rules `((,prolific (shorter-than . 1000)))))
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "▾ Dormant Diary  1y")
    (execute-kbd-macro (kbd "m"))
    (let ((view "Saved

▾ Former Favourite  1h
★ Former Favourite post 1

▾ Prolific Daily  3h
★ Prolific Daily post 1
★ Prolific Daily post 2
★ Prolific Daily post 40

▾ Served Journal  2d
★ Served Journal post 2

▾ Dormant Diary  1y
★ Dormant Diary post 3
"))
      (cl-letf (((symbol-function 'elfeed-deref)
                 (lambda (&rest _) (error "Content read"))))
        (execute-kbd-macro (kbd "5")))
      (should (equal (elfeed-calm-test--view) view))
      (elfeed-calm-test--goto "★ Prolific Daily post 40")
      (execute-kbd-macro (kbd "u"))
      (should (equal (elfeed-calm-test--dimmed "*elfeed-calm-saved*")
                     '("Prolific Daily post 1" "Prolific Daily post 40")))
      (elfeed-calm-test--goto "▾ Former Favourite  1h")
      (execute-kbd-macro (kbd "RET"))
      (should (equal (buffer-name) "*elfeed-calm-archive*"))
      (execute-kbd-macro (kbd "q"))
      (should (equal (buffer-name) "*elfeed-calm-saved*"))
      (should (equal (elfeed-calm-test--line) "▾ Former Favourite  1h"))
      (elfeed-untag (elfeed-calm-test--entry "https://prolific.example/feed" 2)
                    'saved)
      (should (equal (elfeed-calm-test--view)
                     (string-replace "★ Prolific Daily post 2\n"
                                     "  Prolific Daily post 2\n" view)))
      (execute-kbd-macro (kbd "g"))
      (should (equal (elfeed-calm-test--view)
                     (string-replace "★ Prolific Daily post 2\n" "" view))))))

;;; Saving articles

(ert-deftest elfeed-calm-test-toggle-saved ()
  "s toggles the saved tag of the article on the line, marking it with ★.
The ★ takes the line's first space, leaving the title's column and
face, the article's read state and point alone, and the line works
with the other article keys.  The space before the title stretches to
column 2, saved or not, so the title starts there however wide the ★.
Off an article, s says there is none."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (let ((entry (elfeed-calm-test--goto "  Served Journal post 1"))
          (stretch '(space :align-to 2)))
      (should (equal (get-text-property (1+ (pos-bol)) 'display) stretch))
      (execute-kbd-macro (kbd "s"))
      (should (equal (elfeed-calm-test--line) "★ Served Journal post 1"))
      (should (equal (get-text-property (1+ (pos-bol)) 'display) stretch))
      (execute-kbd-macro (kbd "g"))
      (should (equal (elfeed-calm-test--line) "★ Served Journal post 1"))
      (should (equal (get-text-property (1+ (pos-bol)) 'display) stretch))
      (should (equal (elfeed-calm-test--dimmed) '("Prolific Daily post 1")))
      (execute-kbd-macro (kbd "p n u"))
      (should (equal (elfeed-calm-test--dimmed)
                     '("Prolific Daily post 1" "Served Journal post 1")))
      (execute-kbd-macro (kbd "p s"))
      (should-not (elfeed-tagged-p 'saved entry))
      (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))
      (should (equal (elfeed-calm-test--dimmed)
                     '("Prolific Daily post 1" "Served Journal post 1"))))
    (elfeed-calm-test--goto "▾ Served Journal  1d")
    (should (equal (should-error (execute-kbd-macro (kbd "s")))
                   '(user-error "No article on this line")))))

(ert-deftest elfeed-calm-test-saved-mark-follows-tags ()
  "An article saved or unsaved anywhere gains or loses its ★ in place.
With s in an archive, with + and - in Elfeed's search buffer, from Lisp
along with its unread tag, or by a sync that changes tags without the
tag hooks and then adds entries, its lines change in every view.
Neither point, even after the ★, nor the window moves, and g keeps
the ★."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (set-window-start nil (progn (elfeed-calm-test--goto "▾ Served Journal  1d")
                                 (point)))
    (elfeed-calm-test--goto "  Served Journal post 2")
    (forward-char)
    (let* ((journal "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss")
           (room (current-buffer))
           (pos (point))
           (start (window-start))
           (other (split-window))
           archive)
      (cl-flet ((lines (buffer)
                  (with-current-buffer buffer
                    (save-excursion
                      (cl-loop for n in '(1 2)
                               collect (progn (goto-char (point-min))
                                              (search-forward
                                               (format "Served Journal post %d" n))
                                              (elfeed-calm-test--line)))))))
        (with-selected-window other
          (elfeed-calm-test--goto "▾ Served Journal  1d")
          (execute-kbd-macro (kbd "RET"))
          (setq archive (current-buffer))
          (elfeed-calm-test--goto "  Served Journal post 2")
          (execute-kbd-macro (kbd "s")))
        (dolist (buffer (list room archive))
          (should (equal (lines buffer) '("  Served Journal post 1"
                                          "★ Served Journal post 2"))))
        (with-selected-window other
          (call-interactively #'elfeed-search)
          (re-search-forward "Served Journal post 1")
          (execute-kbd-macro (kbd "+ saved RET"))
          (goto-char (point-min))
          (re-search-forward "Served Journal post 2")
          (execute-kbd-macro (kbd "- saved RET")))
        (dolist (buffer (list room archive))
          (should (equal (lines buffer) '("★ Served Journal post 1"
                                          "  Served Journal post 2"))))
        (elfeed-untag (elfeed-calm-test--entry journal 1) 'unread 'saved)
        (should (equal (lines room) '("  Served Journal post 1"
                                      "  Served Journal post 2")))
        (should (equal (elfeed-calm-test--dimmed)
                       '("Prolific Daily post 1" "Served Journal post 1")))
        (let ((entry (elfeed-calm-test--entry journal 2)))
          (setf (elfeed-entry-tags entry)
                (cons 'saved (elfeed-entry-tags entry))))
        (elfeed-calm-test--add-feed journal "Served Journal" '(0.5) 3)
        (should (equal (lines room) '("  Served Journal post 1"
                                      "★ Served Journal post 2")))
        (should (eq (window-buffer) room))
        (should (= (point) pos))
        (should (= (window-start) start))
        (execute-kbd-macro (kbd "g"))
        (should (equal (elfeed-calm-test--line) "★ Served Journal post 2"))))))

(ert-deftest elfeed-calm-test-save-in-filtered-section ()
  "s saves an article of an archive's Filtered section.
The ★ leaves the title dimmed and the explanation in its face, as the
… of a partly read article does, before the explanation."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-calm-rules (elfeed-calm-test--filter-prolific)))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "▾ Prolific Daily  1d")
      (execute-kbd-macro (kbd "RET TAB"))
      (elfeed-calm-test--goto "  Prolific Daily post 1 — title matches \"post 1$\"")
      (execute-kbd-macro (kbd "s"))
      (should (equal (elfeed-calm-test--line)
                     "★ Prolific Daily post 1 — title matches \"post 1$\""))
      (should (equal (seq-take (elfeed-calm-test--runs 'face) 4)
                     '(("Prolific Daily" . elfeed-calm-title)
                       ("Filtered (6)" . elfeed-calm-feed-heading)
                       ("Prolific Daily post 1" . elfeed-calm-read-article)
                       (" — title matches \"post 1$\"" . elfeed-calm-explanation))))
      ;; Partly read, it shows its … before the explanation, in
      ;; place and after g, and loses it in place.
      (elfeed-calm-test--lengthen (elfeed-calm-test--entry
                                   "https://prolific.example/feed" 1))
      (dolist (keys '("RET SPC q" "g"))
        (execute-kbd-macro (kbd keys))
        (should (equal (elfeed-calm-test--line)
                       "★ Prolific Daily post 1 … — title matches \"post 1$\""))
        (should (equal (seq-take (elfeed-calm-test--runs 'face) 5)
                       '(("Prolific Daily" . elfeed-calm-title)
                         ("Filtered (6)" . elfeed-calm-feed-heading)
                         ("Prolific Daily post 1" . elfeed-calm-read-article)
                         (" …" . elfeed-calm-partial)
                         (" — title matches \"post 1$\""
                          . elfeed-calm-explanation)))))
      (execute-kbd-macro (kbd "RET M-> C-l q"))
      (should (equal (elfeed-calm-test--line)
                     "★ Prolific Daily post 1 — title matches \"post 1$\"")))))

(ert-deftest elfeed-calm-test-saved-outlives-latest-and-library ()
  "An article saved with s stays in Saved once out of the Reading Room.
Pushed out of its feed's latest by newer articles, its feed then moved
to the Library, it is listed in Saved, marked, and opens from there.
Unsaved there with s, it keeps its line without the ★, and s saves it
again."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Weekly Notes post 3")
    (execute-kbd-macro (kbd "s"))
    (elfeed-calm-test--add-feed "https://alpha.example/feed" "Weekly Notes"
                                '(1 2) 4)
    (execute-kbd-macro (kbd "g"))
    (should (equal (elfeed-calm-test--line) "▾ Weekly Notes  1d"))
    (should-not (string-search "Weekly Notes post 3" (elfeed-calm-test--view)))
    (execute-kbd-macro (kbd "m"))
    (should-not (string-search "Weekly Notes post 4" (elfeed-calm-test--view)))
    (execute-kbd-macro (kbd "5"))
    (should (equal (elfeed-calm-test--view) "Saved

▾ Weekly Notes  17d
★ Weekly Notes post 3
"))
    (elfeed-calm-test--goto "★ Weekly Notes post 3")
    (execute-kbd-macro (kbd "s"))
    (should (equal (elfeed-calm-test--line) "  Weekly Notes post 3"))
    (execute-kbd-macro (kbd "s"))
    (should (equal (elfeed-calm-test--line) "★ Weekly Notes post 3"))
    (execute-kbd-macro (kbd "RET"))
    (should (string-prefix-p "Title: Weekly Notes post 3\n" (buffer-string)))))

;;; Org links and capture

(defconst elfeed-calm-test--journal
  "fever+https://reader@fever.example/api/fever.php::https://journal.example/rss"
  "The feed ID of the fixture's Served Journal.")

(defun elfeed-calm-test--journal-link (n)
  "Return Elfeed's Org link to the Nth article of Served Journal."
  (format "elfeed:%s#%s/post-%d"
          elfeed-calm-test--journal elfeed-calm-test--journal n))

(defun elfeed-calm-test--capture (keys)
  "Press KEYS, which capture with template a, and return the notes filed.
Template a files an entry with the article's title, link, feed and
quotation, then the note typed, in notes.org in the database
directory, which it saves.  Org sets no bookmark."
  (let* ((file (expand-file-name "notes.org" elfeed-db-directory))
         (org-capture-templates
          `(("a" "Article" entry (file ,file)
             "* %:title\n%a from %:feed-title\n%i%?" :kill-buffer t)))
         (org-capture-bookmark nil))
    (execute-kbd-macro keys)
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(ert-deftest elfeed-calm-test-capture-article ()
  "c on an article's line captures it with `org-capture'.
Off an article, Org has no link to store and c captures nothing.  On
one, the template gets Elfeed's link to it as %a, the feed's title as
%:feed-title and the note typed at %?.  Afterwards the view is as it
was, the article still unread.  c works in an archive too, a prefix
argument is `org-capture''s, and the link in the notes opens the
article in Elfeed's article view."
  (elfeed-calm-test-with-fixture
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "▾ Served Journal  1d")
    (should (equal (should-error (call-interactively #'org-store-link))
                   '(user-error "No method for storing a link from this buffer")))
    (should (equal (should-error (elfeed-calm-test--capture (kbd "c a")))
                   '(user-error "No article on this line")))
    (elfeed-calm-test--goto "  Served Journal post 1")
    (forward-char 4)
    (let ((pos (point)))
      (should (equal (elfeed-calm-test--capture
                      (vconcat (kbd "c a") "Worth a reread." (kbd "C-c C-c")))
                     (format "* Served Journal post 1
[[%s][Served Journal post 1]] from Served Journal
Worth a reread.
" (elfeed-calm-test--journal-link 1))))
      (should (equal (buffer-name) "*elfeed-calm*"))
      (should (= (point) pos))
      (should (equal (elfeed-calm-test--view) elfeed-calm-test--fixture-view))
      (should (elfeed-tagged-p
               'unread (elfeed-calm-test--entry elfeed-calm-test--journal 1))))
    (elfeed-calm-test--goto "▾ Served Journal  1d")
    (execute-kbd-macro (kbd "RET"))
    (elfeed-calm-test--goto "  Served Journal post 2")
    (should (string-search (elfeed-calm-test--journal-link 2)
                           (elfeed-calm-test--capture (kbd "c a C-c C-c"))))
    (elfeed-calm-test--capture (kbd "C-u c a"))
    (unwind-protect
        (progn
          (should (equal (buffer-name) "notes.org"))
          (search-forward "[[elfeed:")
          (org-open-at-point)
          (should (equal (buffer-name) "*elfeed-entry*"))
          (should (string-prefix-p "Title: Served Journal post 1\n"
                                   (buffer-string))))
      (kill-buffer "notes.org"))))

(ert-deftest elfeed-calm-test-capture-quotation ()
  "A quotation selected in an article opened from a view is captured as %i."
  (elfeed-calm-test-with-fixture
    (let ((entry (elfeed-calm-test--entry elfeed-calm-test--journal 1)))
      (setf (elfeed-entry-content entry)
            (elfeed-ref "Some sentences are worth keeping.")))
    (call-interactively #'elfeed-calm)
    (elfeed-calm-test--goto "  Served Journal post 1")
    (execute-kbd-macro (kbd "RET"))
    (should elfeed-calm-article-mode)
    ;; In place of Elfeed's autoloads, which store links in its article view.
    (require 'elfeed-link)
    ;; Batch mode starts without the region of an interactive session.
    (let ((transient-mark-mode t))
      (search-forward "Some sentences")
      (push-mark (match-beginning 0) t t)
      (search-forward "keeping.")
      (should (equal (elfeed-calm-test--capture
                      (kbd "M-x org-capture RET a C-c C-c"))
                     (format "* Served Journal post 1
[[%s][Served Journal post 1]] from Served Journal
Some sentences are worth keeping.
" (elfeed-calm-test--journal-link 1)))))))

(ert-deftest elfeed-calm-test-capture-evil-normal-state ()
  "With `evil-mode', c captures the article in normal state too."
  (elfeed-calm-test-with-fixture
    (unwind-protect
        (progn
          (evil-mode 1)
          (call-interactively #'elfeed-calm)
          (should (eq evil-state 'normal))
          (elfeed-calm-test--goto "  Served Journal post 1")
          (should (string-search (elfeed-calm-test--journal-link 1)
                                 (ignore-error quit
                                   (elfeed-calm-test--capture
                                    (kbd "c a C-c C-c"))))))
      (evil-mode -1))))

;;; Reading progress

(defun elfeed-calm-test--lengthen (&rest entries)
  "Give each of ENTRIES a hundred lines of text, longer than any window."
  (dolist (entry entries)
    (setf (elfeed-entry-content entry)
          (elfeed-ref (mapconcat (lambda (n) (format "Paragraph %d\n" n))
                                 (number-sequence 1 100)))))
  entries)

(defun elfeed-calm-test--partial (&optional buffer)
  "Return the titles marked partly read in BUFFER, by default *elfeed-calm*.
Each mark is checked to be a … after the title, following a space, in
the face `elfeed-calm-partial'."
  (with-current-buffer (or buffer "*elfeed-calm*")
    (save-excursion
      (goto-char (point-min))
      (cl-loop for match = (text-property-search-forward
                            'face 'elfeed-calm-partial t)
               while match
               for title = (buffer-substring-no-properties
                            (+ (pos-bol) 2) (prop-match-beginning match))
               do (should (equal (buffer-substring-no-properties
                                  (prop-match-beginning match) (pos-eol))
                                 " …"))
               collect title))))

(ert-deftest elfeed-calm-test-resume-reading-position ()
  "An article left partway through reopens where it was left.
Scrolled into and quit, its line gains a … after the title in place,
which u leaves, and every view shows; reopened, its window starts
there, with point on it.  Showing another article in its place, even
a preview scrolled from the view, or killing it, keeps the place too;
walking back to it with p restores it.  The place survives Elfeed saving
and reloading its database.  Left at its end, or at its beginning,
the article forgets the place and loses its … in every view at once."
  (elfeed-calm-test-with-fixture
    (pcase-let ((`(,first ,second)
                 (elfeed-calm-test--lengthen
                  (elfeed-calm-test--entry elfeed-calm-test--journal 1)
                  (elfeed-calm-test--entry elfeed-calm-test--journal 2))))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "  Served Journal post 1")
      (execute-kbd-macro (kbd "RET SPC"))
      (let ((start (window-start)))
        (execute-kbd-macro (kbd "q"))
        (should (= (elfeed-meta first :elfeed-calm-position) start))
        (should (equal (elfeed-calm-test--partial) '("Served Journal post 1")))
        (execute-kbd-macro (kbd "u"))
        (should (elfeed-tagged-p 'unread first))
        (should (equal (elfeed-calm-test--partial) '("Served Journal post 1")))
        (execute-kbd-macro (kbd "p RET"))
        (should (= (window-start) start))
        (should (= (point) start)))
      (execute-kbd-macro (kbd "SPC"))
      (let ((start (window-start)))
        (execute-kbd-macro (kbd "n SPC p"))
        (should (= (window-start) start))
        (execute-kbd-macro (kbd "n SPC"))
        (let ((start (window-start)))
          (kill-buffer)
          (should (= (elfeed-meta second :elfeed-calm-position) start)))
        (should (equal (elfeed-calm-test--partial)
                       '("Served Journal post 1" "Served Journal post 2")))
        (elfeed-db-save)
        (kill-buffer "*elfeed-calm*")
        (setq elfeed-db nil elfeed-db-feeds nil elfeed-db-entries nil
              elfeed-db-index nil)
        (elfeed-db-load)
        (call-interactively #'elfeed-calm)
        (should (equal (elfeed-calm-test--partial)
                       '("Served Journal post 1" "Served Journal post 2")))
        (elfeed-calm-test--goto "▾ Served Journal  1d")
        (execute-kbd-macro (kbd "RET"))
        (elfeed-calm-test--goto "  Served Journal post 1 …")
        (execute-kbd-macro (kbd "RET"))
        (should (= (window-start) start)))
      (let ((archive elfeed-calm--room))
        (execute-kbd-macro (kbd "M-> C-l q"))
        (dolist (buffer (list archive "*elfeed-calm*"))
          (should (equal (elfeed-calm-test--partial buffer)
                         '("Served Journal post 2"))))
        (elfeed-calm-test--goto "  Served Journal post 2 …")
        (execute-kbd-macro (kbd "RET DEL q"))
        (dolist (buffer (list archive "*elfeed-calm*"))
          (should-not (elfeed-calm-test--partial buffer)))
        ;; Scrolled from the view, a preview keeps its place when the
        ;; next preview replaces it.
        (execute-kbd-macro (kbd "SPC C-M-v"))
        (let ((start (window-start (get-buffer-window "*elfeed-entry*"))))
          (should (> start 1))
          (execute-kbd-macro (kbd "p SPC"))
          (should (= (elfeed-meta
                      (elfeed-calm-test--entry elfeed-calm-test--journal 2)
                      :elfeed-calm-position)
                     start))
          (should (equal (elfeed-calm-test--partial archive)
                         '("Served Journal post 2"))))))))

(ert-deftest elfeed-calm-test-resume-in-narrower-window ()
  "An article reopened in a narrower window starts on a whole screen line.
Its place, recorded partway through a long line of a wider window,
moves back to the start of the screen line it falls in, here the
start of the line, which the narrower window truncates."
  (elfeed-calm-test-with-fixture
    (let ((entry (elfeed-calm-test--entry "https://dormant.example/feed" 2)))
      (setf (elfeed-entry-content entry)
            ;; Each line longer than a window's page.
            (elfeed-ref (mapconcat (lambda (n)
                                     (format "Paragraph %d %s\n" n
                                             (make-string 3000 ?x)))
                                   (number-sequence 1 3))))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "  Dormant Diary post 2")
      (execute-kbd-macro (kbd "RET SPC q"))
      (let ((position (elfeed-meta entry :elfeed-calm-position)))
        (execute-kbd-macro (kbd "C-x 3 RET"))
        (should (= (window-start) (point)
                   (save-excursion (goto-char position) (pos-bol))))))))

(ert-deftest elfeed-calm-test-restart-article ()
  "r reads an article from its beginning, forgetting its place.
In the article, it goes to the beginning.  On a view's line, it opens
the article there at its beginning and marks it read, even while a
preview shows it further on.  Off an article, r says there is none."
  (elfeed-calm-test-with-fixture
    (let ((entry (car (elfeed-calm-test--lengthen
                       (elfeed-calm-test--entry
                        "https://dormant.example/feed" 2)))))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "  Dormant Diary post 2")
      (execute-kbd-macro (kbd "RET SPC SPC r"))
      (should (= (point) (point-min)))
      (should (= (window-start) (point-min)))
      (should-not (elfeed-meta entry :elfeed-calm-position))
      (execute-kbd-macro (kbd "SPC q u"))
      (elfeed-calm-test--goto "  Dormant Diary post 2 …")
      (execute-kbd-macro (kbd "SPC"))
      (should (elfeed-tagged-p 'unread entry))
      (should (> (window-start (get-buffer-window "*elfeed-entry*"))
                 (point-min)))
      (execute-kbd-macro (kbd "r"))
      (should (eq elfeed-show-entry entry))
      (should (= (window-start) (point-min)))
      (should-not (elfeed-tagged-p 'unread entry))
      (should-not (elfeed-calm-test--partial))
      (execute-kbd-macro (kbd "q"))
      (elfeed-calm-test--goto "▾ Dormant Diary  1y")
      (should (equal (should-error (execute-kbd-macro (kbd "r")))
                     '(user-error "No article on this line"))))))

(ert-deftest elfeed-calm-test-evil-restart-article ()
  "With `evil-mode', r restarts an article in normal state.
It does so in the article and on a view's line."
  (elfeed-calm-test-with-fixture
    (unwind-protect
        (progn
          (elfeed-calm-test--lengthen
           (elfeed-calm-test--entry "https://dormant.example/feed" 2))
          (evil-mode 1)
          (call-interactively #'elfeed-calm)
          (elfeed-calm-test--goto "  Dormant Diary post 1")
          (execute-kbd-macro (kbd "g j RET C-f"))
          (should (eq evil-state 'normal))
          (execute-kbd-macro (kbd "r"))
          (should (= (window-start) (point-min)))
          ;; Without evil-collection, q records a macro in an article.
          (execute-kbd-macro (kbd "C-f C-x b *elfeed-calm* RET"))
          (should (equal (elfeed-calm-test--partial) '("Dormant Diary post 2")))
          (should (eq evil-state 'normal))
          (execute-kbd-macro (kbd "r"))
          (should-not (elfeed-calm-test--partial)))
      (evil-mode -1))))

(ert-deftest elfeed-calm-test-reading-position-only-from-views ()
  "An article opened from Elfeed's search keeps no place and starts at the top.
That holds in the buffer of an article opened from a view and left
for the search without quitting it, even when it is killed."
  (elfeed-calm-test-with-fixture
    (let* ((entry (car (elfeed-calm-test--lengthen
                        (elfeed-calm-test--entry elfeed-calm-test--journal 2))))
           (elfeed-search-filter "@6-months-ago"))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "  Served Journal post 2")
      (execute-kbd-macro (kbd "RET SPC M-x elfeed-search RET"))
      (let ((position (elfeed-meta entry :elfeed-calm-position)))
        (goto-char (point-min))
        (re-search-forward "Served Journal post 2")
        (execute-kbd-macro (kbd "RET"))
        (should (eq elfeed-show-entry entry))
        (should (= (window-start) (point-min)))
        (execute-kbd-macro (kbd "SPC SPC C-x k RET"))
        (should-not (get-buffer "*elfeed-entry*"))
        (should (= (elfeed-meta entry :elfeed-calm-position) position))))))

(ert-deftest elfeed-calm-test-partial-mark-option ()
  "`elfeed-calm-partial-mark' nil shows no mark, but places are kept.
Another mark shows instead of …."
  (elfeed-calm-test-with-fixture
    (let ((elfeed-calm-partial-mark nil))
      (elfeed-calm-test--lengthen
       (elfeed-calm-test--entry "https://dormant.example/feed" 2))
      (call-interactively #'elfeed-calm)
      (elfeed-calm-test--goto "  Dormant Diary post 2")
      (execute-kbd-macro (kbd "RET SPC"))
      (let ((start (window-start)))
        (execute-kbd-macro (kbd "q"))
        (should (equal (elfeed-calm-test--line) "  Dormant Diary post 2"))
        (execute-kbd-macro (kbd "g"))
        (should (equal (elfeed-calm-test--line) "  Dormant Diary post 2"))
        (execute-kbd-macro (kbd "RET"))
        (should (= (window-start) start)))
      (execute-kbd-macro (kbd "q"))
      (let ((elfeed-calm-partial-mark "(reading)"))
        (execute-kbd-macro (kbd "g"))
        (should (equal (elfeed-calm-test--line)
                       "  Dormant Diary post 2 (reading)"))))))

;;; Article rendering

(defconst elfeed-calm-test--article
  (format
   (concat
    "<div data-sanitized-class=\"post\">"
    "<ul><li><a href=\"#code\">Code</a></li></ul>"
    "<p>Calm reading fills each paragraph to a comfortable width, however"
    " wide its window, as this one shows; <kbd>g</kbd> shows it"
    " again.<sup data-sanitized-id=\"fnref:1\"><a href=\"%1$sfn:1\">1</a>"
    "</sup></p>"
    "<p>Substack writes them<a href=\"%1$sfootnote-1\""
    " data-sanitized-id=\"footnote-anchor-1\">3</a>, Pandoc"
    " too<sup><a href=\"%1$sfn4\" data-sanitized-id=\"fnref4\">4</a></sup>."
    " Broken<a href=\"#fn9\">9</a> and one-way<a href=\"%1$sfn6\">6</a> ones"
    " stay links.</p>"
    "Loose text after notes is a paragraph."
    "<ul><li>An item refers to the fourth again<sup><a href=\"%1$sfn4\">4</a>"
    "</sup> and to a fifth<sup><a href=\"#fn5\" id=\"fnref5\">5</a></sup>"
    "</li></ul>"
    "<h2 id=\"code\"><a href=\"#code\">Code</a>"
    "<sup><a href=\"%1$sfn:2\">2</a></sup></h2>"
    "<pre><code>(defun greet (name)\n  (message \"Hi, %%s\" name))\n\n"
    ";; after a blank line, a line wider than the reading width is never"
    " filled or broken</code></pre>"
    "<blockquote><p>A quotation long enough to wrap onto a second line"
    " beside its bar, as a quotation in a feed often does.</p>"
    "<blockquote>A nested one.<pre>quoted code</pre></blockquote></blockquote>"
    "Loose text after a quotation too."
    "<p>Einstein wrote <span class=\"katex\"><math><semantics><mrow><mi>E</mi>"
    "</mrow><annotation encoding=\"text/plain\">E equals m c squared"
    "</annotation>"
    "<annotation encoding=\"application/x-tex\">E = mc^2</annotation>"
    "</semantics></math><span aria-hidden=\"true\">E=mc2</span></span>,"
    " Newton <math><mi>F</mi><mo>=</mo><mi>ma</mi></math>, and"
    "<math display=\"block\"><semantics><mi>x</mi><annotation"
    " encoding=\"application/x-tex\">\\int_0^1 x\\,dx</annotation>"
    "</semantics></math> is a half<sup><a href=\"#code\">§</a></sup>.</p>"
    "<table><thead><tr><th>Language</th><th>Year</th><th>Notes</th></tr>"
    "</thead><tbody><tr><td>Lisp</td><td>1958</td><td>The second-oldest"
    " high-level programming language still in widespread use today</td></tr>"
    "<tr><td>Emacs Lisp</td><td>1985</td><td>Extends the editor</td></tr>"
    "</tbody></table></div>"
    "<div>Written in Emacs<sup><a href=\"#fn7\" id=\"fnref7\">7</a></sup>."
    " <a href=\"https://dormant.example/\">More from the Dormant Diary</a> ·"
    " <a href=\"mailto:diary@dormant.example\">Reply to this post by"
    " email</a> ·"
    " <a href=\"https://dormant.example/feed\">Subscribe to the Dormant"
    " Diary's feed</a></div>"
    "<div data-sanitized-class=\"footnote\"><a data-sanitized-id=\"footnote-1\""
    " href=\"%1$sfootnote-anchor-1\">3</a><div><p>Substack's note.</p>"
    "<p>Its second paragraph.</p></div></div>"
    "<div data-sanitized-class=\"footnotes\">Notes<hr><ol>"
    "<li data-sanitized-id=\"fn:1\">\n<p>The first note, long enough to wrap"
    " onto a second line, keeps its indentation there.&#160;"
    "<a href=\"%1$sfnref:1\">&#8617;</a></p></li>"
    "<li data-sanitized-id=\"fn:2\"><p>The second note, with a"
    " link <a href=\"https://example.org/\">↗</a> and a"
    " <a href=\"#appendix\">missing</a> one."
    " <a href=\"%1$sfnref:2\">↩</a></p></li></ol></div>"
    "<section data-sanitized-class=\"footnotes\"><hr><ol>"
    "<li data-sanitized-id=\"fn4\">The fourth note."
    " <a href=\"%1$sfnref4\">↩</a></li></ol></section>"
    "<section class=\"footnotes\"><hr><ol><li id=\"fn5\">The fifth note."
    " <a href=\"#fnref5\">↩︎</a></li><li id=\"fn6\">A one-way note.</li>"
    "<li id=\"fn7\">The seventh note. <a href=\"#fnref7\">↩</a></li></ol>"
    "</section>")
   "https://dormant.example/feed/post-2#")
  "An article with notes, code, quotations, math and a table, as HTML.
Its notes are written as FreshRSS delivers them, with data-sanitized-id
and links to the article's URL, from Markdown, Pandoc and Substack, but
for the fifth to seventh, written as a feed fetched directly writes
them.  The article proper is wrapped in a div, which readable mode
keeps: it leaves out the line after it and the notes' lists.")

(defun elfeed-calm-test--visible ()
  "Return the current article's text as it is displayed, without headers.
Each space displayed as a stretch is expanded to the columns it takes,
one pixel being one column in batch, and trailing spaces are dropped."
  (let ((column 0) (text nil))
    (cl-loop for position from (1+ (text-property-any
                                    (point-min) (point-max)
                                    'elfeed-entry-content t))
             below (point-max)
             for char = (char-after position)
             for display = (get-text-property position 'display)
             for width = (and (eq (car-safe display) 'space)
                              (let ((width (plist-get (cdr display) :width))
                                    (align (plist-get (cdr display) :align-to)))
                                (if width
                                    (car width)
                                  (max 0 (- (car align) column)))))
             do (push (if width (make-string width ?\s) (string char)) text)
             do (setq column (if (eq char ?\n) 0 (+ column (or width 1)))))
    (replace-regexp-in-string " +$" "" (apply #'concat (nreverse text)))))

(defun elfeed-calm-test--faces-of (face)
  "Return the texts of the current buffer in FACE, alone or among others."
  (cl-loop for (text . value) in (elfeed-calm-test--runs 'face)
           when (memq face (ensure-list value))
           collect text))

(defmacro elfeed-calm-test-with-wide-frame (&rest body)
  "Run BODY in a frame 140 columns wide, restoring its width afterwards.
shr fills by columns, as it fills on a terminal: batch Emacs cannot
measure the screen lines it would fill by pixels."
  (declare (indent 0) (debug t))
  `(let ((width (frame-width))
         (shr-use-fonts nil))
     (unwind-protect
         (progn (set-frame-width nil 140) ,@body)
       (set-frame-width nil width))))

(ert-deftest elfeed-calm-test-article-rendering ()
  "An article opened from a view is rendered for reading.
Each note shows indented after the paragraph, heading or item that
first refers to it, or else after the block holding it, whole but for
its links back, and its references become plain text.  A link to a
heading, to nothing or to a note without a link back stays a link, and
only that note stays in its list, as does the text beside the lists.
Code is shaded, indented as the text and never broken, quotations
carry a bar on every line, TeX shows in place of MathML and
aria-hidden copies are gone.  Table columns line up and headers are
bold.  The user's own rendering functions still apply.
The feed's :readable turns readable mode on, which leaves out what
lies outside the article proper, and R turns it off and on again: the
notes still show where they are referred to.  Refreshing with g keeps
all this."
  (elfeed-calm-test-with-fixture
    (elfeed-calm-test-with-wide-frame
      (let ((entry (elfeed-calm-test--entry "https://dormant.example/feed" 2))
            (shr-indentation 4)
            (shr-external-rendering-functions
             `((kbd . ,(lambda (dom)
                         (shr-fontize-dom dom 'help-key-binding))))))
        (setf (elfeed-entry-content entry)
              (elfeed-ref elfeed-calm-test--article)
              (elfeed-entry-content-type entry) 'html)
        (setf (elfeed-meta (elfeed-entry-feed entry) :readable) t)
        (call-interactively #'elfeed-calm)
        (elfeed-calm-test--goto "  Dormant Diary post 2")
        (execute-kbd-macro (kbd "RET"))
        (let ((text "    * Code

    Calm reading fills each paragraph to a comfortable width, however wide its
    window, as this one shows; g shows it again.1

      1 The first note, long enough to wrap onto a second line, keeps its
      indentation there.

    Substack writes them3, Pandoc too4. Broken9 and one-way6 ones stay links.

      3 Substack's note.

      Its second paragraph.

      4 The fourth note.

    Loose text after notes is a paragraph.

    * An item refers to the fourth again4 and to a fifth5

        5 The fifth note.

    Code2

      2 The second note, with a link ↗ and a missing one.

    (defun greet (name)
      (message \"Hi, %s\" name))

    ;; after a blank line, a line wider than the reading width is never filled or broken

    │ A quotation long enough to wrap onto a second line beside its bar, as a
    │ quotation in a feed often does.
    │
    │ │ A nested one.
    │ │ quoted code

    Loose text after a quotation too.

    Einstein wrote $E = mc^2$, Newton F=ma, and
    $$\\int_0^1 x\\,dx$$
    is a half§.

      Language   Year  Notes
      Lisp       1958  The second-oldest high-level programming language still in widespread use today
      Emacs Lisp 1985  Extends the editor
"))
          (should (equal (elfeed-calm-test--visible) text))
          (should (equal (mapcar #'car (elfeed-calm-test--runs 'shr-url))
                         '("https://dormant.example/feed/post-2"
                           "Code" "9" "6" "Code" "↗" "missing" "§")))
          (should (equal (string-clean-whitespace
                          (cl-loop for char from (point-min) below (point-max)
                                   concat (if (memq 'elfeed-calm-footnote
                                                    (ensure-list
                                                     (get-text-property
                                                      char 'face)))
                                              (string (char-after char))
                                            " ")))
                         (concat "1 The first note, long enough to wrap"
                                 " onto a second line, keeps its"
                                 " indentation there. 3 Substack's note."
                                 " Its second paragraph. 4 The fourth note."
                                 " 5 The fifth note. 2 The second note,"
                                 " with a link ↗ and a missing one.")))
          (should (equal (elfeed-calm-test--faces-of 'help-key-binding) '("g")))
          (should (equal (elfeed-calm-test--faces-of 'elfeed-calm-quote-bar)
                         (make-list 7 "│")))
          (should (equal (apply #'concat (elfeed-calm-test--faces-of
                                          'elfeed-calm-code))
                         "(defun greet (name)
  (message \"Hi, %s\" name))

;; after a blank line, a line wider than the reading width is never filled or broken
quoted code
"))
          (should (equal (elfeed-calm-test--faces-of 'shr-code)
                         '("$E = mc^2$" "$$\\int_0^1 x\\,dx$$")))
          (should (equal (elfeed-calm-test--faces-of 'bold)
                         '("Language" "Year" "Notes")))
          (execute-kbd-macro (kbd "g"))
          (should (equal (elfeed-calm-test--visible) text))
          (execute-kbd-macro (kbd "R"))
          (should (equal (elfeed-calm-test--visible)
                         (concat text "    Written in Emacs7. More from"
                                 " the Dormant Diary · Reply to this post"
                                 " by email
    · Subscribe to the Dormant Diary's feed

      7 The seventh note.

    Notes
--------------------------------------------------------------------------------
--------------------------------------------------------------------------------

    1 A one-way note.
")))
          (execute-kbd-macro (kbd "R"))
          (should (equal (elfeed-calm-test--visible) text)))))))

(ert-deftest elfeed-calm-test-article-width ()
  "An article from a view fills to `elfeed-calm-article-width' columns.
A narrower window fills it to the window's width, even for a preview
beside a wider view, and `shr-width' does not apply.  An article
`elfeed-show-entry-switch' leaves undisplayed is still drawn in its
own buffer, to the selected window's width.  With the option nil, it
fills as shr fills any HTML, to `shr-width' columns.  A changed width
shows once the article is redrawn.  Tables, but for one nested in
another, fill the window however far they are indented, whatever the
option."
  (elfeed-calm-test-with-fixture
    (elfeed-calm-test-with-wide-frame
      (let ((entry (elfeed-calm-test--entry "https://dormant.example/feed" 2))
            (shr-width 100)
            (shr-indentation 4)
            (widest (lambda (word)
                      (apply #'max (mapcar #'length
                                           (seq-filter
                                            (apply-partially #'string-search
                                                             word)
                                            (split-string
                                             (elfeed-calm-test--visible)
                                             "\n")))))))
        (setf (elfeed-entry-content entry)
              (elfeed-ref
               (format (concat "<p>%s</p><table><tr><td>%s</td><td>end</td>"
                               "</tr></table><table><tr><td>in</td><td><table>"
                               "<tr><td>%s</td></tr></table></td></tr></table>")
                       (string-join (make-list 60 "Lorem ipsum") " ")
                       (string-join (make-list 60 "Dolor sit") " ")
                       (string-join (make-list 60 "Amet") " ")))
              (elfeed-entry-content-type entry) 'html)
        (call-interactively #'elfeed-calm)
        (elfeed-calm-test--goto "  Dormant Diary post 2")
        (let ((view (buffer-string))
              (elfeed-show-entry-switch #'ignore))
          (execute-kbd-macro (kbd "RET"))
          (should (equal (buffer-string) view))
          (with-current-buffer "*elfeed-entry*"
            (should (<= 75 (funcall widest "Lorem") 80))))
        (execute-kbd-macro (kbd "RET"))
        (should (<= 75 (funcall widest "Lorem") 80))
        (should (< 130 (funcall widest "Dolor") (window-body-width)))
        (should (< (funcall widest "Amet") (window-body-width)))
        (let ((elfeed-calm-article-width 40))
          (execute-kbd-macro (kbd "g"))
          (should (<= 35 (funcall widest "Lorem") 40)))
        (let ((elfeed-calm-article-width nil))
          (execute-kbd-macro (kbd "g"))
          (should (<= 95 (funcall widest "Lorem") shr-width)))
        (execute-kbd-macro (kbd "q"))
        (split-window-right 100)
        (let ((even-window-sizes nil))
          (execute-kbd-macro (kbd "SPC")))
        (with-selected-window (get-buffer-window "*elfeed-entry*")
          (should (< (funcall widest "Lorem") (window-body-width) 80))
          (should (<= (- (window-body-width) 10) (funcall widest "Dolor")
                      (window-body-width))))))))

(ert-deftest elfeed-calm-test-article-rendering-only-from-views ()
  "An article opened from Elfeed's search renders as Elfeed renders it.
Even in the buffer of an article opened from a view, its notes stay
in their lists, its quotations carry no bar, its math shows MathML and
its aria-hidden copy, and it fills its wide window.  Opening articles
from views changes none of shr's or Elfeed's variables."
  (elfeed-calm-test-with-fixture
    (elfeed-calm-test-with-wide-frame
      (let ((entry (elfeed-calm-test--entry elfeed-calm-test--journal 2))
            (elfeed-search-filter "@6-months-ago")
            (globals '(shr-width shr-max-width shr-discard-aria-hidden
                       shr-external-rendering-functions
                       elfeed-transform-html-functions
                       elfeed-show-refresh-function)))
        (setf (elfeed-entry-content entry)
              (elfeed-ref elfeed-calm-test--article)
              (elfeed-entry-content-type entry) 'html)
        (let ((values (mapcar #'symbol-value globals)))
          (call-interactively #'elfeed-calm)
          (elfeed-calm-test--goto "  Served Journal post 2")
          (execute-kbd-macro (kbd "RET M-x elfeed-search RET"))
          (goto-char (point-min))
          (re-search-forward "Served Journal post 2")
          (execute-kbd-macro (kbd "RET"))
          (should (equal (buffer-name) "*elfeed-entry*"))
          (should (equal (mapcar #'symbol-value globals) values))
          (should (equal (mapcar #'default-value globals) values)))
        (let ((text (elfeed-calm-test--visible)))
          (should (string-match-p "wide its window, as this" text))
          (should (string-match-p "again\\.1\n\nSubstack" text))
          (should (string-match-p "E=mc2, Newton F=ma, and" text))
          (should-not (string-match-p "│\\|\\$" text)))))))

(provide 'elfeed-calm-test)
;;; elfeed-calm-test.el ends here
