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
;; Move between articles with n and p, between feeds with N and P, or
;; jump to a feed with j.  RET opens an article in Elfeed's article
;; view and marks it read, SPC previews it without marking it, b opens
;; its link in a browser and u toggles its unread tag and moves to the
;; next article.  s toggles its saved tag, in every view of the
;; package, and a saved article's line starts with ★.  TAB folds or
;; unfolds the current feed, hiding its articles under its heading, and
;; S-TAB folds every feed, or unfolds them all if all are folded.
;; Folds last as long as the buffer, across redraws, and article
;; navigation skips folded feeds.  In evil's normal state the keys
;; follow evil-collection's conventions instead.  In an article opened
;; from the Reading Room, Elfeed's next and previous commands follow
;; the Reading Room, and quitting returns to it.
;;
;; An article opened from a view is rendered by shr for reading: filled
;; to `elfeed-calm-article-width' columns, code shaded, quotations
;; barred, footnotes moved after the paragraphs referring to them, TeX
;; shown for math, aria-hidden elements left out and tables as wide as
;; the window with their columns aligned.  Articles opened from
;; Elfeed's search render as before.
;;
;; An article opened from a view and left partway through reopens
;; there from any view, marked meanwhile with
;; `elfeed-calm-partial-mark'; r reads it from its beginning again.
;;
;; Every feed has a tier: Favorites, Regular, Casual or Library.  A
;; feed is Regular until put in another tier, stored in the feed's
;; Elfeed metadata under :elfeed-calm-tier, which Elfeed saves with its
;; database.  In the Reading Room and the directory, t reads the tier
;; of the feed on the line with completion, > and < move it one tier up
;; or down, * puts it in Favorites or takes it back to Regular, and m
;; moves it to the Library.  Once any listed feed is not Regular, the
;; Reading Room splits into sections, Favorites, Regular and Casual,
;; each under a heading and in recency order of its own.  A Casual feed
;; shows only its newest article.  Library feeds are not listed, but
;; stay subscribed with all their entries, in the directory and their
;; archives; t away from any feed reads one among all subscriptions,
;; Library ones included, to bring it back.
;;
;; Favorites and Saved are views of their own, in buffers of their own
;; with their own point and folds, and the keys of the Reading Room.
;; Favorites is the Reading Room narrowed to the Favorites tier.  Saved
;; lists every stored article tagged saved, with s or Elfeed's own +:
;; under a heading per feed with any, all of them newest first,
;; whatever the feed's tier and rules and even if it is no longer
;; subscribed, the feeds in the order of their newest saved article.
;;
;; In every view of the package, 1 opens the Reading Room, 2 the
;; directory, 3 Elfeed's search buffer, 4 Favorites and 5 Saved; in
;; evil's normal state, where the digits are counts, g t and a letter
;; do: r, d, e, f and s.  6 and g t h are kept for Highlights, to come.
;;
;; RET on a feed's heading opens its archive: every stored article of
;; the feed, newest first under a heading per month, shown a page of
;; `elfeed-calm-archive-page-size' articles at a time.  / narrows it
;; with an Elfeed search filter over the feed's whole history, N and P
;; move by month, the article keys work as in the Reading Room, and q
;; returns to the feed's heading.
;;
;; d opens the directory: a line per subscribed feed, Library feeds
;; included, under its tier's heading and in the order of titles, the
;; stable place to find a writer however long ago they published.
;; RET on a feed opens its archive and q returns to where d was
;; pressed.
;;
;; The Reading Room reads the local database and ignores the filter and
;; result limit of the Elfeed search buffer.  G (g r in evil's normal
;; state) redraws it and fetches every feed with `elfeed-update', then
;; redraws it again once Elfeed has no request left.
;;
;; The view stays as drawn while the database changes, say during a
;; fetch, so nothing moves under the reader.  Only read, saved and
;; progress status follow along: an article marked read or unread
;; anywhere, by Elfeed's own commands or by a sync, is dimmed or
;; undimmed in place, one saved or unsaved gains or loses its ★, and
;; one left partway or finished gains or loses its partial mark.  New
;; articles and the new order of feeds wait for g, G or M-x
;; elfeed-calm, which redraw from the database and keep each window on
;; the same article or feed, on the same row; an article no longer
;; listed gives way to its feed's heading.  An article opened before
;; goes on from there too.
;;
;; `elfeed-calm-rules' hides articles of a feed from the Reading Room
;; and the directory: rules on an article's title, tags, authors, link
;; or length in words, set per feed ID.  An excluded article takes no
;; slot under its feed's heading and does not count towards the feed's
;; recency, so the next articles fill the slots and a feed whose latest
;; posts are hidden stays where its newest visible post puts it.  Rules
;; are read when the view is drawn, so a change shows at the next g.
;; The archive and Elfeed's search still list every article, and
;; nothing is deleted or marked read.  x on an article adds a rule
;; built from it, after previewing the articles the rule matches, and
;; e in an archive edits or removes the rule that excludes an article;
;; both save the option with `customize-save-variable'.
;;
;; c on an article in any view of the package runs `org-capture', and
;; `org-store-link' there stores Elfeed's link to the article, with its
;; properties for the template.  A quotation, %i, is captured from the
;; article itself.  Org-roam's capture goes through `org-capture' too;
;; the package needs neither Org-roam nor, until then, Org.
;;
;; Subscriptions are the feeds in `elfeed-feeds'.  An elfeed-protocol
;; account in that list (Fever, ownCloud News and so on) stands for the
;; feeds it has delivered entries for, whose IDs are ACCOUNT::FEED-URL.

;;; Code:

(require 'cl-lib)
(require 'elfeed)
(require 'elfeed-show)
(require 'shr)

(defgroup elfeed-calm nil
  "Browse Elfeed by feed instead of by timeline."
  :group 'elfeed)

(defcustom elfeed-calm-articles-per-feed 3
  "Number of a feed's newest articles listed under its heading."
  :type 'natnum)

(defcustom elfeed-calm-archive-page-size 100
  "Number of articles a feed's archive shows at first and adds at each step."
  :type 'natnum)

(defcustom elfeed-calm-partial-mark "…"
  "Mark after the title of a partly read article in the views, or nil.
An article is partly read while it has a reading position, kept in
its `elfeed-meta' under :elfeed-calm-position: opened from a view of
the package, it was left neither at its beginning nor with its end in
the window.  The mark follows the title after a space, in the face
`elfeed-calm-partial'.  nil shows no mark; positions are remembered
and restored either way.  A change shows when a view is next redrawn."
  :type '(choice (const :tag "No mark" nil) string))

(defcustom elfeed-calm-rules nil
  "Rules that exclude a feed's articles from the Reading Room and directory.
An alist from a feed ID to the list of that feed's rules.  A feed ID
is the feed's URL in `elfeed-feeds', or ACCOUNT::FEED-URL for a feed
of an elfeed-protocol account.  A rule is one of:

  (title . REGEXP)        REGEXP matches the article's title
  (tag . TAG)             the article has the Elfeed tag TAG
  (author . REGEXP)       REGEXP matches the name of one of its authors
  (url . REGEXP)          REGEXP matches its link
  (shorter-than . WORDS)  its content has fewer than WORDS words
  (longer-than . WORDS)   its content has more than WORDS words

An article is excluded when any rule of its feed matches it.
Regexps ignore case.  Content is counted in words once its markup is
removed, and an article without content has none.  An excluded
article takes no slot under its feed's heading and does not count
towards the feed's recency.  The feed's archive lists it in its
Filtered section, with the rule that excludes it, and Elfeed's search
still lists it.  Nothing is deleted or marked read."
  :type '(alist :key-type (string :tag "Feed ID")
                :value-type
                (repeat (choice (cons :tag "Title matches" (const title) regexp)
                                (cons :tag "Has tag" (const tag) symbol)
                                (cons :tag "Author matches" (const author) regexp)
                                (cons :tag "Link matches" (const url) regexp)
                                (cons :tag "Fewer words than"
                                      (const shorter-than) natnum)
                                (cons :tag "More words than"
                                      (const longer-than) natnum)))))

(defcustom elfeed-calm-article-width 80
  "Width in columns to fill an article opened from a view to, or nil.
The article's text is filled to this width, its indentation included,
or to its window's if that is narrower, in place of `shr-width' and
`shr-max-width'; its tables may take the window's width.  With
`shr-use-fonts', a column is the frame's character width.  nil fills
the article as shr fills any HTML."
  :type '(choice (natnum :tag "Columns") (const :tag "As shr fills" nil)))

(defface elfeed-calm-title '((t :inherit bold :height 1.2))
  "Face for the Reading Room title line.")

(defface elfeed-calm-feed-heading '((t :inherit bold))
  "Face for a feed's title on its Reading Room heading.")

(defface elfeed-calm-age '((t :inherit shadow))
  "Face for how long ago a feed last published, on its heading.")

(defface elfeed-calm-read-article '((t :inherit shadow))
  "Face for the title of a read article in the Reading Room.")

(defface elfeed-calm-section-heading '((t :inherit (shadow bold)))
  "Face for the heading of a tier's section in the Reading Room.")

(defface elfeed-calm-explanation '((t :inherit shadow))
  "Face for what excludes an article, after its title in an archive.")

(defface elfeed-calm-partial '((t :inherit shadow))
  "Face for `elfeed-calm-partial-mark', after a partly read article's title.")

(defface elfeed-calm-code
  '((((background light)) :inherit fixed-pitch :background "gray95" :extend t)
    (((background dark)) :inherit fixed-pitch :background "gray15" :extend t)
    (t :inherit fixed-pitch))
  "Face for preformatted text, such as code, in an article opened from a view.")

(defface elfeed-calm-quote-bar '((t :inherit shadow))
  "Face for the bar beside a quotation in an article opened from a view.")

(defface elfeed-calm-footnote '((t :inherit shadow))
  "Face for a footnote shown where it is referenced, in an article.
Only in an article opened from a view of the package.")

(defconst elfeed-calm--tiers
  '(("Favorites" . favorites) ("Regular") ("Casual" . casual)
    ("Library" . library))
  "The feed tiers by name, in Reading Room order, with their stored symbol.
A feed's tier is stored in its `elfeed-meta' under :elfeed-calm-tier.
Regular, the default, is stored as no tier at all, nil.")

(cl-defstruct (elfeed-calm-group (:constructor elfeed-calm-group-create)
                                 (:copier nil))
  "One feed as shown in a view of the package, such as the Reading Room.
FEED-ID is the Elfeed feed ID, TITLE the display title, TIER the
feed's tier as stored, see `elfeed-calm--tiers', and RULES its
`elfeed-calm-rules'.  DATE is the publication time of the feed's
newest entry that no rule excludes, or nil without one.  ENTRIES are
the feed's newest `elfeed-calm-articles-per-feed' entries that no rule
excludes, or its newest one if it is Casual, newest first.  EXCLUDED
is non-nil if a rule excluded one of the entries looked at.  In
Saved, DATE and ENTRIES are those of the feed's saved entries, all of
them, instead."
  feed-id title tier rules date entries excluded)

(defun elfeed-calm--words (entry)
  "Return the number of words in ENTRY's content once its markup is removed."
  (length (split-string
           (replace-regexp-in-string
            "<[^>]*>" " " (or (elfeed-deref (elfeed-entry-content entry)) "")))))

(defun elfeed-calm--exclusion (entry rules)
  "Return how one of RULES excludes ENTRY, or nil; see `elfeed-calm-rules'.
The value is (RULE . VALUE) for the first title, tag, author or link
rule that matches ENTRY, or else for the first length rule that does.
VALUE is the first of ENTRY's author names that RULE matches for an
author rule, ENTRY's count of words for a length rule, and non-nil
otherwise.  ENTRY's content is read only if no other rule excludes it."
  (let ((case-fold-search t)
        count)
    (or (cl-loop
         for rule in rules
         for value = (pcase rule
                       (`(title . ,regexp)
                        (string-match-p regexp (or (elfeed-meta entry :title)
                                                   (elfeed-entry-title entry)
                                                   "")))
                       (`(tag . ,tag) (memq tag (elfeed-entry-tags entry)))
                       (`(author . ,regexp)
                        (cl-loop for author in (elfeed-meta entry :authors)
                                 for name = (or (plist-get author :name) "")
                                 when (string-match-p regexp name) return name))
                       (`(url . ,regexp)
                        (string-match-p regexp (or (elfeed-entry-link entry) ""))))
         when value return (cons rule value))
        (cl-flet ((words ()
                    (with-memoization count (elfeed-calm--words entry))))
          (cl-loop for rule in rules
                   when (pcase rule
                          (`(shorter-than . ,limit) (< (words) limit))
                          (`(longer-than . ,limit) (> (words) limit)))
                   return (cons rule (words)))))))

(defun elfeed-calm--group (id)
  "Return a new group for the feed with ID, without entries."
  (let ((feed (elfeed-db-get-feed id)))
    (elfeed-calm-group-create
     :feed-id id
     :title (or (elfeed-meta feed :title) (elfeed-feed-title feed) id)
     :tier (elfeed-meta feed :elfeed-calm-tier)
     :rules (alist-get id elfeed-calm-rules nil nil #'equal))))

(defun elfeed-calm-groups (&optional alphabetical)
  "Return a group for every subscribed feed, in Reading Room order.
Favorites come first, then Regular, Casual and Library feeds.  Within
each tier, feeds with entries come first, the newest latest entry
first; feeds without entries follow.  Entries excluded by
`elfeed-calm-rules' count as none.  If ALPHABETICAL is non-nil,
feeds are in the order of their titles instead, ignoring case.  Ties
are broken by feed ID.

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
        (puthash url (elfeed-calm--group url) groups)))
    ;; Visit newest first, so the first entry seen per feed is its newest.
    (elfeed-db-visit (entry)
      (let* ((id (elfeed-entry-feed-id entry))
             (group (gethash id groups 'unseen)))
        (when (eq group 'unseen)
          (setq group (puthash id
                               (when (member (car (split-string id "::"))
                                             accounts)
                                 (elfeed-calm--group id))
                               groups)))
        ;; A group needs entries until it has a date and its slots are
        ;; full; its rules are tried only on the entries it needs.
        (when group
          (let ((free (< (length (elfeed-calm-group-entries group))
                         (if (eq (elfeed-calm-group-tier group) 'casual)
                             1
                           elfeed-calm-articles-per-feed))))
            (when (or free (null (elfeed-calm-group-date group)))
              (if (elfeed-calm--exclusion entry (elfeed-calm-group-rules group))
                  (setf (elfeed-calm-group-excluded group) t)
                (cl-callf or (elfeed-calm-group-date group)
                  (elfeed-entry-date entry))
                (when free
                  (cl-callf append (elfeed-calm-group-entries group)
                    (list entry)))))))))
    (let ((groups (cl-loop for group being the hash-values of groups
                           when group collect group)))
      ;; Each sort is stable, so its ties stay in the previous order.
      (cl-callf cl-stable-sort groups #'string<
                :key #'elfeed-calm-group-feed-id)
      (if alphabetical
          (cl-callf cl-stable-sort groups #'string<
                    :key (lambda (group)
                           (downcase (elfeed-calm-group-title group))))
        (cl-callf cl-stable-sort groups #'>
                  :key (lambda (group)
                         (or (elfeed-calm-group-date group) -1.0e+INF))))
      (cl-stable-sort groups #'<
                      :key (lambda (group)
                             (cl-position (elfeed-calm-group-tier group)
                                          elfeed-calm--tiers :key #'cdr))))))

(defun elfeed-calm--saved-groups ()
  "Return a group for every feed with a stored entry tagged `saved'.
Each group's entries are all the feed's entries tagged `saved', newest
first, whatever the feed's tier and `elfeed-calm-rules', and its date
that of the newest.  Feeds no longer subscribed are included.  Groups
are in the order of their dates, newest first, ties in the order
Elfeed visits the entries, that of its search buffer."
  (let (groups)
    ;; Visit newest first, so groups are met in the order they are shown.
    (elfeed-db-visit (entry)
      (when (memq 'saved (elfeed-entry-tags entry))
        (let* ((feed-id (elfeed-entry-feed-id entry))
               (group (cl-find feed-id groups
                               :key #'elfeed-calm-group-feed-id
                               :test #'equal)))
          (unless group
            (setq group (elfeed-calm--group feed-id))
            (setf (elfeed-calm-group-date group) (elfeed-entry-date entry))
            (push group groups))
          (cl-callf append (elfeed-calm-group-entries group) (list entry)))))
    (nreverse groups)))

(defun elfeed-calm--heading (prefix group)
  "Return the heading line of GROUP, its age aligned to the right edge.
The line starts with PREFIX, then the title.  The age, if GROUP has
entries, is how long ago the newest entry was published, in whole
minutes, hours, days or years.  A plain space always separates title
and age.  The stretch after it aligns the age
one column short of the window edge, where a terminal would wrap, and
shrinks to nothing when the window is too narrow."
  (concat
   prefix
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

(defvar-local elfeed-calm--groups nil
  "The groups shown in this buffer's view, outside an archive, in order.")

(defvar-local elfeed-calm--folded nil
  "The feed IDs of the feeds folded in this buffer.")

(defun elfeed-calm--insert-article (entry &optional explanation)
  "Insert ENTRY's article line, its title dimmed if ENTRY is read.
The title follows two spaces, the first of them ★ if ENTRY is tagged
`saved'.  The second is displayed as a stretch to column 2, so the
title starts there however wide the mark.  If ENTRY is partly read,
`elfeed-calm-partial-mark' follows the title after a space, in the
face `elfeed-calm-partial'.  EXPLANATION, if non-nil, follows after a
dash, in the face `elfeed-calm-explanation'."
  ;; Title as in the Elfeed search buffer, falling back to the link.
  (let ((title (or (elfeed-meta entry :title) (elfeed-entry-title entry))))
    (when (member title '(nil ""))
      (setq title (elfeed-entry-link entry)))
    (unless (memq 'unread (elfeed-entry-tags entry))
      (setq title (propertize title 'face 'elfeed-calm-read-article)))
    (insert (propertize (concat (if (elfeed-tagged-p 'saved entry) "★" " ")
                                (propertize " " 'display '(space :align-to 2))
                                title
                                (when (and elfeed-calm-partial-mark
                                           (elfeed-meta
                                            entry :elfeed-calm-position))
                                  (propertize
                                   (concat " " elfeed-calm-partial-mark)
                                   'face 'elfeed-calm-partial))
                                (when explanation
                                  (propertize (concat " — " explanation)
                                              'face 'elfeed-calm-explanation))
                                "\n")
                        'elfeed-calm-entry-id (elfeed-entry-id entry)))))

(defun elfeed-calm--insert-group (group)
  "Insert GROUP's heading and, unless the feed is folded, its articles.
The title follows ▸ if the feed is folded, ▾ otherwise, or two spaces
if GROUP has no entries."
  (let* ((id (elfeed-calm-group-feed-id group))
         (folded (member id elfeed-calm--folded)))
    (insert (propertize (elfeed-calm--heading
                         (cond ((null (elfeed-calm-group-entries group)) "  ")
                               (folded "▸ ")
                               (t "▾ "))
                         group)
                        'elfeed-calm-feed-id id))
    (unless folded
      (mapc #'elfeed-calm--insert-article (elfeed-calm-group-entries group)))))

;; A feed's archive

(defvar-local elfeed-calm--room nil
  "In an article, archive or directory, the buffer it was opened from.")

(defvar-local elfeed-calm--window nil
  "In an article, archive or directory, the window it was opened from.")

(defvar-local elfeed-calm--feed nil
  "In an archive, the group of its feed as the view it came from listed it.")

(defvar-local elfeed-calm--heading-row 0
  "In an archive, the screen row of its feed's line in the view it came from.")

(defvar-local elfeed-calm--filter ""
  "In an archive, its Elfeed search filter string.")

(defvar-local elfeed-calm--entries nil
  "In an archive, its feed's entries that match its filter, newest first.
This is the snapshot read when the archive was last drawn, without
the entries `elfeed-calm--filtered' has.")

(defvar-local elfeed-calm--filtered nil
  "In an archive, its feed's entries that match its filter and a rule excludes.
Each element is (ENTRY RULE . VALUE), newest first, where (RULE . VALUE)
is what `elfeed-calm--exclusion' returned when the archive was last drawn.")

(defvar-local elfeed-calm--unfolded nil
  "In an archive, non-nil if its Filtered section is unfolded.")

(defvar-local elfeed-calm--shown 0
  "In an archive, the number of `elfeed-calm--entries' it shows.")

(defun elfeed-calm--insert-articles (count)
  "Insert the lines of the archive's next COUNT articles at point.
A month heading precedes each article of another month than the
article before it, whether shown before or now.  If articles remain
unshown, a last line says how many."
  (let* ((shown elfeed-calm--shown)
         (month (when (> shown 0)
                  (format-time-string
                   "%B %Y" (elfeed-entry-date
                            (nth (1- shown) elfeed-calm--entries))))))
    (dolist (entry (take count (nthcdr shown elfeed-calm--entries)))
      (let ((new (format-time-string "%B %Y" (elfeed-entry-date entry))))
        (unless (equal new month)
          (setq month new)
          (insert "\n" (propertize month 'face 'elfeed-calm-feed-heading
                                   'elfeed-calm-month month)
                  "\n")))
      (elfeed-calm--insert-article entry)
      (cl-incf elfeed-calm--shown)))
  (let ((left (- (length elfeed-calm--entries) elfeed-calm--shown)))
    (when (> left 0)
      (insert (propertize (format "  … %d older article%s\n"
                                  left (if (= left 1) "" "s"))
                          'elfeed-calm-more t)))))

(defun elfeed-calm--insert-filtered ()
  "Insert the archive's Filtered heading and, if unfolded, its articles.
The heading follows ▸ if the section is folded, ▾ otherwise.  Each
article's line explains what excludes it."
  (insert (propertize (concat (if elfeed-calm--unfolded "▾ " "▸ ")
                              (propertize (format "Filtered (%d)"
                                                  (length elfeed-calm--filtered))
                                          'face 'elfeed-calm-feed-heading))
                      'elfeed-calm-month 'filtered)
          "\n")
  (when elfeed-calm--unfolded
    (pcase-dolist (`(,entry ,rule . ,value) elfeed-calm--filtered)
      (elfeed-calm--insert-article
       entry
       (pcase rule
         (`(title . ,regexp) (format "title matches %S" regexp))
         (`(tag . ,tag) (format "tagged %s" tag))
         (`(author . ,regexp) (format "author %s matches %S" value regexp))
         (`(url . ,regexp) (format "link matches %S" regexp))
         (`(,kind . ,limit)
          (format "%d word%s, %s than %d" value (if (= value 1) "" "s")
                  (if (eq kind 'shorter-than) "shorter" "longer")
                  limit)))))))

(defun elfeed-calm--draw-archive ()
  "Insert the archive, re-reading its feed's entries that match its filter.
The entries a rule of the feed in `elfeed-calm-rules' excludes go to
the Filtered section, the others under their months.  Show at least a
page of the others and, with new entries, every one shown before that
still matches and is not excluded, down to the last one shown."
  (let* ((feed-id (elfeed-calm-group-feed-id elfeed-calm--feed))
         (feed (elfeed-db-get-feed feed-id))
         (filter (elfeed-search-parse-filter elfeed-calm--filter))
         (rules (alist-get feed-id elfeed-calm-rules nil nil #'equal))
         (last (when (> elfeed-calm--shown 0)
                 (nth (1- elfeed-calm--shown) elfeed-calm--entries)))
         (count 0)
         entries filtered)
    ;; `elfeed-search-filter' ends the visit early on an age or limit.
    ;; The visit binds `id' around its body, hence FEED-ID.
    (elfeed-db-visit (entry)
      (when (and (equal (elfeed-entry-feed-id entry) feed-id)
                 (elfeed-search-filter filter entry feed count))
        (if-let* ((match (elfeed-calm--exclusion entry rules)))
            (push (cons entry match) filtered)
          (push entry entries))
        (cl-incf count)))
    (setq entries (nreverse entries)
          filtered (nreverse filtered))
    (let ((shown (max elfeed-calm-archive-page-size
                      (1+ (or (cl-position last entries) -1)))))
      (setq elfeed-calm--entries entries
            elfeed-calm--filtered filtered
            elfeed-calm--shown 0)
      (insert (propertize (elfeed-calm-group-title elfeed-calm--feed)
                          'face 'elfeed-calm-title)
              "\n")
      (unless (equal elfeed-calm--filter "")
        (insert "Filter: " elfeed-calm--filter "\n"))
      (when filtered
        (insert "\n")
        (elfeed-calm--insert-filtered))
      (cond (entries (elfeed-calm--insert-articles shown))
            ((null filtered) (insert "\nNo articles match.\n"))))))

(defun elfeed-calm--row (line)
  "Return the selected window's screen row LINE starts on, or 0 if above it."
  (if (< line (window-start))
      0
    (count-screen-lines (window-start) line)))

(defun elfeed-calm--scroll (row)
  "Scroll the selected window so that point's line is on screen ROW."
  (set-window-start nil (save-excursion (forward-line 0)
                                        (vertical-motion (- row))
                                        (point))))

(defun elfeed-calm--line-finder ()
  "Return a function that finds point's line again after a redraw.
The function returns the start of the line of the same article, month
heading, section heading or line of older articles, or else of the
same feed's heading, or in an archive of the heading of the month or
section the article was under; on a blank line, of the blank line
above the feed or section heading that followed it; at the end of a
buffer not empty, the end of the buffer; or else the first line."
  (let ((end (and (eobp) (not (bobp))))
        (line (cl-loop for property in '(elfeed-calm-entry-id
                                         elfeed-calm-month elfeed-calm-more
                                         elfeed-calm-section)
                       for value = (get-text-property (pos-bol) property)
                       when value return (list property value)))
        (feed-id (elfeed-calm--line-feed))
        (month (when-let* ((end (previous-single-property-change
                                 (pos-bol) 'elfeed-calm-month)))
                 (get-text-property (1- end) 'elfeed-calm-month)))
        (next (cl-loop for property in '(elfeed-calm-feed-id
                                         elfeed-calm-section)
                       for value = (get-text-property (pos-bol 2) property)
                       when value return (list property value))))
    (lambda ()
      (or (cond (end (point-max))
                ((and line (apply #'elfeed-calm--find line)))
                (feed-id (or (elfeed-calm--find 'elfeed-calm-feed-id feed-id)
                             (and month
                                  (elfeed-calm--find 'elfeed-calm-month month))))
                (next (when-let* ((heading (apply #'elfeed-calm--find next)))
                        (1- heading))))
          (point-min)))))

(defun elfeed-calm--insert-sections (groups insert)
  "Insert GROUPS with INSERT, under a heading per tier once any is not Regular.
INSERT is called with each group in turn.  Each heading follows a blank
line and precedes the first group of its tier; a tier without groups
has none."
  ;; Without tiers every feed is in SECTION: no section headings.
  (let ((section (and (cl-some #'elfeed-calm-group-tier groups) 'none)))
    (dolist (group groups)
      (unless (eq (elfeed-calm-group-tier group) section)
        (setq section (elfeed-calm-group-tier group))
        (let ((name (car (rassq section elfeed-calm--tiers))))
          (insert "\n" (propertize name 'face 'elfeed-calm-section-heading
                                   'elfeed-calm-section name)
                  "\n")))
      (funcall insert group))))

(defun elfeed-calm--draw-directory ()
  "Insert the directory: a line per subscribed feed, in tiers by title."
  (let ((groups (elfeed-calm-groups t)))
    (setq elfeed-calm--groups groups)
    (insert (propertize "Directory" 'face 'elfeed-calm-title) "\n")
    ;; Section headings follow a blank line of their own.
    (unless (cl-some #'elfeed-calm-group-tier groups)
      (insert "\n"))
    (unless groups
      (insert "No subscriptions.  Add feed URLs to `elfeed-feeds'.\n"))
    (elfeed-calm--insert-sections
     groups
     (lambda (group)
       (insert (propertize (elfeed-calm--heading "  " group)
                           'elfeed-calm-feed-id
                           (elfeed-calm-group-feed-id group)))))))

(defun elfeed-calm--draw-feeds (title groups empty &optional sections)
  "Insert the view TITLE with GROUPS, each feed's heading after a blank line.
Without GROUPS, say EMPTY instead.  If SECTIONS is non-nil, insert
the groups under a heading per tier once any is not Regular."
  (let ((insert (lambda (group)
                  (insert "\n")
                  (elfeed-calm--insert-group group))))
    (setq elfeed-calm--groups groups)
    (insert (propertize title 'face 'elfeed-calm-title) "\n")
    (unless groups
      (insert "\n" empty "\n"))
    (if sections
        (elfeed-calm--insert-sections groups insert)
      (mapc insert groups))))

(defun elfeed-calm--redraw (&rest _)
  "Redraw this view of the package from the database.
The view is the Reading Room, Favorites, Saved, an archive or the
directory.
The buffer's point and that of every window showing it stay on the
same article or feed, as found by `elfeed-calm--line-finder', and each
window keeps that line on its screen row."
  (let* ((finder (elfeed-calm--line-finder))
         (places (cl-loop for window in (get-buffer-window-list nil nil t)
                          collect (with-selected-window window
                                    (list window (elfeed-calm--line-finder)
                                          (elfeed-calm--row (pos-bol))))))
         (inhibit-read-only t))
    (erase-buffer)
    (cond
     ((derived-mode-p 'elfeed-calm-archive-mode)
      (elfeed-calm--draw-archive))
     ((derived-mode-p 'elfeed-calm-directory-mode)
      (elfeed-calm--draw-directory))
     ((derived-mode-p 'elfeed-calm-favorites-mode)
      (elfeed-calm--draw-feeds
       "Favorites"
       (cl-remove-if-not (lambda (group)
                           (eq (elfeed-calm-group-tier group) 'favorites))
                         (elfeed-calm-groups))
       (concat "No Favorites.  "
               "Make a feed one with * in the Reading Room or directory.")))
     ((derived-mode-p 'elfeed-calm-saved-mode)
      (elfeed-calm--draw-feeds
       "Saved" (elfeed-calm--saved-groups)
       (concat "No saved articles.  "
               "Save one with s on its line in any view.")))
     (t
      (let ((groups (elfeed-calm-groups)))
        (elfeed-calm--draw-feeds
         "Reading Room"
         (cl-remove 'library groups :key #'elfeed-calm-group-tier)
         (if groups
             (concat "Every subscription is in the Library.  "
                     "Bring one back with t, or from the directory (d).")
           "No subscriptions.  Add feed URLs to `elfeed-feeds'.")
         t))))
    ;; Selecting a window moves the buffer's point, so it goes last.
    (pcase-dolist (`(,window ,finder ,row) places)
      (with-selected-window window
        (goto-char (funcall finder))
        (elfeed-calm--scroll row)))
    (goto-char (funcall finder))))

(defun elfeed-calm--sync (&optional entries tags untag)
  "Show the tags and progress of articles on their lines in every view.
Dim read articles' titles and undim the rest, start saved articles'
lines with ★ and the rest with a space, and add
`elfeed-calm-partial-mark' after the titles of partly read articles
and remove it from the rest.  Elfeed runs its tag hooks before it
changes tags: TAGS are about to be added to ENTRIES, or removed from
them if UNTAG is non-nil.  The cost grows with the number of ENTRIES
plus that of article lines."
  (let ((pending (make-hash-table :test #'eq)))
    (dolist (entry entries)
      (puthash entry (if untag
                         (cl-set-difference (elfeed-entry-tags entry) tags)
                       (append tags (elfeed-entry-tags entry)))
               pending))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'elfeed-calm-mode)
          (save-excursion
            (goto-char (point-min))
            (let ((inhibit-read-only t))
              (while (not (eobp))
                (when-let* ((id (get-text-property (point)
                                                   'elfeed-calm-entry-id))
                            (entry (elfeed-db-get-entry id)))
                  (let* ((new (gethash entry pending (elfeed-entry-tags entry)))
                         (mark (if (memq 'saved new) ?★ ?\s))
                         ;; The title follows two characters of
                         ;; indentation and ends where the face of a
                         ;; partial mark or an explanation begins.
                         (end (next-single-property-change
                               (+ (point) 2) 'face nil (pos-eol)))
                         (marked (eq (get-text-property end 'face)
                                     'elfeed-calm-partial))
                         (partial (elfeed-meta entry :elfeed-calm-position)))
                    (put-text-property
                     (+ (point) 2) end
                     'face
                     (unless (memq 'unread new) 'elfeed-calm-read-article))
                    (cond ((and marked (not partial))
                           (delete-region end (next-single-property-change
                                               end 'face nil (pos-eol))))
                          ((and partial (not marked) elfeed-calm-partial-mark)
                           (save-excursion
                             (goto-char end)
                             (insert (propertize
                                      (concat " " elfeed-calm-partial-mark)
                                      'face 'elfeed-calm-partial)))))
                    ;; Inserted before the old mark goes, the new one
                    ;; leaves every point and window start in place.
                    (unless (eq (char-after) mark)
                      (insert (propertize (string mark)
                                          'elfeed-calm-entry-id id))
                      (delete-char 1))))
                (forward-line 1)))))))))

(defun elfeed-calm--tag-hook (entries tags)
  "Show on their lines that ENTRIES gain TAGS, if `unread' or `saved'."
  (when (or (memq 'unread tags) (memq 'saved tags))
    (elfeed-calm--sync entries tags)))

(defun elfeed-calm--untag-hook (entries tags)
  "Show on their lines that ENTRIES lose TAGS, if `unread' or `saved'."
  (when (or (memq 'unread tags) (memq 'saved tags))
    (elfeed-calm--sync entries tags t)))

;; Reading Room commands

(defvar-keymap elfeed-calm-mode-map
  :doc "Keymap for `elfeed-calm-mode'."
  "n" #'elfeed-calm-next-article
  "p" #'elfeed-calm-previous-article
  "N" #'elfeed-calm-next-feed
  "P" #'elfeed-calm-previous-feed
  "j" #'elfeed-calm-jump-to-feed
  "RET" #'elfeed-calm-open
  "SPC" #'elfeed-calm-preview
  "r" #'elfeed-calm-restart
  "b" #'elfeed-calm-browse-url
  "u" #'elfeed-calm-toggle-unread
  "s" #'elfeed-calm-toggle-saved
  "x" #'elfeed-calm-exclude
  "c" #'elfeed-calm-capture
  "TAB" #'elfeed-calm-toggle-feed
  "<backtab>" #'elfeed-calm-toggle-all-feeds
  "G" #'elfeed-calm-update
  "d" #'elfeed-calm-directory
  "t" #'elfeed-calm-set-tier
  ">" #'elfeed-calm-promote-feed
  "<" #'elfeed-calm-demote-feed
  "*" #'elfeed-calm-toggle-favorite
  "m" #'elfeed-calm-move-to-library
  ;; 6 stays a digit argument, for Highlights to come.
  "1" #'elfeed-calm
  "2" #'elfeed-calm-directory
  "3" #'elfeed-search
  "4" #'elfeed-calm-favorites
  "5" #'elfeed-calm-saved)

(define-derived-mode elfeed-calm-mode special-mode "Elfeed-Calm"
  "Major mode for the Elfeed Reading Room, and parent of the other views'.
The other views are Favorites, Saved, a feed's archive and the
directory.
Each heading line carries its feed ID in the `elfeed-calm-feed-id'
text property, and each article line its entry ID in the
`elfeed-calm-entry-id' text property, starts with ★ if the article
is tagged `saved', and has `elfeed-calm-partial-mark' after its title
if it is partly read.  A folded feed's article lines are left out of
the buffer.

Long lines wrap at word boundaries, so that in a narrow window a
heading's age moves to the next screen line whole.

The buffer is redrawn only on request.  Meanwhile Elfeed's tag hooks
and `elfeed-db-update-hook' dim or undim article lines and add or
remove their ★ in place, and partial marks follow reading positions.

\\{elfeed-calm-mode-map}"
  (setq-local revert-buffer-function #'elfeed-calm--redraw)
  (setq-local word-wrap t)
  (add-hook 'elfeed-tag-hook #'elfeed-calm--tag-hook)
  (add-hook 'elfeed-untag-hook #'elfeed-calm--untag-hook)
  (add-hook 'elfeed-db-update-hook #'elfeed-calm--sync))

(defvar-keymap elfeed-calm-archive-mode-map
  :doc "Keymap for `elfeed-calm-archive-mode'.
Its parent is `elfeed-calm-mode-map'.  The feed keys move by month
instead, the feed folding key folds the Filtered section, and the key
folding all feeds and the feed completion key do nothing."
  "/" #'elfeed-calm-archive-search
  "e" #'elfeed-calm-edit-rule
  "<remap> <elfeed-calm-next-feed>" #'elfeed-calm-next-month
  "<remap> <elfeed-calm-previous-feed>" #'elfeed-calm-previous-month
  "<remap> <elfeed-calm-jump-to-feed>" #'undefined
  "<remap> <elfeed-calm-toggle-feed>" #'elfeed-calm-toggle-filtered
  "<remap> <elfeed-calm-toggle-all-feeds>" #'undefined
  "<remap> <quit-window>" #'elfeed-calm-archive-quit)

(define-derived-mode elfeed-calm-archive-mode elfeed-calm-mode
  "Elfeed-Calm-Archive"
  "Major mode for a feed's archive, opened from its heading or directory line.
The archive lists the feed's locally stored entries that match its
filter, newest first, under a heading per month.  It shows
`elfeed-calm-archive-page-size' articles at first and more on request.
The entries that `elfeed-calm-rules' excludes are in a Filtered
section before the months instead, folded at first, each with what
excludes it.  Articles behave as in the Reading Room.  Each month
heading carries the month in the `elfeed-calm-month' text property,
the Filtered heading `filtered' there, and the line of older articles
the `elfeed-calm-more' text property.

\\{elfeed-calm-archive-mode-map}")

(defvar-keymap elfeed-calm-directory-mode-map
  :doc "Keymap for `elfeed-calm-directory-mode'.
Its parent is `elfeed-calm-mode-map'.  The article keys move by feed
and the feed keys by tier section instead, and the folding keys do
nothing."
  ;; A remapped command is not remapped again, so n moves by feed.
  "<remap> <elfeed-calm-next-article>" #'elfeed-calm-next-feed
  "<remap> <elfeed-calm-previous-article>" #'elfeed-calm-previous-feed
  "<remap> <elfeed-calm-next-feed>" #'elfeed-calm-next-section
  "<remap> <elfeed-calm-previous-feed>" #'elfeed-calm-previous-section
  "<remap> <elfeed-calm-toggle-feed>" #'undefined
  "<remap> <elfeed-calm-toggle-all-feeds>" #'undefined
  "<remap> <quit-window>" #'elfeed-calm-directory-quit)

(define-derived-mode elfeed-calm-directory-mode elfeed-calm-mode
  "Elfeed-Calm-Directory"
  "Major mode for the directory, which lists every subscribed feed.
The directory has a line per feed, Library feeds included, under the
heading of its tier once any feed is not Regular, and in the order of
titles within a tier.  Each feed's line carries its feed ID in the
`elfeed-calm-feed-id' text property and opens the feed's archive.

\\{elfeed-calm-directory-mode-map}")

(define-derived-mode elfeed-calm-favorites-mode elfeed-calm-mode
  "Elfeed-Calm-Favorites"
  "Major mode for Favorites, the Reading Room narrowed to the Favorites tier.

\\{elfeed-calm-favorites-mode-map}")

(define-derived-mode elfeed-calm-saved-mode elfeed-calm-mode
  "Elfeed-Calm-Saved"
  "Major mode for Saved, which lists every stored article tagged `saved'.
Each is under the heading of its feed, whatever the feed's tier and rules.
The view stays as drawn: an article whose tag is removed keeps its
line, without its ★, until the next redraw.

\\{elfeed-calm-saved-mode-map}")

(declare-function evil-define-key* "evil-core")
(declare-function evil-define-minor-mode-key "evil-core")

;; In evil's normal state, which shadows the keys above, the Reading
;; Room follows evil-collection's conventions, leaving j, k and SPC to
;; evil.  Evil leaves <backtab> alone, but takes TAB for jumping.
(with-eval-after-load 'evil
  (evil-define-key* 'normal elfeed-calm-mode-map
    (kbd "TAB") #'elfeed-calm-toggle-feed
    "gj" #'elfeed-calm-next-article
    "gk" #'elfeed-calm-previous-article
    "]]" #'elfeed-calm-next-feed
    "[[" #'elfeed-calm-previous-feed
    "J" #'elfeed-calm-jump-to-feed
    (kbd "RET") #'elfeed-calm-open
    "gO" #'elfeed-calm-preview
    "r" #'elfeed-calm-restart
    "go" #'elfeed-calm-browse-url
    "gx" #'elfeed-calm-browse-url
    "u" #'elfeed-calm-toggle-unread
    "s" #'elfeed-calm-toggle-saved
    "x" #'elfeed-calm-exclude
    "c" #'elfeed-calm-capture
    "gr" #'elfeed-calm-update
    "d" #'elfeed-calm-directory
    "t" #'elfeed-calm-set-tier
    ">" #'elfeed-calm-promote-feed
    "<" #'elfeed-calm-demote-feed
    "*" #'elfeed-calm-toggle-favorite
    "m" #'elfeed-calm-move-to-library
    ;; The digits stay evil's counts, and g t goes to a view, not a tab.
    "gtr" #'elfeed-calm
    "gtd" #'elfeed-calm-directory
    "gte" #'elfeed-search
    "gtf" #'elfeed-calm-favorites
    "gts" #'elfeed-calm-saved
    "q" #'quit-window
    "ZZ" #'quit-window
    "ZQ" #'quit-window)
  ;; In an archive / stays evil's search, and s saves as elsewhere.
  (evil-define-key* 'normal elfeed-calm-archive-mode-map
    "S" #'elfeed-calm-archive-search
    "e" #'elfeed-calm-edit-rule)
  ;; Unlike `evil-define-key*', this binding is active as soon as the
  ;; minor mode is turned on in a buffer already in normal state.
  (evil-define-minor-mode-key 'normal 'elfeed-calm-article-mode
    "r" #'elfeed-calm-restart))

(defun elfeed-calm--find (property value)
  "Return the start of the first text with PROPERTY `equal' to VALUE, or nil."
  (cl-loop for pos = (point-min)
           then (next-single-property-change pos property)
           while pos
           when (equal (get-text-property pos property) value) return pos))

(defun elfeed-calm--goto (property direction noun)
  "Move to the nearest line with PROPERTY after the current line.
With DIRECTION -1 instead of 1, move to the nearest one before it.
If there is none, stay put and signal a `user-error' about NOUN.
Return the new position."
  (goto-char
   (or (save-excursion
         (forward-line 0)
         (cl-loop while (zerop (forward-line direction))
                  ;; Moving onto an archive's line of older articles
                  ;; shows them, so that walking never stops there.
                  when (and (> direction 0)
                            (get-text-property (point) 'elfeed-calm-more))
                  do (let ((inhibit-read-only t))
                       (delete-region (point) (point-max))
                       (save-excursion
                         (elfeed-calm--insert-articles
                          elfeed-calm-archive-page-size)))
                  when (get-text-property (point) property) return (point)))
       (user-error "No %s %s" (if (> direction 0) "next" "previous") noun))))

(defun elfeed-calm-next-article ()
  "Move to the next article, across feeds.
In an archive, past the last article shown, show the next ones."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--goto 'elfeed-calm-entry-id 1 "article"))

(defun elfeed-calm-previous-article ()
  "Move to the previous article, across feeds."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--goto 'elfeed-calm-entry-id -1 "article"))

(defun elfeed-calm-next-feed ()
  "Move to the next feed's heading."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--goto 'elfeed-calm-feed-id 1 "feed"))

(defun elfeed-calm-previous-feed ()
  "Move to the previous feed's heading."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--goto 'elfeed-calm-feed-id -1 "feed"))

(defun elfeed-calm-next-month ()
  "Move to the next month's heading in an archive."
  (interactive nil elfeed-calm-archive-mode)
  (elfeed-calm--goto 'elfeed-calm-month 1 "month"))

(defun elfeed-calm-previous-month ()
  "Move to the previous month's heading in an archive."
  (interactive nil elfeed-calm-archive-mode)
  (elfeed-calm--goto 'elfeed-calm-month -1 "month"))

(defun elfeed-calm-next-section ()
  "Move to the next tier's heading in the directory."
  (interactive nil elfeed-calm-directory-mode)
  (elfeed-calm--goto 'elfeed-calm-section 1 "section"))

(defun elfeed-calm-previous-section ()
  "Move to the previous tier's heading in the directory."
  (interactive nil elfeed-calm-directory-mode)
  (elfeed-calm--goto 'elfeed-calm-section -1 "section"))

(defun elfeed-calm--read-feed (groups)
  "Read the title of a feed among GROUPS with completion; return its group.
Feeds sharing a title are told apart by their feed IDs."
  (let* ((titles (mapcar #'elfeed-calm-group-title groups))
         (feeds (cl-loop for group in groups
                         for title in titles
                         for id = (elfeed-calm-group-feed-id group)
                         collect (cons (if (> (cl-count title titles
                                                        :test #'equal)
                                              1)
                                           (format "%s (%s)" title id)
                                         title)
                                       group))))
    (or (cdr (assoc (completing-read "Feed: " feeds nil t) feeds))
        (user-error "No such feed"))))

(defun elfeed-calm-jump-to-feed (feed-id)
  "Move to the heading of the feed with FEED-ID.
Interactively, read the title of a feed in this view with completion.
Feeds sharing a title are told apart by their feed IDs."
  (interactive
   (list (elfeed-calm-group-feed-id (elfeed-calm--read-feed elfeed-calm--groups)))
   elfeed-calm-mode)
  (goto-char (elfeed-calm--find 'elfeed-calm-feed-id feed-id)))

(defun elfeed-calm--line-feed ()
  "Return the feed ID of the heading or article on this line, or nil."
  (or (get-text-property (pos-bol) 'elfeed-calm-feed-id)
      (when-let* ((id (get-text-property (pos-bol) 'elfeed-calm-entry-id)))
        (elfeed-entry-feed-id (elfeed-db-get-entry id)))))

(defun elfeed-calm--refold (folded)
  "Fold the feeds whose IDs are in FOLDED and unfold all others.
Redraw only the feeds whose fold changes, moving point to the heading
of its feed if that is one of them.  The line point ends on keeps its
row in the selected window, or comes to the top row if it was above
the window, so that nothing moves but the lines folded or unfolded."
  (let* ((changed (cl-loop for group in elfeed-calm--groups
                           for id = (elfeed-calm-group-feed-id group)
                           when (xor (member id folded)
                                     (member id elfeed-calm--folded))
                           collect group))
         (id (elfeed-calm--line-feed))
         (line (if (member id folded)
                   (elfeed-calm--find 'elfeed-calm-feed-id id)
                 (pos-bol)))
         (row (elfeed-calm--row line))
         (inhibit-read-only t))
    (setq elfeed-calm--folded folded)
    ;; Point and window starts in a redrawn feed end on its heading.
    (dolist (group changed)
      (save-excursion
        (goto-char (elfeed-calm--find 'elfeed-calm-feed-id
                                      (elfeed-calm-group-feed-id group)))
        (delete-region (point)
                       (progn (forward-line 1)
                              (while (get-text-property
                                      (point) 'elfeed-calm-entry-id)
                                (forward-line 1))
                              (point)))
        (elfeed-calm--insert-group group)))
    (elfeed-calm--scroll row)))

(defun elfeed-calm--line-group (&optional excluded)
  "Return the group of the feed whose heading or article is on this line.
Signal a `user-error' if there is none or it has no articles, counting
ones a rule excludes if EXCLUDED is non-nil."
  (let* ((id (or (elfeed-calm--line-feed) (user-error "No feed on this line")))
         (group (cl-find id elfeed-calm--groups
                         :key #'elfeed-calm-group-feed-id :test #'equal)))
    (unless (or (elfeed-calm-group-entries group)
                (and excluded (elfeed-calm-group-excluded group)))
      (user-error "This feed has no articles"))
    group))

(defun elfeed-calm-toggle-feed ()
  "Fold or unfold the feed whose heading or article is on this line.
Folding hides the feed's articles and leaves its heading, where point
moves if it was on one of them."
  (interactive nil elfeed-calm-mode)
  (let ((id (elfeed-calm-group-feed-id (elfeed-calm--line-group))))
    (elfeed-calm--refold (if (member id elfeed-calm--folded)
                             (remove id elfeed-calm--folded)
                           (cons id elfeed-calm--folded)))))

(defun elfeed-calm-toggle-all-feeds ()
  "Fold all feeds if any is unfolded, or else unfold them all.
If point is on an article, it moves to the article's feed heading."
  (interactive nil elfeed-calm-mode)
  (let ((ids (cl-loop for group in elfeed-calm--groups
                      when (elfeed-calm-group-entries group)
                      collect (elfeed-calm-group-feed-id group))))
    (elfeed-calm--refold (unless (cl-subsetp ids elfeed-calm--folded
                                             :test #'equal)
                           ids))))

(defun elfeed-calm--entry ()
  "Return the entry on the current line, or signal a `user-error'."
  (elfeed-db-get-entry
   (or (get-text-property (pos-bol) 'elfeed-calm-entry-id)
       (user-error "No article on this line"))))

(defun elfeed-calm-open ()
  "Open the article on this line with `elfeed-show-entry' and mark it read.
In the article, Elfeed's next and previous commands walk the articles
of this view, and quitting returns here.  A partly read article opens
where it was left.

On a feed's heading, open the feed's archive in this window instead,
from its first page and without a filter.  On an archive's line of
older articles, show the next ones and move to the first of them."
  (interactive nil elfeed-calm-mode)
  (cond
   ((get-text-property (pos-bol) 'elfeed-calm-feed-id)
    (let ((group (elfeed-calm--line-group t))
          (room (current-buffer))
          (window (selected-window))
          (row (elfeed-calm--row (pos-bol))))
      (switch-to-buffer "*elfeed-calm-archive*")
      (elfeed-calm-archive-mode)
      (setq elfeed-calm--feed group
            elfeed-calm--heading-row row
            elfeed-calm--room room
            elfeed-calm--window window)
      (elfeed-calm-archive-search "")))
   ((get-text-property (pos-bol) 'elfeed-calm-more)
    (forward-line -1)
    (elfeed-calm-next-article))
   (t
    (let ((entry (elfeed-calm--entry)))
      (elfeed-untag entry 'unread)
      (elfeed-calm--show entry (current-buffer) (selected-window))))))

(defun elfeed-calm-preview ()
  "Show the article on this line in another window, leaving it unread.
The Reading Room stays selected.  The article behaves as if opened
with \\[elfeed-calm-open]."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--show (elfeed-calm--entry) (current-buffer) (selected-window)
                     (lambda (buffer)
                       (display-buffer buffer '(nil (inhibit-same-window . t))))))

(defun elfeed-calm-browse-url (&optional secondary)
  "Open the link of the article on this line with `browse-url'; mark it read.
With prefix argument SECONDARY, use `browse-url-secondary-browser-function'."
  (interactive "P" elfeed-calm-mode)
  (let* ((entry (elfeed-calm--entry))
         (link (or (elfeed-entry-link entry)
                   (user-error "This article has no link"))))
    (when (elfeed--confirm-browse-url-p)
      (elfeed-untag entry 'unread)
      (elfeed-browse-url link secondary))))

(defun elfeed-calm-toggle-unread ()
  "Toggle the `unread' tag of the article on this line.
Then move to the next article, if there is one."
  (interactive nil elfeed-calm-mode)
  (let ((entry (elfeed-calm--entry)))
    (if (elfeed-tagged-p 'unread entry)
        (elfeed-untag entry 'unread)
      (elfeed-tag entry 'unread))
    (ignore-error user-error
      (elfeed-calm--goto 'elfeed-calm-entry-id 1 "article"))))

(defun elfeed-calm-toggle-saved ()
  "Toggle the `saved' tag of the article on this line, leaving point.
The article's lines in every view of the package start with ★ while it
is saved.  Saved lists it from its next redraw on, whatever its
feed's tier and rules."
  (interactive nil elfeed-calm-mode)
  (let ((entry (elfeed-calm--entry)))
    (if (elfeed-tagged-p 'saved entry)
        (elfeed-untag entry 'saved)
      (elfeed-tag entry 'saved))))

(declare-function elfeed-link-store-link "elfeed-link")
(declare-function org-link-set-parameters "ol")

(defun elfeed-calm-store-link ()
  "Store an Org link to the article on this line of a view of the package.
Store the link and properties `elfeed-link-store-link' stores from
Elfeed's article view.  Elsewhere, return nil."
  (when-let* (((derived-mode-p 'elfeed-calm-mode))
              (id (get-text-property (pos-bol) 'elfeed-calm-entry-id)))
    (require 'elfeed-link)
    (let ((major-mode 'elfeed-show-mode)
          (elfeed-show-entry (elfeed-db-get-entry id)))
      (elfeed-link-store-link))))

;; A link type that only stores links, of Elfeed's elfeed: type.
(with-eval-after-load 'ol
  (org-link-set-parameters "elfeed-calm" :store #'elfeed-calm-store-link))

(defun elfeed-calm-capture ()
  "Capture the article on this line with `org-capture'.
The template's %a and %: properties are the article's, from
`elfeed-calm-store-link'.  A prefix argument is `org-capture''s.

To capture a quotation as %i, select it in the article, opened with
\\[elfeed-calm-open], and run `org-capture' there."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--entry)
  (call-interactively #'org-capture))

(defvar-local elfeed-calm--fetching nil
  "Non-nil while the buffer waits for the fetch `elfeed-calm-update' began.")

(defun elfeed-calm--await-fetch (buffer)
  "Redraw BUFFER once Elfeed has no request left; until then look again later.
Elfeed signals no end of a fetch, and its count of requests can drop
to 0 while the callbacks of requests curl sent together still wait in
timers due before this one, which run first."
  (when (buffer-live-p buffer)
    (if (> (elfeed-queue-count-total) 0)
        (run-at-time 0.5 nil #'elfeed-calm--await-fetch buffer)
      (with-current-buffer buffer
        (setq elfeed-calm--fetching nil)
        (elfeed-calm--redraw))
      (message "Fetching feeds...done"))))

(defun elfeed-calm-update ()
  "Redraw the buffer, run `elfeed-update', and redraw again once it is done.
The buffer stays as drawn while the fetch runs, and is redrawn once
Elfeed has no request left, even if Elfeed refuses to start another
update because one is already running."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--redraw)
  (unless elfeed-calm--fetching
    (setq elfeed-calm--fetching t)
    (run-at-time 0.5 nil #'elfeed-calm--await-fetch (current-buffer)))
  (message "Fetching feeds...")
  (elfeed-update))

(defun elfeed-calm-set-tier (feed-id tier)
  "Put the feed with FEED-ID in TIER and redraw this view.
TIER is the symbol of a tier in `elfeed-calm--tiers', nil for Regular.
It is stored in the feed's `elfeed-meta' under :elfeed-calm-tier, part
of the database index that Elfeed saves.  Point stays on its article
or feed, as on \\<elfeed-calm-mode-map>\\[revert-buffer], on the same screen row.
If the feed was on this line and leaves the view, as one sent to the
Library leaves the Reading Room or one taken out of Favorites leaves
Favorites, point moves to the heading of the feed after it, or else
of the one before it.

Interactively, act on the feed whose heading, article or directory
line is on this line, or else read any subscribed feed with
completion, Library feeds included.  Then read the tier with
completion, the feed's current tier being the default.  There are no
tiers in an archive."
  (interactive
   (let* ((group (elfeed-calm--tier-group t))
          (current (car (rassq (elfeed-calm-group-tier group)
                               elfeed-calm--tiers))))
     (list (elfeed-calm-group-feed-id group)
           (cdr (assoc (completing-read
                        (format-prompt "Tier of %s" current
                                       (elfeed-calm-group-title group))
                        elfeed-calm--tiers nil t nil nil current)
                       elfeed-calm--tiers))))
   elfeed-calm-mode)
  (let ((row (elfeed-calm--row (pos-bol)))
        (ids (mapcar #'elfeed-calm-group-feed-id elfeed-calm--groups))
        (here (equal feed-id (elfeed-calm--line-feed))))
    (setf (elfeed-meta (elfeed-db-get-feed feed-id) :elfeed-calm-tier) tier)
    (elfeed-calm--redraw)
    (when (and here (not (elfeed-calm--find 'elfeed-calm-feed-id feed-id)))
      (when-let* ((next (or (cadr (member feed-id ids))
                            (cadr (member feed-id (reverse ids))))))
        (goto-char (elfeed-calm--find 'elfeed-calm-feed-id next))))
    (elfeed-calm--scroll row)))

(defun elfeed-calm--tier-group (read)
  "Return the group of the feed on this line, for a change of its tier.
Without a feed on this line, read one among all subscriptions with
completion if READ is non-nil, or else signal a `user-error'.  In an
archive, which has no tiers, signal one in any case."
  (when (derived-mode-p 'elfeed-calm-archive-mode)
    (user-error "Tiers are set in the Reading Room, not in an archive"))
  (if-let* ((id (elfeed-calm--line-feed)))
      (cl-find id elfeed-calm--groups
               :key #'elfeed-calm-group-feed-id :test #'equal)
    (if read
        (elfeed-calm--read-feed (elfeed-calm-groups))
      (user-error "No feed on this line"))))

(defun elfeed-calm--move-feed (move)
  "Put the feed on this line in the tier MOVE returns, then say so.
MOVE is called with the element of `elfeed-calm--tiers' of the feed's
tier and returns that of its new tier."
  (let* ((group (elfeed-calm--tier-group nil))
         (id (elfeed-calm-group-feed-id group))
         (tier (funcall move (rassq (elfeed-meta (elfeed-db-get-feed id)
                                                 :elfeed-calm-tier)
                                    elfeed-calm--tiers))))
    (elfeed-calm-set-tier id (cdr tier))
    (message "%s: %s" (elfeed-calm-group-title group) (car tier))))

(defun elfeed-calm-promote-feed ()
  "Move the feed on this line one tier up, towards Favorites.
See `elfeed-calm-set-tier'."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--move-feed
   (lambda (tier)
     (or (cadr (memq tier (reverse elfeed-calm--tiers)))
         (user-error "Already in Favorites")))))

(defun elfeed-calm-demote-feed ()
  "Move the feed on this line one tier down, towards the Library.
The feed stays subscribed, with all its entries.  See
`elfeed-calm-set-tier'."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--move-feed
   (lambda (tier)
     (or (cadr (memq tier elfeed-calm--tiers))
         (user-error "Already in the Library")))))

(defun elfeed-calm-toggle-favorite ()
  "Put the feed on this line in Favorites, or in Regular if it is a Favorite.
See `elfeed-calm-set-tier'."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--move-feed
   (lambda (tier)
     (assoc (if (eq (cdr tier) 'favorites) "Regular" "Favorites")
            elfeed-calm--tiers))))

(defun elfeed-calm-move-to-library ()
  "Put the feed on this line in the Library.
The feed stays subscribed, with all its entries, in the directory and
its archive.  See `elfeed-calm-set-tier'."
  (interactive nil elfeed-calm-mode)
  (elfeed-calm--move-feed
   (lambda (_) (assoc "Library" elfeed-calm--tiers))))

;; Articles opened from the Reading Room or an archive

(define-minor-mode elfeed-calm-article-mode
  "Minor mode for an Elfeed article opened from the Reading Room or an archive.
It takes over Elfeed's article commands on whatever keys they are:
`elfeed-show-next' and `elfeed-show-prev', and the scrolling commands
that call them, walk the articles of that view instead of the search
buffer, and `quit-window' and `kill-current-buffer' return to it.

The article's reading position, the start of its window, is recorded
before every command in it, and when another article replaces it or
its buffer is killed; see `elfeed-calm-partial-mark'.

The article is drawn by `elfeed-calm--render', which adjusts shr's
rendering of its HTML for reading.

`elfeed-show-entry' turns the mode off by resetting the major mode, so
an article opened from elsewhere in the same buffer is unaffected."
  :interactive nil
  :keymap (define-keymap
            "r" #'elfeed-calm-restart
            "<remap> <elfeed-show-next>" #'elfeed-calm-article-next
            "<remap> <elfeed-show-prev>" #'elfeed-calm-article-previous
            "<remap> <elfeed-show-scroll-up-or-next>"
            #'elfeed-calm-article-scroll-up-or-next
            "<remap> <elfeed-show-scroll-down-or-prev>"
            #'elfeed-calm-article-scroll-down-or-previous
            "<remap> <quit-window>" #'elfeed-calm-article-quit
            "<remap> <kill-current-buffer>" #'elfeed-calm-article-kill)
  (when elfeed-calm-article-mode
    (setq-local elfeed-show-refresh-function #'elfeed-calm--render)
    (dolist (hook '(pre-command-hook change-major-mode-hook kill-buffer-hook))
      (add-hook hook #'elfeed-calm--record-position nil t))))

(defun elfeed-calm--render ()
  "Draw the article as Elfeed does, with shr's rendering adjusted for reading.
`elfeed-calm--inline-footnotes' runs before readable mode, which then
keeps the notes it moves into the article."
  (let ((shr-width (unless elfeed-calm-article-width shr-width))
        (shr-max-width (or elfeed-calm-article-width shr-max-width))
        (shr-discard-aria-hidden t)
        (shr-external-rendering-functions
         `((pre . elfeed-calm--tag-pre)
           (blockquote . elfeed-calm--tag-blockquote)
           (table . elfeed-calm--tag-table)
           (th . ,(lambda (dom) (shr-fontize-dom dom 'bold)))
           (math . elfeed-calm--tag-math)
           (elfeed-calm-footnote . elfeed-calm--tag-footnote)
           ,@shr-external-rendering-functions))
        (elfeed-transform-html-functions
         (cons #'elfeed-calm--inline-footnotes
               elfeed-transform-html-functions)))
    ;; shr fills to the selected window: make it the article's own,
    ;; not a preview's, if the article is displayed.
    (if-let* ((window (get-buffer-window nil t)))
        (with-selected-window window
          (funcall (default-value 'elfeed-show-refresh-function)))
      (funcall (default-value 'elfeed-show-refresh-function)))))

(defun elfeed-calm--tag-pre (dom)
  "Render the preformatted DOM in `elfeed-calm-code', indented as around it."
  (shr-ensure-newline)
  (let ((start (point)))
    (shr-tag-pre dom)
    (add-face-text-property start (point) 'elfeed-calm-code)
    (save-restriction
      (narrow-to-region start (point))
      (goto-char start)
      (while (not (eobp))
        (shr-indent)
        (forward-line 1)))))

(defun elfeed-calm--tag-blockquote (dom)
  "Render the quotation DOM beside a bar in `elfeed-calm-quote-bar'.
The bar takes the place of the quotation's first columns of
indentation, on every line, blank or not.  The quotation is filled
right away, so that the bar goes on each of its lines."
  (shr-ensure-paragraph)
  (let* ((start (point))
         (end (let ((shr-indentation
                     (+ shr-indentation (* 2 shr-table-separator-pixel-width))))
                (shr-generic dom)
                (shr-fill-lines start (point))
                (point-marker))))
    (save-restriction
      (narrow-to-region start (progn (skip-chars-backward "\n") (point)))
      (goto-char start)
      (while (not (eobp))
        (let* ((display (get-text-property (point) 'display))
               (space (eq (car-safe display) 'space))
               (width (if space
                          (car (plist-get (cdr display) :width))
                        (skip-chars-forward " ")
                        (current-column))))
          (delete-region (pos-bol) (if space (1+ (point)) (point)))
          (shr-indent)
          (insert (propertize "│" 'face 'elfeed-calm-quote-bar))
          (when (> width (if shr-use-fonts 0 (current-column)))
            (insert (if shr-use-fonts
                        (propertize " " 'display `(space :align-to (,width)))
                      (make-string (- width (current-column)) ?\s)))))
        (forward-line 1)))
    (goto-char end)
    (shr-ensure-paragraph)))

(defun elfeed-calm--tag-table (dom)
  "Render the table DOM as wide as the window, its columns aligned.
A table of the article, not one nested in a table's cell, may take
the window's width rather than the text's.  shr aligns a table's
columns as if it started at the window's edge, which breaks them once
`shr-indentation', a quotation or a list indents it."
  (let ((start (point))
        (indentation (if shr-use-fonts
                         shr-indentation
                       (* shr-indentation (frame-char-width))))
        (shr-internal-width (if (zerop shr-table-depth)
                                (- (shr--window-width) shr-indentation)
                              shr-internal-width)))
    (shr-tag-table dom)
    (while (setq start (text-property-not-all start (point) 'shr-table-indent
                                              nil))
      (put-text-property
       start (1+ start) 'display
       `(space :align-to (,(+ (car (nth 2 (get-text-property start 'display)))
                              indentation))))
      (cl-incf start))))

(defun elfeed-calm--tag-math (dom)
  "Render the MathML DOM as its TeX annotation, if it has one."
  (if-let* ((tex (seq-find (lambda (node)
                             (equal (dom-attr node 'encoding)
                                    "application/x-tex"))
                           (dom-by-tag dom 'annotation))))
      (let ((delimiter (if (equal (dom-attr dom 'display) "block") "$$" "$"))
            (start (point)))
        (when (equal delimiter "$$")
          (shr-ensure-newline))
        (shr-insert (concat delimiter (dom-texts tex) delimiter))
        (shr-add-font start (point) 'shr-code)
        (when (equal delimiter "$$")
          (insert "\n")))
    (shr-generic dom)))

(defun elfeed-calm--inline-footnotes (dom)
  "Move DOM's footnotes after the paragraphs that refer to them; return DOM.
A reference is a link whose URL ends in a fragment naming an element
of the article by its id or data-sanitized-id, as FreshRSS renames
it; the footnote is that element, or its parent if it is a link.  It
counts only if it links back to the reference or an element around
it, or if it is a list item referred to from a superscript.  The
footnote goes after the paragraph or heading of its first reference,
at the end of the list item holding it, or else after the block of the
body holding it, starting with the reference's text.  It loses its
links back: those to the reference or an element around it, and those
to no element that show no letter or digit.  The elements it leaves
holding nothing but rules and blanks go.  The references stay as their
text, no longer links."
  (let ((parents (make-hash-table :test #'eq))
        (ids (make-hash-table :test #'equal))
        (last (make-hash-table :test #'eq))
        (notes nil))                    ; (NOTE PLACE REFERENCE...), last first
    (cl-labels ((walk (node)
                  (when-let* ((id (or (dom-attr node 'id)
                                      (dom-attr node 'data-sanitized-id))))
                    (puthash id node ids))
                  (dolist (child (dom-non-text-children node))
                    (puthash child node parents)
                    (walk child)))
                (target (link)
                  (let ((href (dom-attr link 'href)))
                    (and href (string-match "#\\(.+\\)" href)
                         (gethash (match-string 1 href) ids))))
                (around (node)
                  (cl-loop for above = node then (gethash above parents)
                           while above collect above))
                (unlink (node)
                  (let ((parent (gethash node parents)))
                    (setcdr (cdr parent) (delq node (dom-children parent)))
                    parent)))
      (walk dom)
      (dolist (link (dom-by-tag dom 'a))
        (let* ((target (target link))
               (note (if (eq (dom-tag target) 'a)
                         (gethash target parents)
                       target))
               (around (around link))
               (known (assq note notes)))
          (cond
           ((or (not note) (memq note around)
                (cl-some (lambda (known) (memq (car known) around)) notes)))
           (known (nconc known (list link)))
           ((or (cl-some (lambda (back) (memq (target back) around))
                         (dom-by-tag note 'a))
                (and (eq (dom-tag note) 'li) (assq 'sup around)))
            (when-let* ((place (cl-find-if
                                (lambda (node)
                                  (or (memq (dom-tag node)
                                            '(p li h1 h2 h3 h4 h5 h6))
                                      (eq (dom-tag (gethash node parents))
                                          'body)))
                                around)))
              (push (list note place link) notes))))))
      (pcase-dolist (`(,note ,place . ,references) (nreverse notes))
        (dolist (back (dom-by-tag note 'a))
          (when (if-let* ((target (target back)))
                    (cl-some (lambda (reference)
                               (memq target (around reference)))
                             references)
                  (and (string-search "#" (or (dom-attr back 'href) ""))
                       (not (string-match-p "[[:alnum:]]"
                                            (dom-texts back "")))))
            (unlink back)))
        (let ((marker (dom-texts (car references) ""))
              (start note)
              (emptied (unlink note)))
          (dolist (reference references)
            (setcar (cdr reference) nil))
          (while (let ((first (cl-find-if-not
                               (lambda (child)
                                 (and (stringp child) (string-blank-p child)))
                               (dom-children start))))
                   (and (memq (car-safe first) '(p div)) (setq start first))))
          (setcdr (cdr start) (cons (concat marker " ") (dom-children start)))
          (setcar note 'elfeed-calm-footnote)
          (while (cl-every (lambda (child)
                             (if (stringp child)
                                 (string-blank-p child)
                               (eq (dom-tag child) 'hr)))
                           (dom-children emptied))
            (setq emptied (unlink emptied)))
          (if (eq (dom-tag place) 'li)
              (dom-append-child place note)
            (let ((tail (memq (gethash place last place)
                              (dom-children (gethash place parents)))))
              (setcdr tail (cons note (cdr tail)))
              (puthash place note last))))))
    dom))

(defun elfeed-calm--tag-footnote (dom)
  "Render the footnote DOM indented, in `elfeed-calm-footnote'."
  (shr-ensure-paragraph)
  (let ((shr-indentation (+ shr-indentation
                            (* 2 shr-table-separator-pixel-width))))
    (shr-fontize-dom dom 'elfeed-calm-footnote))
  (shr-ensure-paragraph))

(defun elfeed-calm--set-position (entry position)
  "Make POSITION ENTRY's reading position, or forget it if POSITION is nil.
When ENTRY gains or loses a position, show or remove its partial mark
in every view; see `elfeed-calm--sync'."
  (let ((old (elfeed-meta entry :elfeed-calm-position)))
    (unless (eql old position)
      (setf (elfeed-meta entry :elfeed-calm-position) position)
      (unless (and old position)
        (elfeed-calm--sync)))))

(defun elfeed-calm--record-position ()
  "Remember where the window showing this article starts, if it does.
At the article's beginning, or with its end in the window, forget the
position instead.  Only for an article in `elfeed-calm-article-mode':
`kill-buffer-hook' outlives the mode in Elfeed's reused buffer."
  (when-let* ((elfeed-calm-article-mode)
              (window (get-buffer-window)))
    (let ((start (window-start window))
          (height (window-body-height window t)))
      (elfeed-calm--set-position
       elfeed-show-entry
       (unless (or (= start (point-min))
                   (<= (cdr (window-text-pixel-size
                             window start (point-max) nil (1+ height)))
                       height))
         start)))))

(defun elfeed-calm--show (entry room window &optional switch restart)
  "Show ENTRY with `elfeed-show-entry', displaying it with SWITCH.
SWITCH defaults to `elfeed-show-entry-switch'.  The article walks the
Reading Room or archive ROOM and returns to WINDOW; see
`elfeed-calm-article-mode'.  If ENTRY has a reading position, its
window starts on the screen line there, with point on it, unless
RESTART is non-nil, which forgets the position instead."
  (let* ((switch (or switch elfeed-show-entry-switch))
         article
         (elfeed-show-entry-switch
          (lambda (buffer)
            (with-current-buffer buffer
              (elfeed-calm-article-mode)
              (setq elfeed-calm--room room
                    elfeed-calm--window window))
            (setq article buffer)
            (funcall switch buffer))))
    (elfeed-show-entry entry)
    ;; Only now: replacing ENTRY shown already records its position.
    (if restart
        (elfeed-calm--set-position entry nil)
      (when-let* ((position (elfeed-meta entry :elfeed-calm-position))
                  (article-window (get-buffer-window article)))
        (with-selected-window article-window
          (goto-char position)
          (vertical-motion 0)
          (set-window-start nil (point)))))))

(defun elfeed-calm-restart ()
  "Read the article from its beginning, forgetting its reading position.
In an article opened from a view, go to its beginning.  On an
article's line in a view, open it at its beginning and mark it read,
as \\[elfeed-calm-open] does."
  (interactive nil elfeed-calm-mode elfeed-calm-article-mode)
  (if elfeed-calm-article-mode
      (progn
        (goto-char (point-min))
        (set-window-start nil (point-min))
        (elfeed-calm--set-position elfeed-show-entry nil))
    (let ((entry (elfeed-calm--entry)))
      (elfeed-untag entry 'unread)
      (elfeed-calm--show entry (current-buffer) (selected-window) nil t))))

(defun elfeed-calm--entry-line (entry)
  "Return the start of ENTRY's line, or else of its feed's heading.
ENTRY has no line while its feed is folded, or once a redraw no longer
lists it among its feed's latest articles or its archive's articles.
Return nil if neither is in the current buffer."
  (or (elfeed-calm--find 'elfeed-calm-entry-id (elfeed-entry-id entry))
      (elfeed-calm--find 'elfeed-calm-feed-id (elfeed-entry-feed-id entry))))

(defun elfeed-calm--article-step (direction)
  "Open the view's article after the shown one and mark it read.
The view is the Reading Room or archive the article was opened from.
With DIRECTION -1 instead of 1, open the one before it.  If the shown
article has no line, because its feed is folded or it is no longer
listed, go on from its feed's heading, or in an archive from the
view's point.  The view's point follows."
  (let ((entry elfeed-show-entry)
        (room elfeed-calm--room)
        (window elfeed-calm--window))
    (with-current-buffer room
      (let ((pos (save-excursion
                   (goto-char (or (elfeed-calm--entry-line entry) (point)))
                   (elfeed-calm--goto 'elfeed-calm-entry-id direction
                                      "article"))))
        (goto-char pos)
        (dolist (room-window (get-buffer-window-list nil nil t))
          (set-window-point room-window pos))
        (setq entry (elfeed-calm--entry))))
    (funcall elfeed-show-entry-delete)
    (elfeed-untag entry 'unread)
    (elfeed-calm--show entry room window)))

(defun elfeed-calm-article-next ()
  "Open the view's next article, across feeds or months, and mark it read."
  (interactive nil elfeed-calm-article-mode)
  (elfeed-calm--article-step 1))

(defun elfeed-calm-article-previous ()
  "Open the view's previous article, across feeds or months; mark it read."
  (interactive nil elfeed-calm-article-mode)
  (elfeed-calm--article-step -1))

(defun elfeed-calm-article-scroll-up-or-next ()
  "Scroll the article up, or at its end open the view's next one."
  (interactive nil elfeed-calm-article-mode)
  (condition-case nil
      (scroll-up-command)
    (error (elfeed-calm-article-next))))

(defun elfeed-calm-article-scroll-down-or-previous ()
  "Scroll the article down, or at its start open the previous one at its end."
  (interactive nil elfeed-calm-article-mode)
  (condition-case nil
      (scroll-down-command)
    (error (elfeed-calm-article-previous)
           (goto-char (point-max)))))

(defun elfeed-calm--return (find &optional kill)
  "Quit this buffer with `quit-window' and return to the view it came from.
Select the window it was opened from, show the view there and move to
the line that FIND, called there, returns the start of, unless point
is on that line already or FIND returns nil.  Without the view, just
quit.  With KILL non-nil, kill this buffer."
  (let ((room elfeed-calm--room)
        (window elfeed-calm--window))
    (quit-window kill)
    (when (buffer-live-p room)
      (when (window-live-p window)
        (select-window window))
      (switch-to-buffer room nil t)
      (let ((pos (funcall find)))
        (when (and pos (/= pos (pos-bol)))
          (goto-char pos))))))

(defun elfeed-calm-article-quit (&optional kill)
  "Quit the article with `quit-window' and return to its view.
Select the window the article was opened from, show the Reading Room
or archive there and move to the line of this article, or to its
feed's heading if it has no line, unless point is on that line
already.  With prefix argument KILL, kill the article's buffer."
  (interactive "P" elfeed-calm-article-mode)
  (let ((entry elfeed-show-entry))
    (elfeed-calm--return (lambda () (elfeed-calm--entry-line entry)) kill)))

(defun elfeed-calm-article-kill ()
  "Kill the article's buffer and return to its view."
  (interactive nil elfeed-calm-article-mode)
  (elfeed-calm-article-quit t))

;; Archive commands

(defun elfeed-calm-archive-quit ()
  "Quit the archive and return to the view it came from.
Select the window it was opened from, show that view there and move
to the feed's heading or line, on the screen row it was on.  Without
the view, just quit."
  (interactive nil elfeed-calm-archive-mode)
  (let ((id (elfeed-calm-group-feed-id elfeed-calm--feed))
        (row elfeed-calm--heading-row)
        (room elfeed-calm--room))
    (elfeed-calm--return
     (lambda () (elfeed-calm--find 'elfeed-calm-feed-id id)))
    (when (eq (current-buffer) room)
      (elfeed-calm--scroll row))))

(defun elfeed-calm-archive-search (filter)
  "Show only the archive's articles that match the Elfeed search FILTER.
Search the feed's whole local history, as of now, and show the first
page of matches with point at the top of every window showing the
archive.  An empty FILTER shows every article again.  Interactively,
read FILTER in the minibuffer, starting from the current one.  The
Elfeed search buffer and its filter stay as they are."
  (interactive
   (list (read-string "Filter: " (unless (equal elfeed-calm--filter "")
                                   (concat elfeed-calm--filter " "))
                      'elfeed-search-filter-history))
   elfeed-calm-archive-mode)
  (setq elfeed-calm--filter (string-trim filter)
        elfeed-calm--shown 0)
  ;; Emptied, the buffer leaves `elfeed-calm--redraw' no line to find.
  (let ((inhibit-read-only t))
    (erase-buffer))
  (elfeed-calm--redraw))

(defun elfeed-calm-toggle-filtered ()
  "Fold or unfold the archive's Filtered section, wherever point is.
This is not a refresh: the section shows the articles read when the
archive was last drawn, and the rest of the archive stays as it is.
Point stays on its line, on its screen row, unless folding hides it,
which moves point to the section's heading.  The section stays as it
is across redraws, and is folded when the archive opens."
  (interactive nil elfeed-calm-archive-mode)
  (unless elfeed-calm--filtered
    (user-error "No filtered articles"))
  (let* ((start (elfeed-calm--find 'elfeed-calm-month 'filtered))
         (end (save-excursion
                (goto-char start)
                (forward-line 1)
                (while (get-text-property (point) 'elfeed-calm-entry-id)
                  (forward-line 1))
                (point)))
         (inhibit-read-only t))
    (when (<= start (point) (1- end))
      (goto-char start))
    (let ((row (elfeed-calm--row (pos-bol))))
      (setq elfeed-calm--unfolded (not elfeed-calm--unfolded))
      ;; Inserted before the old one goes, the section leaves point past it.
      (save-excursion
        (goto-char start)
        (elfeed-calm--insert-filtered)
        (delete-region (point) (+ (point) (- end start))))
      (elfeed-calm--scroll row))))

(defun elfeed-calm--read-rule (prompt initial &optional removable)
  "Read a rule of `elfeed-calm-rules' in the minibuffer as Lisp; return it.
PROMPT is the prompt and INITIAL the text the input starts from.  If
REMOVABLE is non-nil, empty input returns nil.  Signal a `user-error'
for any other input that is not a rule the option's type accepts."
  (let ((input (read-string prompt initial)))
    (unless (and removable (string-blank-p input))
      ;; Unreadable input gives nil, which the type refuses.
      (let ((rule (ignore-errors (car (read-from-string input)))))
        (unless (widget-apply (widget-convert
                               (get 'elfeed-calm-rules 'custom-type))
                              :match `(("" ,rule)))
          (user-error "Not a rule: %s" input))
        rule))))

(defun elfeed-calm-edit-rule ()
  "Edit or remove the rule that excludes the article on this line.
Read the rule in the minibuffer as a Lisp expression, starting from
the rule as it is.  The new rule takes the old one's place in the
feed's rules in `elfeed-calm-rules'; empty input removes it, and the
feed too once it has no rules.  Refuse a value the option's type does
not accept.  Set and save the option with `customize-save-variable',
in `custom-file', then redraw the archive as
\\<elfeed-calm-mode-map>\\[revert-buffer] does.  The Reading Room or directory
follows at its next redraw."
  (interactive nil elfeed-calm-archive-mode)
  (let* ((old (cadr (or (assq (elfeed-calm--entry) elfeed-calm--filtered)
                        (user-error "No rule excludes this article"))))
         (new (elfeed-calm--read-rule "Rule (empty input removes it): "
                                      (prin1-to-string old) t))
         (feed-id (elfeed-calm-group-feed-id elfeed-calm--feed))
         (rules (alist-get feed-id elfeed-calm-rules nil nil #'equal))
         ;; `copy-alist' copies the cells `setf' changes.
         (value (copy-alist elfeed-calm-rules)))
    (setf (alist-get feed-id value nil t #'equal)
          (if new
              (cl-substitute new old rules :test #'equal :count 1)
            (cl-remove old rules :test #'equal :count 1)))
    (customize-save-variable 'elfeed-calm-rules value)
    (elfeed-calm--redraw)))

(defun elfeed-calm-exclude ()
  "Add a rule excluding the article on this line to its feed's rules.
First choose with completion among rules that exclude the article:
its title, each of its tags but `unread', each of its authors and its
link, as regexps matching them whole, and one word more or fewer than
its content has.  The title's rule, or else the first, is the default.
Then edit the rule chosen in the minibuffer as a Lisp expression;
input that is not a rule is refused.

Before anything changes, the buffer *elfeed-calm-preview* shows in
another window the feed's stored articles that the rule matches, on
its own, and asks whether to add it.  If so, add it at the end of the
feed's rules in `elfeed-calm-rules', set and save the option with
`customize-save-variable', in `custom-file', and redraw this view as
\\<elfeed-calm-mode-map>\\[revert-buffer] does.  Whatever the answer, the preview's
buffer is killed and the windows are as they were.  No entry is
deleted, tagged or untagged."
  (interactive nil elfeed-calm-mode)
  (let* ((entry (elfeed-calm--entry))
         (feed-id (elfeed-entry-feed-id entry))
         (title (or (elfeed-meta entry :title) (elfeed-entry-title entry)))
         (words (elfeed-calm--words entry))
         (whole (lambda (string) (concat "^" (regexp-quote string) "$")))
         (candidates
          (mapcar #'prin1-to-string
                  `(,@(unless (member title '(nil ""))
                        `((title . ,(funcall whole title))))
                    ,@(cl-loop for tag in (elfeed-entry-tags entry)
                               unless (eq tag 'unread) collect (cons 'tag tag))
                    ,@(cl-loop for author in (elfeed-meta entry :authors)
                               for name = (plist-get author :name)
                               when name
                               collect (cons 'author (funcall whole name)))
                    ,@(when-let* ((link (elfeed-entry-link entry)))
                        `((url . ,(funcall whole link))))
                    (shorter-than . ,(1+ words))
                    ,@(when (> words 0)
                        `((longer-than . ,(1- words)))))))
         (rule (elfeed-calm--read-rule
                "Rule: "
                (completing-read (format-prompt "Rule to add" (car candidates))
                                 candidates nil t nil nil (car candidates))))
         (group (or elfeed-calm--feed (elfeed-calm--line-group)))
         (matches (cl-loop for entry in (elfeed-feed-entries feed-id)
                           for match = (elfeed-calm--exclusion entry (list rule))
                           when match collect (cons entry match)))
         (preview (get-buffer-create "*elfeed-calm-preview*")))
    (when (unwind-protect
              (progn
                (with-current-buffer preview
                  (setq elfeed-calm--filtered matches
                        elfeed-calm--unfolded t)
                  (insert (propertize (elfeed-calm-group-title group)
                                      'face 'elfeed-calm-title)
                          "\nRule: " (prin1-to-string rule) "\n\n")
                  (elfeed-calm--insert-filtered)
                  (goto-char (point-min)))
                (save-window-excursion
                  (display-buffer preview '(nil (inhibit-same-window . t)))
                  (y-or-n-p "Add this rule? ")))
            (kill-buffer preview))
      (let ((value (copy-alist elfeed-calm-rules)))
        (cl-callf append (alist-get feed-id value nil nil #'equal) (list rule))
        (customize-save-variable 'elfeed-calm-rules value))
      (elfeed-calm--redraw))))

;; The directory

;;;###autoload
(defun elfeed-calm-directory ()
  "Open the directory, which lists every subscribed feed in tiers by title.
Quitting it with `elfeed-calm-directory-quit' returns to the buffer
and window it was opened from.  If it is open already, redraw it from
the database as \\<elfeed-calm-mode-map>\\[revert-buffer] does."
  (interactive)
  (let ((from (current-buffer))
        (window (selected-window)))
    (elfeed-calm--switch "*elfeed-calm-directory*" #'elfeed-calm-directory-mode)
    (unless (eq from (current-buffer))
      (setq elfeed-calm--room from
            elfeed-calm--window window))))

(defun elfeed-calm-directory-quit ()
  "Quit the directory and return to the buffer it was opened from.
Select the window it was opened from and show that buffer there, with
its point where it was.  Without the buffer, just quit."
  (interactive nil elfeed-calm-directory-mode)
  (elfeed-calm--return #'ignore))

(defun elfeed-calm--switch (name mode)
  "Show the buffer NAME in the selected window in MODE, and redraw it."
  (switch-to-buffer name)
  (unless (eq major-mode mode)
    (funcall mode))
  (elfeed-calm--redraw))

;;;###autoload
(defun elfeed-calm ()
  "Open the Reading Room, which lists subscribed Elfeed feeds by recency.
If it is open already, redraw it from the database as
\\<elfeed-calm-mode-map>\\[revert-buffer] does."
  (interactive)
  (elfeed-calm--switch "*elfeed-calm*" #'elfeed-calm-mode))

;;;###autoload
(defun elfeed-calm-favorites ()
  "Open Favorites, the Reading Room narrowed to the feeds in that tier.
It has a buffer of its own, with its own point and folds.  If it is
open already, redraw it from the database as
\\<elfeed-calm-mode-map>\\[revert-buffer] does."
  (interactive)
  (elfeed-calm--switch "*elfeed-calm-favorites*" #'elfeed-calm-favorites-mode))

;;;###autoload
(defun elfeed-calm-saved ()
  "Open Saved, which lists every stored article tagged `saved' by feed.
It lists them whatever the feed's tier and rules, and for feeds no
longer subscribed too.  If it is open already, redraw it from the
database as \\<elfeed-calm-mode-map>\\[revert-buffer] does."
  (interactive)
  (elfeed-calm--switch "*elfeed-calm-saved*" #'elfeed-calm-saved-mode))

(provide 'elfeed-calm)
;;; elfeed-calm.el ends here
