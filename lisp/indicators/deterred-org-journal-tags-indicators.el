;;; deterred-org-journal-tags-indicators.el --- Journal indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Match any selected tag without duplicating records.  Size is the stored
;; Org character span, including markup.  Hour-of-day counts retain the
;; dashboard's historical location offsets.
;; Weekly entry rates include inactive dates in the selected or inferred range.

;;; Code:

(require 'deterred-indicator-data)
(require 'deterred-locations)

(defun deterred-org-journal-tags-indicators--records (start end tags &optional daily-aggregate)
  "Return (TIMESTAMP SIZE) rows matching START, END and any of TAGS.

START and END are optional inclusive Unix timestamps.  Empty TAGS
selects all journal records, including records without tags.  With the
internal SQL expression DAILY-AGGREGATE, return (DATE VALUE) rows."
  (let ((where (deterred-indicator-data--where start end "r.timestamp" nil)))
    (sqlite-select
     (deterred-db--init)
     (concat
      "SELECT " (if daily-aggregate
                    (concat "date(r.timestamp, 'unixepoch', 'localtime'), " daily-aggregate)
                  "r.timestamp, r.size")
      " FROM org_journal_record r WHERE 1 = 1"
      (car where)
      (when tags
        (concat " AND EXISTS (SELECT 1 FROM org_journal_record_tag rt
                 JOIN org_journal_tag t ON t.id = rt.tag_id
                 WHERE rt.record_id = r.id"
                (deterred-indicator-data--in "t.name" tags) ")"))
      (when daily-aggregate " GROUP BY 1"))
     (append (cdr where) tags))))

(defun deterred-org-journal-tags-indicators--daily-entries (start end tags)
  "Count entries matching TAGS per day between START and END."
  (deterred-indicator-data--daily-rows
   (deterred-org-journal-tags-indicators--records start end tags "count(*)") 0 "entries"))

(defun deterred-org-journal-tags-indicators--daily-size (start end tags)
  "Sum the sizes of entries matching TAGS per day between START and END."
  (deterred-indicator-data--daily-rows
   (deterred-org-journal-tags-indicators--records start end tags "sum(r.size)") 0 "characters"))

(defun deterred-org-journal-tags-indicators--daily-mean (start end tags)
  "Average the sizes of entries matching TAGS per day between START and END."
  (deterred-indicator-data--daily-rows
   (deterred-org-journal-tags-indicators--records start end tags "avg(r.size)") nil "characters"))

(defun deterred-org-journal-tags-indicators--profile (rows)
  "Return a timeline of journal ROWS using historical clock offsets.

ROWS contains (TIMESTAMP SIZE) pairs.  Return a `timeline' result with
one-second count buckets and `:aggregate' `sum'.  Missing location
history signals the same error as the journal dashboard."
  (let ((db (deterred-db--init)))
    (deterred-indicator-data--event-timeline
     (mapcar (lambda (row)
               (list (car row) (deterred-locations-offset-at (car row) nil db)))
             rows)
     nil nil)))

(defmacro deterred-org-journal-tags-indicators--define (name title description body &optional daily)
  "Define NAME with TITLE, DESCRIPTION, BODY and optional DAILY evaluator."
  (declare (indent 3))
  `(deterred-indicator-define ,name
     :title ,title :description ,description :group "Org Journal Tags" :daily ,daily
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key org-journal-tags :name "Journal tags"
       :options (eval (deterred-indicator-data--options
                      "SELECT DISTINCT name FROM org_journal_tag ORDER BY name"))))
     :body (let ((rows (deterred-org-journal-tags-indicators--records
                       start-date end-date org-journal-tags))) ,body)))

(deterred-org-journal-tags-indicators--define org-journal-entries "Journal entries"
    "Counts each stored entry once if it matches any selected tag. With no
tag filter, includes untagged entries. Daily returns zero on dates without
matching entries."
  (deterred-indicator-data--bar (length rows))
  deterred-org-journal-tags-indicators--daily-entries)

(deterred-org-journal-tags-indicators--define org-journal-weekly-entries "Average weekly entries"
    "Multiplies the number of matching entries by seven and divides by all
calendar days in the range, including days without entries. Each entry
counts once even if several tags match."
  (deterred-indicator-data--average (length rows) start-date end-date (mapcar #'car rows) 7))

(deterred-org-journal-tags-indicators--define org-journal-characters "Journal text size (characters)"
    "Sums the stored character lengths of matching entries, including Org
markup. Each entry contributes once even if several tags match. Days
without matching entries contribute zero."
  (deterred-indicator-data--bar (apply #'+ (mapcar #'cadr rows)))
  deterred-org-journal-tags-indicators--daily-size)

(deterred-org-journal-tags-indicators--define org-journal-average-size "Average entry size (characters)"
    "Divides the total character count, including Org markup, by the number
of matching entries. Daily averages entries separately for each date.
A period or day without matching entries has no average."
  (deterred-indicator-data--bar
   (when rows (/ (float (apply #'+ (mapcar #'cadr rows))) (length rows))))
  deterred-org-journal-tags-indicators--daily-mean)

(deterred-org-journal-tags-indicators--define org-journal-profile "Entries per interval"
    "Counts matching entries by local time of day using the historical
location offset at each entry's timestamp. Empty intervals represent zero
entries. Missing location history can prevent the calculation."
  (deterred-org-journal-tags-indicators--profile rows))

(provide 'deterred-org-journal-tags-indicators)
;;; deterred-org-journal-tags-indicators.el ends here
