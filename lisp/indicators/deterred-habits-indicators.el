;;; deterred-habits-indicators.el --- Habit indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Completion events describe recorded transitions to done, not scheduled
;; adherence.  A completion day needs any one selected habit; repeated
;; completions on that date count once in the day-share indicator.

;;; Code:

(require 'deterred-indicator-data)

(defun deterred-habits-indicators--records (start end habits &optional daily)
  "Return (HABIT TIMESTAMP) rows matching START, END and HABITS.

START and END are optional inclusive Unix timestamps.  An empty
HABITS selection includes every habit.  With DAILY, return completion
counts per local date instead."
  (let ((where (deterred-indicator-data--where
                start end "timestamp" (list (cons "habit" habits)))))
    (sqlite-select (deterred-db--init)
                   (concat "SELECT "
                           (if daily "date(timestamp, 'unixepoch', 'localtime'), count(*)"
                             "habit, timestamp")
                           " FROM habit_record WHERE 1 = 1" (car where)
                           (when daily " GROUP BY 1"))
                   (cdr where))))

(defun deterred-habits-indicators--daily-count (start end habits)
  "Count completions of HABITS on each day between START and END."
  (deterred-indicator-data--daily-rows
   (deterred-habits-indicators--records start end habits t) 0 "completions"))

(defun deterred-habits-indicators--daily-share (start end habits)
  "Return 100 for each day between START and END with any selected HABITS."
  (deterred-indicator-data--daily-rows
   (mapcar (lambda (row) (list (car row) 100))
           (deterred-habits-indicators--records start end habits t))
   0 "%"))

(defun deterred-habits-indicators--day-share (rows start end)
  "Return the percentage of calendar dates with completions in ROWS.

ROWS contains (HABIT TIMESTAMP) pairs.  START and END are optional
date-widget timestamps; infer missing bounds from ROWS.  Return a
bar with maximum 100, or an object containing nil without a range."
  (let* ((timestamps (mapcar #'cadr rows))
         (days (deterred-indicator-data--days start end timestamps))
         (completed (length (delete-dups
                             (mapcar #'deterred-indicator-data--day timestamps)))))
    (deterred-indicator-data--bar
     (when (and days (> days 0)) (* 100.0 (/ completed (float days)))) 100)))

(defmacro deterred-habits-indicators--define (name title body &optional top daily daily-title)
  "Define habit indicator NAME with TITLE and BODY.
TOP enables its limit selector.  DAILY and DAILY-TITLE configure a calendar."
  (declare (indent 2))
  `(deterred-indicator-define ,name
     :title ,title :group "Org Habit" :daily ,daily :daily-title ,daily-title
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key habits-names :name "Habits"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT habit FROM habit_record ORDER BY habit")))
      ,@(when top '((deterred-indicator-param-number :key habits-top :name "Top N habits"))))
     :body ,body))

(deterred-habits-indicators--define habits-completions "Habit completions"
  (deterred-indicator-data--bar
   (length (deterred-habits-indicators--records start-date end-date habits-names)))
  nil deterred-habits-indicators--daily-count)

(deterred-habits-indicators--define habits-by-habit "Completions by habit"
  (deterred-indicator-data--stack
   (mapcar (lambda (row) (list (car row) 1))
           (deterred-habits-indicators--records start-date end-date habits-names))
   habits-top) t)

(deterred-habits-indicators--define habits-day-share "Completion-day share (%)"
  (deterred-habits-indicators--day-share
   (deterred-habits-indicators--records start-date end-date habits-names)
   start-date end-date)
  nil deterred-habits-indicators--daily-share "Any selected habit completed (%)")

(deterred-habits-indicators--define habits-profile "Completions per interval"
  (deterred-indicator-data--event-timeline
   (mapcar #'cadr (deterred-habits-indicators--records start-date end-date habits-names))
   nil nil))

(provide 'deterred-habits-indicators)
;;; deterred-habits-indicators.el ends here
