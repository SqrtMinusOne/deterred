;;; deterred-org-clock-indicators.el --- Org Clock indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Clock totals add recorded task durations, including overlaps.  The
;; interval presence indicator instead unions overlaps before testing
;; one minute of activity per date.  Calendar averages include rest days.
;; All calendar boundaries use the Emacs-local timezone.

;;; Code:

(require 'deterred-indicator-data)
(require 'deterred-dashboard-org-clock)

(defun deterred-org-clock-indicators--records (start end categories files headlines)
  "Return clipped clocks matching START, END, CATEGORIES, FILES and HEADLINES.

START and END are optional inclusive Unix timestamps.  Empty filter
lists select all values.  Each row contains:
- START and END: Unix seconds, with exclusive END;
- CATEGORY: category name, or Uncategorized;
- HEADLINE: title followed by the stored unique headline ID."
  (when (and start end (> start end))
    (user-error "Start date is after end date"))
  (let* ((where (deterred-indicator-data--where
                 nil nil "c.start_timestamp"
                 (list (cons "coalesce(nullif(h.category, ''), 'Uncategorized')" categories)
                       (cons "h.file_path" files) (cons "h.id" headlines))))
         (rows (sqlite-select
                (deterred-db--init)
                (concat
                 "SELECT c.start_timestamp, c.end_timestamp,
                         coalesce(nullif(h.category, ''), 'Uncategorized'),
                         h.title || ' [' || h.id || ']'
                  FROM org_clock_item c JOIN org_headline h ON h.id = c.headline_id
                  WHERE c.end_timestamp > c.start_timestamp"
                 (when start " AND c.end_timestamp > ?")
                 (when end " AND c.start_timestamp <= ?") (car where))
                (append (when start (list start)) (when end (list end)) (cdr where)))))
    (mapcar (lambda (row)
              (setcar row (max (car row) (or start (car row))))
              (setcar (cdr row) (min (cadr row) (if end (1+ end) (cadr row))))
              row)
            rows)))

(defun deterred-org-clock-indicators--hours (rows)
  "Return the total booked hours in clipped clock ROWS."
  (/ (cl-loop for row in rows sum (- (cadr row) (car row))) 3600.0))

(defun deterred-org-clock-indicators--dates (rows)
  "Return clock endpoint timestamps for inferring calendar bounds from ROWS."
  (cl-loop for row in rows append (list (car row) (1- (cadr row)))))

(defun deterred-org-clock-indicators--weekend-rows (rows start end)
  "Return (DATE PERCENT) for weekend dates covered by START, END and clock ROWS.
An individual date is free (100) when its summed booked time is strictly
below the dashboard's threshold, including weekend dates without clocks."
  (let ((range (deterred-indicator-data--range
                start end (mapcar #'deterred-indicator-data--day
                                  (deterred-org-clock-indicators--dates rows))))
        (totals (deterred-indicator-data--daily-span-seconds rows)))
    (when range
      (cl-loop for day from (car range) below (cdr range) by 86400
               when (memq (nth 6 (decode-time day t)) '(0 6))
               collect (list (format-time-string "%F" day t)
                             (if (< (gethash day totals 0)
                                    deterred-dashboard-org-clock-free-weekend-threshold-seconds)
                                 100 0))))))

(defun deterred-org-clock-indicators--free-weekends (rows start end)
  "Return the percentage of free weekend days in clipped clock ROWS."
  (let ((weekends (deterred-org-clock-indicators--weekend-rows rows start end)))
    (deterred-indicator-data--bar
     (when weekends (/ (cl-loop for row in weekends sum (cadr row))
                       (float (length weekends)))) 100)))

(defun deterred-org-clock-indicators--daily-hours (start end categories files headlines)
  "Return summed booked hours for each day in the filtered clock range."
  (deterred-indicator-data--daily-span-hours
   (deterred-org-clock-indicators--records start end categories files headlines)))

(defun deterred-org-clock-indicators--daily-longest (start end categories files headlines)
  "Return the longest single clock portion on each selected day, in hours."
  (deterred-indicator-data--daily-span-hours
   (deterred-org-clock-indicators--records start end categories files headlines) t))

(defun deterred-org-clock-indicators--daily-weekends (start end categories files headlines)
  "Return 100 or 0 for weekend days and leave weekdays unmeasured."
  (deterred-indicator-data--daily-rows
   (deterred-org-clock-indicators--weekend-rows
    (deterred-org-clock-indicators--records start end categories files headlines) start end)
   nil "%"))

(defmacro deterred-org-clock-indicators--define
    (name title body &optional top interval-dependent daily &rest daily-options)
  "Define clock indicator NAME with TITLE and BODY.
TOP adds a category-limit selector.  INTERVAL-DEPENDENT requests reevaluation.
DAILY optionally names the range evaluator.  DAILY-OPTIONS supplies extra
daily keywords for `deterred-indicator-define'."
  (declare (indent 2))
  `(deterred-indicator-define ,name
     :title ,title :group "Org Clock" :interval-dependent ,interval-dependent
     ,@(when daily `(:daily ,daily))
     ,@daily-options
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key org-clock-categories :name "Clock categories"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT coalesce(nullif(category, ''), 'Uncategorized')
                        FROM org_headline ORDER BY 1")))
      (deterred-indicator-param-completing-read-multiple
       :key org-clock-files :name "Clock files"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT file_path FROM org_headline ORDER BY file_path")))
      (deterred-indicator-param-completing-read-multiple
       :key org-clock-headlines :name "Clock headlines"
       :options (eval (deterred-indicator-data--options
                       "SELECT title || ' [' || file_path || ' · ' || id || ']', id
                        FROM org_headline ORDER BY title, file_path, id")))
      ,@(when top '((deterred-indicator-param-number :key org-clock-top :name "Top N clocks"))))
     ,@(when body
         `(:body (let ((rows (deterred-org-clock-indicators--records
                             start-date end-date org-clock-categories org-clock-files org-clock-headlines)))
                   ,body)))))

(deterred-org-clock-indicators--define org-clock-hours "Clocked time (hours)"
  (deterred-indicator-data--bar (deterred-org-clock-indicators--hours rows))
  nil nil deterred-org-clock-indicators--daily-hours
  :daily-thresholds (0.5 2 4 8))

(deterred-org-clock-indicators--define org-clock-daily-hours "Average daily clocked time (hours)"
  (let ((days (deterred-indicator-data--days
               start-date end-date (deterred-org-clock-indicators--dates rows))))
    (deterred-indicator-data--bar
     (when (and days (> days 0)) (/ (deterred-org-clock-indicators--hours rows) days)))))

(deterred-org-clock-indicators--define org-clock-categories "Clocked time by category"
  (deterred-indicator-data--stack
   (mapcar (lambda (row) (list (nth 2 row) (- (cadr row) (car row)))) rows)
   org-clock-top 3600.0) t)

(deterred-org-clock-indicators--define org-clock-headlines "Clocked time by headline"
  (deterred-indicator-data--stack
   (mapcar (lambda (row) (list (nth 3 row) (- (cadr row) (car row)))) rows)
   org-clock-top 3600.0) t)

(deterred-org-clock-indicators--define org-clock-profile "Clocked activity per interval"
  (deterred-indicator-data--occupancy
   (mapcar (lambda (row) (list (car row) (cadr row))) rows) start-date end-date 60)
  nil t)

(deterred-org-clock-indicators--define org-clock-free-weekends "Free weekend days (%)"
  (deterred-org-clock-indicators--free-weekends rows start-date end-date)
  nil nil deterred-org-clock-indicators--daily-weekends)

(deterred-org-clock-indicators--define org-clock-longest "Longest clock (hours)"
  nil nil nil deterred-org-clock-indicators--daily-longest)

(provide 'deterred-org-clock-indicators)
;;; deterred-org-clock-indicators.el ends here
