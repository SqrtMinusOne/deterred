;;; deterred-org-clock-indicators.el --- Org Clock indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Clock totals add recorded task durations, including overlaps.  The
;; interval presence indicator instead unions overlaps before testing
;; one minute of activity per date.  Average daily hours include rest days.
;; Schedule averages use only days with matching clocks.  All calendar
;; boundaries use the Emacs-local timezone.

;;; Code:

(require 'deterred-indicator-data)
(require 'deterred-dashboard-org-clock)

(defcustom deterred-org-clock-late-hours-start "22:00"
  "Local start of the late-hours window in 24-hour HH:MM format.
If later than the end, the window crosses midnight.  Equal bounds
give an empty window."
  :type 'string
  :group 'deterred)

(defcustom deterred-org-clock-late-hours-end "06:00"
  "Exclusive local end of the late-hours window in 24-hour HH:MM format."
  :type 'string
  :group 'deterred)

(defcustom deterred-org-clock-task-switch-max-gap-minutes 15
  "Maximum gap in minutes between consecutive clocks for a task switch."
  :type 'natnum
  :group 'deterred)

(defcustom deterred-org-clock-focus-minutes 45
  "Minimum original clock duration in minutes to count as focused time."
  :type 'natnum
  :group 'deterred)

(defun deterred-org-clock-indicators--records (start end categories files headlines &optional mode)
  "Return clipped clocks matching START, END, CATEGORIES, FILES and HEADLINES.

START and END are optional inclusive Unix timestamps.  Empty filter
lists select all values.  Each row contains Unix start and exclusive
end, category (default Uncategorized) and title with headline ID.

With MODE, omit display labels.  Modes `sessions' and `switches'
select by original start.  Switches also need the headline ID and
are sorted by start, end and ID.  Mode `focus' tests original
duration before clipping.  Mode `spans' just needs the timestamps."
  (when (and start end (> start end))
    (user-error "Start date is after end date"))
  (let* ((by-start (memq mode '(sessions switches)))
         (where (deterred-indicator-data--where
                 nil nil "c.start_timestamp"
                 (list (cons "coalesce(nullif(h.category, ''), 'Uncategorized')" categories)
                       (cons "h.file_path" files) (cons "h.id" headlines))))
         (rows (sqlite-select
                (deterred-db--init)
                (concat
                 "SELECT c.start_timestamp, c.end_timestamp"
                 (cond ((eq mode 'switches) ", c.headline_id")
                       ((null mode) ", coalesce(nullif(h.category, ''), 'Uncategorized'),
                                       h.title || ' [' || h.id || ']'"))
                 " FROM org_clock_item c JOIN org_headline h ON h.id = c.headline_id
                  WHERE c.end_timestamp > c.start_timestamp"
                 (when start (if by-start " AND c.start_timestamp >= ?" " AND c.end_timestamp > ?"))
                 (when end " AND c.start_timestamp <= ?")
                 (when (eq mode 'focus) " AND c.end_timestamp - c.start_timestamp >= ?")
                 (car where)
                 (when (eq mode 'switches) " ORDER BY c.start_timestamp, c.end_timestamp, c.headline_id"))
                (append (when start (list start)) (when end (list end))
                        (when (eq mode 'focus) (list (* 60 deterred-org-clock-focus-minutes)))
                        (cdr where)))))
    (dolist (row rows)
      (when start (setcar row (max (car row) start)))
      (when end (setcar (cdr row) (min (cadr row) (1+ end)))))
    rows))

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

(defun deterred-org-clock-indicators--local-hour (time)
  "Return the local decimal hour at Unix TIME."
  (/ (mod (+ time (nth 8 (decode-time time))) 86400) 3600.0))

(defun deterred-org-clock-indicators--schedule (rows metric)
  "Return a daily series for METRIC from the outer bounds of clock ROWS."
  (let ((bounds (make-hash-table :test #'eql)) days)
    (deterred-indicator-data--map-daily-spans
     (lambda (day start end)
       (let ((previous (gethash day bounds)))
         (puthash day (if previous (cons (min start (car previous)) (max end (cdr previous)))
                        (cons start end))
                  bounds)))
     rows)
    (maphash
     (lambda (day span)
       (let ((start (car span)) (end (cdr span)))
         (push (list (format-time-string "%F" day t)
                     (pcase metric
                       ('first-start (deterred-org-clock-indicators--local-hour start))
                       ('last-end (if (> (deterred-indicator-data--day end) day) 24.0
                                    (deterred-org-clock-indicators--local-hour end)))
                       ('work-span (/ (- end start) 3600.0))))
               days)))
     bounds)
    (deterred-indicator-data--daily-rows days nil "hours")))

(defun deterred-org-clock-indicators--clock-seconds (time)
  "Parse HH:MM string TIME as seconds since local midnight."
  (unless (string-match-p (rx string-start (or (seq (in "01") digit) (seq "2" (in "0-3")))
                              ":" (in "0-5") digit string-end)
                          time)
    (user-error "Expected a late-hours boundary in HH:MM format, got %S" time))
  (+ (* 3600 (string-to-number time)) (* 60 (string-to-number (substring time 3)))))

(defun deterred-org-clock-indicators--late-hours (rows)
  "Return daily hours in the local late-hours window for clipped clock ROWS."
  (let* ((from (deterred-org-clock-indicators--clock-seconds deterred-org-clock-late-hours-start))
         (to (deterred-org-clock-indicators--clock-seconds deterred-org-clock-late-hours-end))
         (windows (if (> from to) (list (cons 0 to) (cons from 86400)) (list (cons from to)))))
    (deterred-indicator-data--daily-span-hours
     rows nil
     (lambda (day start end)
       ;; Intersect in wall time separately on either side of a DST change.
       (cl-loop for (a b offset) in (deterred-indicator-data--wall-spans start end nil)
                for midnight = (- day offset)
                sum (cl-loop for (lower . upper) in windows
                             sum (max 0 (- (min b (+ midnight upper))
                                           (max a (+ midnight lower))))))))))

(defun deterred-org-clock-indicators--counts (rows switches)
  "Count clock ROWS on their local start dates.
With SWITCHES, count only qualifying task transitions in sorted ROWS."
  (let ((counts (make-hash-table :test #'equal))
        (gap (* 60 deterred-org-clock-task-switch-max-gap-minutes))
        previous previous-date days)
    (dolist (row rows)
      (let ((date (deterred-indicator-data--date (car row))))
        (when (or (not switches)
                  (and (equal previous-date date)
                       (not (equal (nth 2 previous) (nth 2 row)))
                       (<= (- (car row) (cadr previous)) gap)))
          (cl-incf (gethash date counts 0)))
        (setq previous row previous-date date)))
    (maphash (lambda (date count) (push (list date count) days)) counts)
    (deterred-indicator-data--daily-rows days 0 (if switches "switches" "sessions"))))

(defun deterred-org-clock-indicators--summary (series aggregate)
  "Sum SERIES or, for AGGREGATE `mean', average only measured days."
  (let* ((days (plist-get series :values))
         (total (cl-loop for (_ . value) in days sum value)))
    (deterred-indicator-data--bar
     (if (eq aggregate 'mean) (when days (/ total (float (length days)))) total))))

(cl-defmacro deterred-org-clock-indicators--define
    (name title description &key body top interval-dependent daily daily-name daily-title
          daily-thresholds mode aggregate)
  "Define clock indicator NAME with TITLE and DESCRIPTION.
BODY and DAILY operate on filtered rows from one query.  MODE selects
the clock data needed by DAILY.  DAILY-NAME preserves a provider name.
AGGREGATE can derive the normal result as the sum or mean of DAILY.
TOP adds a category limit.  Pass INTERVAL-DEPENDENT, DAILY-TITLE and
DAILY-THRESHOLDS through to `deterred-indicator-define'."
  (declare (indent 2))
  (let* ((args '(start-date end-date org-clock-categories org-clock-files org-clock-headlines))
         (records `(deterred-org-clock-indicators--records ,@args))
         (provider (when daily (or daily-name (intern (format "deterred-%s--daily" name))))))
    `(progn
       ,@(when daily
           `((defun ,provider (,@args)
               ,(format "Compute daily values of %s." name)
               (let ((rows (,@records ',(or mode 'spans)))) ,daily))))
       (deterred-indicator-define ,name
         :title ,title :description ,description :group "Org Clock"
         :interval-dependent ,interval-dependent
         :daily ,provider :daily-title ,daily-title :daily-thresholds ,daily-thresholds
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
         :body ,(cond (aggregate `(deterred-org-clock-indicators--summary
                                   (,provider ,@args) ',aggregate))
                      (body `(let ((rows ,records)) ,body)))))))

(deterred-org-clock-indicators--define org-clock-hours "Clocked time (hours)"
  "Sums hours within the selected period, counting overlapping clocks separately.
  Daily splits clocks at local midnight and counts days without clocks as zero."
  :body (deterred-indicator-data--bar (deterred-org-clock-indicators--hours rows))
  :daily-name deterred-org-clock-indicators--daily-hours
  :daily (deterred-indicator-data--daily-span-hours rows)
  :daily-thresholds (0.5 2 4 8))

(deterred-org-clock-indicators--define org-clock-daily-hours "Average daily clocked time (hours)"
  "Divides clocked hours, including overlaps, by all calendar days in the range,
  including days without clocks. Open date bounds use the first or last day
  with matching time."
  :body (let ((days (deterred-indicator-data--days
                     start-date end-date (deterred-org-clock-indicators--dates rows))))
          (deterred-indicator-data--bar
           (when (and days (> days 0)) (/ (deterred-org-clock-indicators--hours rows) days)))))

(deterred-org-clock-indicators--define org-clock-categories "Clocked time by category"
  "Sums hours by category, counting overlapping clocks separately and grouping
  missing categories as Uncategorized. Shows the top categories (five by
  default) and combines the rest as Other."
  :top t
  :body (deterred-indicator-data--stack
         (mapcar (lambda (row) (list (nth 2 row) (- (cadr row) (car row)))) rows)
         org-clock-top 3600.0))

(deterred-org-clock-indicators--define org-clock-headlines "Clocked time by headline"
  "Sums hours by unique headline, counting overlaps separately and keeping
  tasks with identical titles distinct. Shows the top tasks (five by default)
  and combines the rest as Other."
  :top t
  :body (deterred-indicator-data--stack
         (mapcar (lambda (row) (list (nth 3 row) (- (cadr row) (car row)))) rows)
         org-clock-top 3600.0))

(deterred-org-clock-indicators--define org-clock-profile "Clocked activity per interval"
  "For each local time interval, shows the fraction of calendar days with at
  least one minute clocked in that interval. Overlapping time counts once
  and the denominator includes days without clocks."
  :interval-dependent t
  :body (deterred-indicator-data--occupancy
         (mapcar (lambda (row) (list (car row) (cadr row))) rows) start-date end-date 60))

(deterred-org-clock-indicators--define org-clock-free-weekends "Free weekend days (%)"
  "Percentage of Saturdays and Sundays with less than 30 minutes clocked,
  counting overlaps separately. Days without clocks count as free. Daily
  gives 100 for free and 0 for busy weekend days, leaving weekdays unknown."
  :body (deterred-org-clock-indicators--free-weekends rows start-date end-date)
  :daily-name deterred-org-clock-indicators--daily-weekends
  :daily (deterred-indicator-data--daily-rows
          (deterred-org-clock-indicators--weekend-rows rows start-date end-date) nil "%"))

(deterred-org-clock-indicators--define org-clock-longest "Longest clock (hours)"
  "Hours in the longest single clock on each local date. Only the portion
  within that day counts, with zero for days without clocks."
  :daily-name deterred-org-clock-indicators--daily-longest
  :daily (deterred-indicator-data--daily-span-hours rows t))

(deterred-org-clock-indicators--define org-clock-first-start "Average first clock start (local hours)"
  "Averages the first matching start on each day with clocks, in decimal local
  hours. Daily gives the first start, counting a clock carried over from the
  previous day as starting at midnight. Days without clocks are unknown."
  :daily-title "First clock start (local hours)"
  :daily (deterred-org-clock-indicators--schedule rows 'first-start)
  :aggregate mean)

(deterred-org-clock-indicators--define org-clock-last-end "Average last clock end (local hours)"
  "Averages the last matching end on each day with clocks, in decimal local
  hours. Daily gives the last end, using 24.0 for clocks reaching or crossing
  midnight. Days without clocks are unknown."
  :daily-title "Last clock end (local hours)"
  :daily (deterred-org-clock-indicators--schedule rows 'last-end)
  :aggregate mean)

(deterred-org-clock-indicators--define org-clock-late-hours "Late clocked time (hours)"
  "Sums only the portion of each clock in the configured local window
  (22:00 to 06:00 by default). Overlaps count separately. Daily splits
  hours at midnight and gives zero on days without matching time."
  :daily (deterred-org-clock-indicators--late-hours rows)
  :aggregate sum)

(deterred-org-clock-indicators--define org-clock-sessions "Clock sessions"
  "Counts matching clocks of positive duration by their original local
  start date. An overnight clock counts once, on the day it started.
  Daily gives zero on days without starts."
  :mode sessions
  :daily (deterred-org-clock-indicators--counts rows nil)
  :aggregate sum)

(deterred-org-clock-indicators--define org-clock-task-switches "Clock task switches"
  "Counts changes of headline ID between consecutive matching clocks starting
  on the same local date, summed across dates or shown per day. Overlaps count
  as zero gap and the maximum gap defaults to 15 minutes. Equal starts are
  ordered by end time, then headline ID."
  :mode switches
  :daily (deterred-org-clock-indicators--counts rows t)
  :aggregate sum)

(deterred-org-clock-indicators--define org-clock-focus-hours "Focused clock time (hours)"
  "Sums hours from clocks whose original duration meets the minimum (45 minutes
  by default), including the initial minutes. Only time in range counts, split
  at local midnight in Daily, with overlapping clocks counted separately.
  Long clocks are a proxy for focused work and cannot confirm concentration."
  :mode focus
  :daily (deterred-indicator-data--daily-span-hours rows)
  :aggregate sum)

(deterred-org-clock-indicators--define org-clock-work-span "Average daily work span (hours)"
  "Averages elapsed hours between the first matching start and last matching
  end on each local day with clocks, including gaps. Daily clips clocks at
  midnight and leaves days without clocks unknown."
  :daily-title "Work span (hours)"
  :daily (deterred-org-clock-indicators--schedule rows 'work-span)
  :aggregate mean)

(provide 'deterred-org-clock-indicators)
;;; deterred-org-clock-indicators.el ends here
