;;; deterred-indicator-data.el --- Shared indicator calculations -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Data helpers for source-specific indicators.  Calendar coordinates are
;; UTC midnights representing displayed dates, not instants in the source.
;; Queries and completion lists are evaluated on demand, never on loading.

;;; Code:

(require 'deterred-db)
(require 'deterred-indicator)

(defun deterred-indicator-data--daily-rows (rows missing &optional unit)
  "Convert (ISO-DATE VALUE) ROWS to a daily series.
MISSING supplies the value for unlisted dates.  UNIT labels cell values."
  (list :values (mapcar (lambda (row) (cons (car row) (cadr row))) rows)
        :missing missing :unit unit))

(defun deterred-indicator-data--date (timestamp &optional zone)
  "Return TIMESTAMP's ISO calendar date in ZONE, or nil.
ZONE defaults to the Emacs local timezone, as in `format-time-string'."
  (when timestamp (format-time-string "%F" timestamp zone)))

(defun deterred-indicator-data--day (timestamp &optional zone)
  "Return TIMESTAMP's displayed date as a UTC midnight coordinate.
TIMESTAMP may also be an ISO date string.  ZONE has the same meaning
as in `deterred-indicator-data--date'."
  (when timestamp
    (let ((decoded (if (stringp timestamp) (parse-time-string timestamp)
                     (decode-time timestamp zone))))
      (time-convert (encode-time 0 0 0 (nth 3 decoded) (nth 4 decoded)
                                (nth 5 decoded) t) 'integer))))

(defun deterred-indicator-data--range (start end days)
  "Return calendar bounds for START, END and observed DAYS, or nil.
START and END are optional date-widget timestamps.  DAYS contains UTC
midnight coordinates from `deterred-indicator-data--day'.  Infer missing
bounds from observed dates inside the explicit bounds.

Return (LOWER . UPPER), where LOWER is inclusive and UPPER exclusive.
Return nil when there is insufficient information to establish a range."
  (let* ((lower (deterred-indicator-data--day start))
         (upper (when end (+ 86400 (deterred-indicator-data--day end))))
         (days (seq-filter (lambda (day)
                             (and (or (null lower) (>= day lower))
                                  (or (null upper) (< day upper)))) days)))
    (when (and lower upper (>= lower upper))
      (user-error "Start date is after end date"))
    (setq lower (or lower (when days (apply #'min days)))
          upper (or upper (when days (+ 86400 (apply #'max days)))))
    (when (and lower upper (< lower upper)) (cons lower upper))))

(defun deterred-indicator-data--days (start end dates)
  "Return the calendar-day count for START, END and observed DATES.
DATES contains ISO strings or local timestamps.  Infer missing date
bounds as in `deterred-indicator-data--range'.  Return nil without bounds."
  (when-let* ((range (deterred-indicator-data--range
                     start end (mapcar #'deterred-indicator-data--day dates))))
    (/ (- (cdr range) (car range)) 86400)))

(defun deterred-indicator-data--in (column values)
  "Return a leading SQL AND predicate matching COLUMN to VALUES.
Use placeholders; callers must bind VALUES separately.  An empty
selection returns nil and imposes no restriction."
  (when values
    (format " AND %s IN (%s)" column
            (mapconcat (lambda (_) "?") values ","))))

(defun deterred-indicator-data--where (start end column filters &optional dates)
  "Return SQL predicates and bindings for START, END, COLUMN and FILTERS.
Return (SQL . BINDINGS).  SQL starts with AND, or is empty.  FILTERS is
an alist of trusted SQL column expressions and lists of selected values.
START and END are inclusive date-widget bounds.  If DATES is non-nil,
compare ISO dates instead of Unix timestamps.  Never interpolate values."
  (when (and start end (> start end)) (user-error "Start date is after end date"))
  (let ((start (if dates (deterred-indicator-data--date start) start))
        (end (if dates (deterred-indicator-data--date end) end)))
    (cons (concat (when start (format " AND %s >= ?" column))
                  (when end (format " AND %s <= ?" column))
                  (mapconcat (lambda (filter)
                               (or (deterred-indicator-data--in (car filter) (cdr filter)) ""))
                             filters ""))
          (append (when start (list start)) (when end (list end))
                  (apply #'append (mapcar #'cdr filters))))))

(defun deterred-indicator-data--options (query &optional args)
  "Return completion options from QUERY with bound ARGS.
One-column rows supply values; two-column rows supply (LABEL . VALUE).
Call only while rendering a selector, not while registering indicators."
  (cl-loop for row in (sqlite-select (deterred-db--init) query args)
           when (car row)
           collect (if (cdr row) (cons (car row) (cadr row)) (car row))))

(defun deterred-indicator-data--bar (value &optional maximum)
  "Return a scalar result for VALUE with optional display MAXIMUM.
Return a plist with `:kind' `bar', numeric `:value', and `:min' including
negative values.  A missing VALUE returns `:kind' `obj', `:value' nil;
unknown measurements and empty averages are not measured zeroes."
  (if (null value) (list :kind 'obj :value nil)
    (append (list :kind 'bar :value value :min (min 0 value))
            (when maximum (list :max maximum)))))

(defun deterred-indicator-data--average (total start end dates &optional period-days)
  "Return TOTAL averaged over the calendar dates from START through END.
DATES contains observed timestamps or ISO date strings used to infer
missing bounds, as in `deterred-indicator-data--days'.  Include dates
without events.  PERIOD-DAYS defaults to one; use seven for a weekly
rate, calculated as seven times the daily average.

Return a numeric bar result, or an object with nil when TOTAL or the
date range is unknown.  See `deterred-indicator-data--bar' for keys."
  (let ((days (deterred-indicator-data--days start end dates)))
    (deterred-indicator-data--bar
     (when (and (numberp total) days (> days 0))
       (/ (* total (or period-days 1)) (float days))))))

(defun deterred-indicator-data--stack (rows &optional top divisor)
  "Return a stacked result from ROWS of (NAME NUMBER).
Merge equal names, sort by descending value, divide by DIVISOR
\(default 1), keep TOP categories (default 5), and combine the rest as
Other.  A missing name becomes Unknown.  TOP must be a positive integer.

Return a plist with `:kind' `bar-stacked' and `:value', an alist of
\(NAME . NUMBER) pairs.  Signed stacks also set `:min' and `:max'."
  (setq top (or top 5) divisor (or divisor 1))
  (unless (and (integerp top) (> top 0)) (user-error "Top N must be a positive integer"))
  (let ((table (make-hash-table :test #'equal)) values)
    (dolist (row rows)
      (let ((name (if (or (null (car row)) (equal (car row) "")) "Unknown" (car row)))
            (value (/ (if (numberp (cdr row)) (cdr row) (cadr row)) (float divisor))))
        (puthash name (+ value (gethash name table 0)) table)))
    (maphash (lambda (name value) (push (cons name value) values)) table)
    (setq values (sort values (lambda (a b) (if (= (cdr a) (cdr b))
                                               (string< (car a) (car b))
                                             (> (cdr a) (cdr b))))))
    (when (> (length values) top)
      (let ((remaining (apply #'+ (mapcar #'cdr (nthcdr top values))))
            (label "Other") (suffix 1))
        (setq values (seq-take values top))
        (while (assoc label values)
          (setq label (if (= suffix 1) "Other (remaining)"
                        (format "Other (remaining %d)" suffix))
                suffix (1+ suffix)))
        (setq values (append values (list (cons label remaining))))))
    (let ((negative (apply #'+ (mapcar (lambda (entry) (min 0 (cdr entry))) values))))
      (append (list :kind 'bar-stacked :value values)
              (when (< negative 0)
                (list :min negative :max
                      (apply #'+ (mapcar (lambda (entry) (max 0 (cdr entry))) values))))))))

(defun deterred-indicator-data--map-daily-spans (function rows)
  "Split clipped half-open spans in ROWS at local midnight.
For each piece call FUNCTION with the UTC calendar-day coordinate,
Unix start and exclusive end.  Use the first two columns of each row."
  (dolist (row rows)
    (let ((position (car row)) (end (cadr row)))
      (while (< position end)
        (let ((next (min end (deterred-indicator--date-interval-boundary
                              (decode-time position) 1 'd))))
          (funcall function (deterred-indicator-data--day position) position next)
          (setq position next))))))

(defun deterred-indicator-data--daily-span-seconds (rows &optional longest measure)
  "Split clipped half-open spans in ROWS at local midnight.
The first two columns are Unix start and exclusive end.  Return a hash
from UTC calendar-day coordinates to summed seconds, counting overlapping
spans separately.  With LONGEST, retain the longest single piece per day.
MEASURE optionally computes seconds from a day, start and exclusive end."
  (let ((totals (make-hash-table :test #'eql)))
    (deterred-indicator-data--map-daily-spans
     (lambda (day start end)
       (let ((seconds (if measure (funcall measure day start end) (- end start)))
             (previous (gethash day totals 0)))
         (puthash day (if longest (max previous seconds) (+ previous seconds)) totals)))
     rows)
    totals))

(defun deterred-indicator-data--daily-span-hours (rows &optional longest measure)
  "Return a daily hours series for clipped ROWS, summed or LONGEST per day.
Pass MEASURE to `deterred-indicator-data--daily-span-seconds'."
  (let (days)
    (maphash (lambda (day seconds)
               (push (list (format-time-string "%F" day t) (/ seconds 3600.0)) days))
             (deterred-indicator-data--daily-span-seconds rows longest measure))
    (deterred-indicator-data--daily-rows days 0 "hours")))

(defun deterred-indicator-data--union-seconds (periods)
  "Return the union duration of PERIODS, each (START . END) in seconds."
  (let ((total 0) end)
    (dolist (period (sort (copy-sequence periods) (lambda (a b) (< (car a) (car b)))))
      (when (< (car period) (cdr period))
        (cl-incf total (max 0 (- (cdr period) (max (car period) (or end (car period))))))
        (setq end (max (or end (cdr period)) (cdr period)))))
    total))

(defun deterred-indicator-data--event-timeline (events start end &optional zone)
  "Return a count timeline for EVENTS between calendar dates START and END.
Each event is a Unix timestamp or (TIMESTAMP OFFSET), where OFFSET is
seconds east of UTC.  Otherwise use ZONE, defaulting to Emacs local time.

Return a plist with `:kind' `timeline', `:aggregate' `sum', and `:value',
a sorted list of (START END COUNT) one-second buckets since midnight.
Omitted buckets contain zero events.  Fractional timestamps are floored."
  (let ((lower (deterred-indicator-data--day start))
        (upper (when end (+ 86400 (deterred-indicator-data--day end))))
        (counts (make-hash-table :test #'eql)) values)
    (when (and lower upper (>= lower upper)) (user-error "Start date is after end date"))
    (dolist (event events)
      (let* ((timestamp (if (consp event) (car event) event))
             (offset (if (and (consp event) (cadr event)) (cadr event)
                       (nth 8 (decode-time timestamp zone))))
             (wall (+ (floor timestamp) offset))
             (day (- wall (mod wall 86400))))
        (when (and (or (null lower) (>= day lower)) (or (null upper) (< day upper)))
          (let ((second (- wall day)))
            (puthash second (1+ (gethash second counts 0)) counts)))))
    (maphash (lambda (second count) (push (list second (1+ second) count) values)) counts)
    (list :kind 'timeline :aggregate 'sum :min 0
          :value (sort values (lambda (a b) (< (car a) (car b)))))))

(defun deterred-indicator-data--wall-spans (start end zone)
  "Split [START, END) into constant-offset spans in ZONE.
Return (START END OFFSET) rows.  Find timezone transitions to the second
so repeated and skipped local clock hours preserve actual elapsed time."
  (let (spans)
    (while (< start end)
      (let* ((offset (nth 8 (decode-time start zone)))
             (next (min end (+ start 3600))))
        (unless (= offset (nth 8 (decode-time (max start (- next 1)) zone)))
          (let ((low (floor start)) (high (ceiling next)))
            (while (> (- high low) 1)
              (let ((middle (/ (+ low high) 2)))
                (if (= offset (nth 8 (decode-time middle zone)))
                    (setq low middle) (setq high middle))))
            (setq next high)))
        (if (and spans (= offset (nth 2 (car spans))))
            (setf (nth 1 (car spans)) next)
          (push (list start next offset) spans))
        (setq start next)))
    (nreverse spans)))

(defun deterred-indicator-data--occupancy (spans start end &optional threshold zone days)
  "Return an occupancy timeline from SPANS between dates START and END.
SPANS contains (START END OFFSET) Unix-second rows; a missing OFFSET
uses ZONE, defaulting to Emacs local time.  Union overlapping periods.
THRESHOLD, if non-nil, counts a date only after that many covered seconds
in the selected Interval.  Otherwise return mean fractional coverage
in minute buckets, which the renderer can combine without loss.

DAYS optionally specifies denominator dates as UTC midnight coordinates,
including dates without activity.  Otherwise include every calendar date
in the explicit or inferred range.  Explicit DAYS may be noncontiguous.

Return a plist with `:kind' `timeline', `:aggregate' `mean', limits zero
and one, and `:value', (START END FRACTION) rows in seconds since midnight.
An unknown range or empty explicit coverage returns an empty timeline."
  (let* ((interval (if threshold deterred-indicator-timeline-interval 60))
         (lower (deterred-indicator-data--day start))
         (upper (when end (+ 86400 (deterred-indicator-data--day end))))
         (table (make-hash-table :test #'equal))
         (observed (make-hash-table :test #'eql))
         (counts (make-vector (/ 86400 interval) 0.0)))
    (dolist (span spans)
      (when (< (car span) (cadr span))
        (dolist (piece (if (nth 2 span) (list span)
                        (deterred-indicator-data--wall-spans (car span) (cadr span) zone)))
          (let* ((offset (nth 2 piece))
                 (wall (max (+ (car piece) offset) (or lower (+ (car piece) offset))))
                 (limit (min (+ (cadr piece) offset) (or upper (+ (cadr piece) offset)))))
            (while (< wall limit)
              (let* ((day (- wall (mod wall 86400)))
                     (bucket (floor (/ (- wall day) interval)))
                     (next (min limit (+ day (* (1+ bucket) interval)))))
                (puthash day t observed)
                (push (if threshold (cons (- wall offset) (- next offset)) (cons wall next))
                      (gethash (cons day bucket) table))
                (setq wall next)))))))
    (let* ((range (deterred-indicator-data--range start end (or days (hash-table-keys observed))))
           (selected (when days
                       (seq-filter (lambda (day) (and range (<= (car range) day) (< day (cdr range))))
                                   (delete-dups (copy-sequence days)))))
           (denominator (if days (length selected)
                          (when range (/ (- (cdr range) (car range)) 86400)))))
      (maphash
       (lambda (key periods)
         (when (or (null days) (memq (car key) selected))
           (let ((seconds (deterred-indicator-data--union-seconds periods)))
             (cl-incf (aref counts (cdr key))
                      (if threshold (if (>= seconds threshold) 1 0)
                        (min 1.0 (/ seconds (float interval)))))))) table)
      (list :kind 'timeline :aggregate 'mean :min 0 :max 1
            :value (when (and denominator (> denominator 0))
                     (cl-loop for value across counts for i from 0
                              collect (list (* i interval) (* (1+ i) interval)
                                            (/ value denominator))))))))

(provide 'deterred-indicator-data)
;;; deterred-indicator-data.el ends here
