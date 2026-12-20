;;; deterred-fit-indicators.el --- FIT activity indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; FIT spans are elapsed time between the first and last retained records,
;; including pauses.  The source does not retain original timezone offsets,
;; so calendar boundaries use Emacs's local timezone, as in the dashboard.
;; Weekly distance includes rest days in the selected or inferred range.

;;; Code:

(require 'deterred-indicator-data)

(defun deterred-fit-indicators--rows (start end sports software parts &optional overlap)
  "Return FIT rows for START, END, SPORTS, SOFTWARE and PARTS.
Each row is (START END DISTANCE-METRES).  Empty filter lists select
all values.  Unless OVERLAP is non-nil, select whole activities by
their start timestamp.  Otherwise select overlapping intervals."
  (let ((where (deterred-indicator-data--where
                (unless overlap start) (unless overlap end) "start_timestamp"
                (list (cons "sport_name" sports) (cons "software" software)
                      (cons "part_number" parts)))))
    (sqlite-select
     (deterred-db--init)
     (concat "SELECT start_timestamp, end_timestamp, distance FROM fit_activity WHERE 1 = 1"
             (car where)
             (when (and overlap start) " AND end_timestamp > ?")
             (when (and overlap end) " AND start_timestamp <= ?")
             " ORDER BY start_timestamp")
     (append (cdr where) (when (and overlap start) (list start))
             (when (and overlap end) (list end))))))

(defun deterred-fit-indicators--profile (start end sports software parts)
  "Return a FIT occupancy timeline for START, END and the selected filters.
SPORTS, SOFTWARE and PARTS filter recorded spans.  Infer open bounds
from all valid FIT activities, including unselected sports.  Every
calendar date in that range contributes, including rest days.
An open range beyond the imported history returns an empty timeline;
reversed explicit bounds signal an error.
See `deterred-indicator-data--occupancy' for the result structure."
  (when (and start end (> start end)) (user-error "Start date is after end date"))
  (let* ((bounds (car (sqlite-select
                      (deterred-db--init)
                      "SELECT MIN(start_timestamp), MAX(end_timestamp)
                       FROM fit_activity WHERE end_timestamp > start_timestamp")))
         (lower (or start (car bounds)))
         (upper (or end (when (cadr bounds) (1- (cadr bounds))))))
    (if (and lower upper (> lower upper))
        (deterred-indicator-data--occupancy nil start end)
      (deterred-indicator-data--occupancy
       (mapcar (lambda (row) (list (car row) (cadr row)))
               (deterred-fit-indicators--rows lower upper sports software parts t))
       lower upper))))

(defun deterred-fit-indicators--daily (expression missing unit start end sports software parts)
  "Compute daily EXPRESSION by activity start for the selected FIT filters."
  (let ((where (deterred-indicator-data--where
                start end "start_timestamp"
                (list (cons "sport_name" sports) (cons "software" software)
                      (cons "part_number" parts)))))
    (deterred-indicator-data--daily-rows
     (sqlite-select
      (deterred-db--init)
      (concat "SELECT date(start_timestamp, 'unixepoch', 'localtime'), " expression
              " FROM fit_activity WHERE 1=1" (car where) " GROUP BY 1 ORDER BY 1")
      (cdr where))
     missing unit)))

(defun deterred-fit-indicators--distance-km (rows)
  "Sum recorded distances in ROWS in kilometres.
Return zero for an empty selection and nil if every activity lacks distance."
  (let ((distances (delq nil (mapcar #'caddr rows))))
    (when (or (null rows) distances)
      (/ (apply #'+ distances) 1000.0))))

(defmacro deterred-fit-indicators--define (name title description daily &rest body)
  "Define a FIT indicator NAME with TITLE, DESCRIPTION, DAILY query and BODY."
  (declare (indent 4))
  (let ((daily-fn (and daily (intern (format "deterred-%s--daily" name)))))
    `(progn
       ,@(when daily
           `((defun ,daily-fn (start end sports software parts)
               ,(concat "Compute daily " title ".")
               (deterred-fit-indicators--daily ,@daily start end sports software parts))))
       (deterred-indicator-define ,name :title ,title :description ,description
         :group "FIT" :daily ,daily-fn
         :params
         ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
          (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
          (deterred-indicator-param-completing-read-multiple
           :key fit-sports :name "Sports"
           :options (eval (deterred-indicator-data--options
                           "SELECT DISTINCT sport_name FROM fit_activity WHERE sport_name IS NOT NULL ORDER BY sport_name")))
          (deterred-indicator-param-completing-read-multiple
           :key fit-software :name "Recording software"
           :options (eval (deterred-indicator-data--options
                           "SELECT DISTINCT software FROM fit_activity WHERE software IS NOT NULL ORDER BY software")))
          (deterred-indicator-param-completing-read-multiple
           :key fit-parts :name "Device part numbers"
           :options (eval (deterred-indicator-data--options
                           "SELECT DISTINCT part_number FROM fit_activity WHERE part_number IS NOT NULL ORDER BY part_number"))))
         :body (progn ,@body)))))

(deterred-fit-indicators--define fit-activities "Recorded activities"
    "Counts FIT activities by their start date in Emacs's local time zone.
Overlapping recordings count separately. Days without a match count as zero."
    ("COUNT(*)" 0 "activities")
  (deterred-indicator-data--bar
   (length (deterred-fit-indicators--rows start-date end-date fit-sports fit-software fit-parts))))

(deterred-fit-indicators--define fit-distance "Distance (km)"
    "Sums known distances in kilometres, assigning each activity to its
local start date. No activities means zero, while activities with no
distance measurements give an unknown total."
    ("SUM(distance) / 1000.0" 0 "km")
  (deterred-indicator-data--bar
   (deterred-fit-indicators--distance-km
    (deterred-fit-indicators--rows start-date end-date fit-sports fit-software fit-parts))))

(deterred-fit-indicators--define fit-weekly-distance "Average distance per week (km)"
    "Multiplies recorded kilometres by seven and divides by all calendar
days in the range, including rest days. Missing distances are skipped.
An empty selection gives zero, but entirely missing distances are unknown."
    nil
  (let ((rows (deterred-fit-indicators--rows start-date end-date fit-sports fit-software fit-parts)))
    (if rows
        (deterred-indicator-data--average (deterred-fit-indicators--distance-km rows)
                                         start-date end-date (mapcar #'car rows) 7)
      (deterred-indicator-data--bar 0))))

(deterred-fit-indicators--define fit-elapsed-hours "Recorded elapsed time (hours)"
    "Sums elapsed hours between each activity's first and last recorded
points, including pauses. Overlapping recordings count separately.
Daily assigns the entire duration to the local start date."
    ("SUM(MAX(0, end_timestamp - start_timestamp)) / 3600.0" 0 "hours")
  (deterred-indicator-data--bar
   (/ (cl-loop for (start end) in (deterred-fit-indicators--rows
                                  start-date end-date fit-sports fit-software fit-parts)
               sum (max 0 (- end start))) 3600.0)))

(deterred-fit-indicators--define fit-occupancy "Activity occupancy per interval"
    "Averages the fraction of each local clock interval covered by FIT
activities across all days, including rest days. Includes pauses and
counts overlapping time only once. Open bounds use the full FIT history."
    nil
  (deterred-fit-indicators--profile start-date end-date fit-sports fit-software fit-parts))

(provide 'deterred-fit-indicators)
;;; deterred-fit-indicators.el ends here
