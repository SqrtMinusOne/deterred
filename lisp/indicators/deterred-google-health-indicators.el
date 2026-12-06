;;; deterred-google-health-indicators.el --- Google Health indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Measurements use the effective-session view and the dashboard's recorded
;; timezone offsets.  Sleep belongs to its waking date, including naps.
;; Missing measurements remain unknown; they never become measured zeroes.
;; Loading this file only registers indicators.

;;; Code:

(require 'deterred-indicator-data)
(require 'deterred-dashboard-google-health)

(defun deterred-google-health-indicators--dates (start end)
  "Return dashboard date parameters for START and END widget timestamps.
Signal an error when the selected calendar dates are reversed."
  (when (and start end (string< (format-time-string "%F" end)
                               (format-time-string "%F" start)))
    (user-error "Start date is after end date"))
  (list (cons :start-date start) (cons :end-date end)))

(defun deterred-google-health-indicators--measurement (metric start end &optional by-day unit)
  "Return the numeric METRIC between START and END, or nil if unknown.
METRIC selects a daily measurement, `asleep-hours', or `sleep-score'.
Daily steps and distance averages use only known daily measurements;
missing dates/measurements are not zero.  Average sleep combines all
sessions on each waking date first; a day
with any missing asleep duration is omitted from that average.
When BY-DAY is non-nil, return date/value pairs with UNIT instead."
  (let* ((dates (deterred-dashboard-google-health--date-params
                 (deterred-google-health-indicators--dates start end)))
         (daily (alist-get metric
                          '((steps . "SUM(steps)")
                            (daily-steps . "AVG(steps)")
                            (daily-distance . "AVG(distance_m) / 1000.0")
                            (resting-heart-rate . "AVG(resting_heart_rate_bpm)")
                            (hrv . "AVG(hrv_rmssd_ms)")
                            (readiness . "AVG(readiness_score)")
                            (respiratory-rate . "AVG(respiratory_rate)")
                            (spo2 . "AVG(spo2_percent)"))))
         (range " [[AND local_date >= :start-date]] [[AND local_date <= :end-date]]")
         (query
          (cond
           (daily (concat "SELECT " (when by-day "date, ") daily " value FROM google_health_daily WHERE 1 = 1"
                          " [[AND date >= :start-date]] [[AND date <= :end-date]]"
                          (when by-day " GROUP BY date ORDER BY date")))
           ((eq metric 'sleep-score)
            (concat "SELECT " (when by-day "local_date, ")
                    "AVG(sleep_score) value FROM google_health_session_effective
                     WHERE kind = 'sleep'" range
                    (when by-day " GROUP BY local_date ORDER BY local_date")))
           ((eq metric 'asleep-hours)
            (concat (if by-day "SELECT local_date, hours FROM (" "SELECT AVG(hours) FROM (")
                    "SELECT local_date, CASE WHEN COUNT(minutes_asleep) = COUNT(*)
                              THEN SUM(minutes_asleep) / 60.0 END hours
                       FROM google_health_session_effective WHERE kind = 'sleep'"
                    range " GROUP BY local_date)" (when by-day " ORDER BY local_date")))
           (t (error "Unknown health measurement: %s" metric)))))
    (let ((rows (deterred-db-select-template (deterred-db--init) query dates)))
      (if by-day (deterred-indicator-data--daily-rows rows nil unit) (caar rows)))))

(defun deterred-google-health-indicators--energy (start end &optional by-day)
  "Return recorded active energy between START and END.
The result is a bar when all daily records have complete coverage.
Otherwise return an object whose value is an alist with these keys:
- `known-kcal': the sum of known active-energy measurements, or nil;
- `complete-days': days with a known total and full-day sample coverage;
- `partial-days': days with a known total and incomplete sample coverage;
- `unknown-days': days whose total or sample coverage is unknown.
Missing dates inside explicit bounds also count as unknown days.
When BY-DAY is non-nil, return only complete days in a daily series."
  (let* ((dates (deterred-dashboard-google-health--date-params
                 (deterred-google-health-indicators--dates start end)))
         (rows (deterred-db-select-template-alist
                (deterred-db--init)
                "SELECT date, timezone, active_energy_kcal, energy_sample_minutes
                 FROM google_health_daily WHERE 1 = 1
                 [[AND date >= :start-date]] [[AND date <= :end-date]] ORDER BY date" dates))
         (complete 0) (partial 0) (unknown 0) total daily-values)
    (dolist (row rows)
      (let ((value (alist-get 'active_energy_kcal row))
            (minutes (alist-get 'energy_sample_minutes row)))
        (when (numberp value) (setq total (+ (or total 0) value)))
        (cond
         ((or (not (numberp value)) (not (numberp minutes))) (cl-incf unknown))
         ((= minutes (deterred-dashboard-google-health--day-minutes
                      (alist-get 'date row) (alist-get 'timezone row)))
          (cl-incf complete)
          (when by-day (push (cons (alist-get 'date row) value) daily-values)))
         (t (cl-incf partial)))))
    (when (and start end)
      (let ((count (deterred-indicator-data--days start end nil)))
        (cl-incf unknown (max 0 (- count (length rows))))))
    (cond
     (by-day (list :values (nreverse daily-values) :missing nil :unit "kcal"))
     ((and total (zerop partial) (zerop unknown)) (deterred-indicator-data--bar total))
     (t (list :kind 'obj :value
            `((known-kcal . ,total) (complete-days . ,complete)
              (partial-days . ,partial) (unknown-days . ,unknown)))))))

(defun deterred-google-health-indicators--add-piece (table date piece)
  "Add wall-clock PIECE to TABLE's minute buckets under DATE.
PIECE is (DATE HOUR START END) from the dashboard's interval splitter.
TABLE maps (DATE MINUTE) to lists of (START . END) seconds within a
minute.  DATE may be a waking date instead of PIECE's calendar date."
  (let ((start (+ (* 3600 (nth 1 piece)) (nth 2 piece)))
        (end (+ (* 3600 (nth 1 piece)) (nth 3 piece))))
    (while (< start end)
      (let* ((bucket (/ start 60))
             (next (min end (* (1+ bucket) 60))))
        (push (cons (mod start 60) (+ (mod start 60) (- next start)))
              (gethash (list date bucket) table))
        (setq start next)))))

(defun deterred-google-health-indicators--profile-result (table days)
  "Return a minute-resolution timeline from TABLE over DAYS.
TABLE follows `deterred-google-health-indicators--add-piece'.  Union
overlapping wall-clock pieces per date/minute, then average across
DAYS.  Return nil when there are no covered days, rather than zero.

The result is a plist with the following keys:
- `:kind': `timeline', or `obj' when DAYS is zero;
- `:value': (START END FRACTION) buckets in seconds from midnight,
  or nil when no covered dates exist;
- `:aggregate': `mean'; `:min' and `:max': zero and one."
  (if (zerop days)
      (list :kind 'obj :value nil)
    (let ((totals (make-vector 1440 0)))
      (maphash
       (lambda (key periods)
         (cl-incf (aref totals (cadr key))
                  (deterred-dashboard-google-health--union-seconds periods))) table)
      (list :kind 'timeline :aggregate 'mean :min 0 :max 1
            :value (cl-loop for seconds across totals for minute from 0
                            collect (list (* minute 60) (* (1+ minute) 60)
                                          (/ seconds (* 60.0 days))))))))

(defun deterred-google-health-indicators--profile (kind start end &optional types)
  "Return a KIND occupancy profile for START, END and exercise TYPES.
KIND is `sleep', `exercise' or `sedentary'.  Empty TYPES selects all
exercise types and never narrows the coverage denominator.
Use effective sessions and recorded offsets.  Sleep uses waking dates
with recognized stage coverage, including awake/restless.  Activity
uses full energy-coverage days, including rest days; only when energy
coverage is entirely absent does it use all recorded activity dates.
See `deterred-google-health-indicators--profile-result' for the result."
  (let* ((params (deterred-google-health-indicators--dates start end))
         (dates (deterred-dashboard-google-health--date-params params))
         (data (deterred-dashboard-google-health--fetch-raw-datasets
                (deterred-db--init) params))
         (days (make-hash-table :test #'equal))
         (table (make-hash-table :test #'equal))
         coverage pieces)
    (if (eq kind 'sleep)
        (dolist (stage (alist-get 'sleep-stages data))
          (let ((parts (deterred-dashboard-google-health--interval-pieces stage))
                (name (upcase (alist-get 'stage stage)))
                (date (alist-get 'local_date stage)))
            (when (and parts (member name '("LIGHT" "DEEP" "REM" "ASLEEP" "AWAKE" "RESTLESS")))
              (puthash date t days)
              (when (member name '("LIGHT" "DEEP" "REM" "ASLEEP"))
                (dolist (part parts)
                  (deterred-google-health-indicators--add-piece table date part))))))
      (dolist (row (alist-get 'daily-health data))
        (when-let* ((minutes (alist-get 'energy_sample_minutes row)))
          (setq coverage t)
          (when (= minutes (deterred-dashboard-google-health--day-minutes
                            (alist-get 'date row) (alist-get 'timezone row)))
            (puthash (alist-get 'date row) t days))))
      (dolist (session (alist-get 'activity-sessions data))
        (when (member (alist-get 'kind session) '("exercise" "sedentary"))
          (dolist (part (deterred-dashboard-google-health--interval-pieces session))
            (when (deterred-dashboard-google-health--in-range-p (car part) dates)
              (unless coverage (puthash (car part) t days))
              (when (and (equal (symbol-name kind) (alist-get 'kind session))
                         (or (not (eq kind 'exercise)) (not types)
                             (member (alist-get 'activity_type session) types)))
                (push part pieces))))))
      (dolist (piece pieces)
        (when (gethash (car piece) days)
          (deterred-google-health-indicators--add-piece table (car piece) piece))))
    (deterred-google-health-indicators--profile-result table (hash-table-count days))))

(defun deterred-google-health-indicators--daily-energy (start end)
  "Return active energy on fully measured dates only."
  (deterred-google-health-indicators--energy start end t))

(defmacro deterred-google-health-indicators--metric (name metric title daily-title unit)
  "Define aggregate and optional daily versions of the health measurement METRIC."
  (let ((daily (and daily-title (intern (format "deterred-%s--daily" name)))))
    `(progn
       ,@(when daily
           `((defun ,daily (start end)
               ,(concat "Return " daily-title " by date.")
               (deterred-google-health-indicators--measurement ',metric start end t ,unit))))
       (deterred-indicator-define ,name :title ,title :group "Google Health"
         :daily ,daily :daily-title ,daily-title
         :body (deterred-indicator-data--bar
                (deterred-google-health-indicators--measurement ',metric start-date end-date))))))

(defmacro deterred-google-health-indicators--define (name title &rest body)
  "Define a Google Health indicator NAME with TITLE and date-based BODY."
  (declare (indent 2))
  `(deterred-indicator-define ,name :title ,title :group "Google Health"
     :body (progn ,@body)))

(deterred-google-health-indicators--metric google-health-sleep-hours asleep-hours
  "Average sleep duration (hours)" "Sleep duration (hours)" "hours")

(deterred-google-health-indicators--metric google-health-steps steps
  "Steps" "Steps" "steps")

(deterred-google-health-indicators--metric google-health-daily-steps daily-steps
  "Average daily steps" nil nil)

(deterred-google-health-indicators--metric google-health-daily-distance daily-distance
  "Average daily distance (km)" "Distance (km)" "km")

(deterred-indicator-define google-health-active-energy
  :title "Active energy (kcal)" :group "Google Health"
  :daily deterred-google-health-indicators--daily-energy
  :body (deterred-google-health-indicators--energy start-date end-date))

(deterred-google-health-indicators--metric google-health-resting-heart-rate resting-heart-rate
  "Average resting heart rate (bpm)" "Resting heart rate (bpm)" "bpm")

(deterred-google-health-indicators--metric google-health-hrv hrv
  "Average HRV (ms)" "HRV (ms)" "ms")

(deterred-google-health-indicators--metric google-health-readiness readiness
  "Average readiness score" "Readiness score" "points")

(deterred-google-health-indicators--metric google-health-sleep-score sleep-score
  "Average sleep score" "Sleep score" "points")

(deterred-google-health-indicators--metric google-health-respiratory-rate respiratory-rate
  "Average respiratory rate" "Respiratory rate" "breaths/min")

(deterred-google-health-indicators--metric google-health-spo2 spo2
  "Average SpO2 (%)" "SpO2 (%)" "%")

(deterred-google-health-indicators--define google-health-sleep-profile "Sleep occupancy per interval"
  (deterred-google-health-indicators--profile 'sleep start-date end-date))

(deterred-indicator-define google-health-exercise-profile
  :title "Exercise occupancy per interval" :group "Google Health"
  :params
  ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
   (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
   (deterred-indicator-param-completing-read-multiple
    :key google-health-activity-types :name "Activity types"
    :options (eval (mapcar #'car (sqlite-select
                                 (deterred-db--init)
                                 "SELECT DISTINCT activity_type FROM google_health_session_effective
                                  WHERE kind = 'exercise' AND activity_type IS NOT NULL
                                  ORDER BY activity_type")))))
  :body (deterred-google-health-indicators--profile
         'exercise start-date end-date google-health-activity-types))

(deterred-google-health-indicators--define google-health-sedentary-profile "Sedentary occupancy per interval"
  (deterred-google-health-indicators--profile 'sedentary start-date end-date))

(provide 'deterred-google-health-indicators)
;;; deterred-google-health-indicators.el ends here
