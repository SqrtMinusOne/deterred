;;; deterred-activitywatch-indicators.el --- ActivityWatch indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel

;; Author: Korytov Pavel <thexcloud@gmail.com>
;; Maintainer: Korytov Pavel <thexcloud@gmail.com>
;; Homepage: https://github.com/SqrtMinusOne/deterred.el

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Application indicators use stored daily non-AFK application totals.
;; Hours on different computers are added, including simultaneous use.
;; The average divides by dates with matching application records, not
;; every calendar date.  Application and hostname filters still apply.
;; The interval indicator instead measures the fraction of calendar days
;; with at least one minute of recorded activity in each clock interval.
;; It uses historical hostname/location offsets and merges overlapping
;; activity before applying that threshold.  Days without records count
;; as inactive; the data cannot distinguish inactivity from missing tracking.
;; Loading this module registers indicators without opening the database.

;;; Code:

(require 'calendar)
(require 'deterred-db)
(require 'deterred-indicator-data)
(require 'deterred-locations)

(defun deterred-activitywatch-indicators--options (kind)
  "Return completion strings for KIND, either `app' or `hostname'."
  (mapcar #'car
          (sqlite-select
           (deterred-db--init)
           (pcase kind
             ('app "SELECT DISTINCT app FROM activitywatch_currentwindow_agg ORDER BY app")
             ('hostname
              "SELECT hostname FROM activitywatch_currentwindow_agg
               UNION SELECT hostname FROM activitywatch_notafk_period ORDER BY hostname")
             (_ (error "Unknown ActivityWatch option kind: %s" kind))))))

(defun deterred-activitywatch-indicators--in (column values)
  "Return a SQL condition matching COLUMN against VALUES.
An empty selection adds no condition.  Bind VALUES separately."
  (when values
    (format " AND %s IN (%s)" column
            (mapconcat (lambda (_) "?") values ","))))

(defun deterred-activitywatch-indicators--date (timestamp)
  "Return the displayed calendar date of TIMESTAMP, or nil."
  (when timestamp (format-time-string "%F" timestamp)))

(defun deterred-activitywatch-indicators--applications
    (start end hostnames apps &optional dimension)
  "Query application totals between calendar dates START and END.
START and END are date-widget timestamps or nil.  Empty HOSTNAMES or
APPS select all values.  DIMENSION is nil, `app', or `hostname'.

Return a list of rows:
- without DIMENSION: one (SECONDS DAYS), including (0 0) for no data;
- with DIMENSION: (NAME SECONDS), ordered by decreasing time, then name.
DAYS counts distinct dates with matching application records."
  (let ((start (deterred-activitywatch-indicators--date start))
        (end (deterred-activitywatch-indicators--date end)))
    (when (and start end (string< end start))
      (user-error "Start date is after end date"))
    (unless (memq dimension '(nil app hostname))
      (error "Unknown ActivityWatch dimension: %s" dimension))
    (sqlite-select
     (deterred-db--init)
     (concat
      "SELECT "
      (if dimension (format "%s, sum(total_duration)" dimension)
        "coalesce(sum(total_duration), 0), count(DISTINCT day)")
      " FROM activitywatch_currentwindow_agg WHERE 1 = 1"
      (when start " AND day >= ?") (when end " AND day <= ?")
      (deterred-activitywatch-indicators--in "hostname" hostnames)
      (deterred-activitywatch-indicators--in "app" apps)
      (when dimension
        (format " GROUP BY %s ORDER BY sum(total_duration) DESC, %s"
                dimension dimension)))
     (append (when start (list start)) (when end (list end)) hostnames apps))))

(defun deterred-activitywatch-indicators--hours (seconds)
  "Return SECONDS as decimal hours without discarding recorded time."
  (/ seconds 3600.0))

(defun deterred-activitywatch-indicators--stack (rows &optional top)
  "Return a stacked-hours result for ROWS of (NAME SECONDS).
When TOP is non-nil, keep that many rows and combine the rest as Other.
Return a plist with `:kind' `bar-stacked' and `:value', an alist of
category names and hours.  TOP must be a positive integer."
  (when (and top (not (and (integerp top) (> top 0))))
    (user-error "Top N apps must be a positive integer"))
  (let* ((selected (if top (seq-take rows top) rows))
         (remaining (when top (nthcdr (min top (length rows)) rows)))
         (values (mapcar (lambda (row)
                           (cons (car row)
                                 (deterred-activitywatch-indicators--hours (cadr row))))
                         selected)))
    (when remaining
      (setq values
            (append values
                    (list (cons (if (assoc "Other" values) "Other (remaining)" "Other")
                                (deterred-activitywatch-indicators--hours
                                 (apply #'+ (mapcar #'cadr remaining))))))))
    (list :kind 'bar-stacked :value values)))

(defun deterred-activitywatch-indicators--calendar-time (timestamp)
  "Return the displayed date of TIMESTAMP as UTC midnight, or nil.
This is a calendar coordinate, independent of historical UTC offsets."
  (when timestamp
    (let ((time (decode-time timestamp)))
      (time-convert (encode-time 0 0 0 (nth 3 time) (nth 4 time) (nth 5 time) t)
                    'integer))))

(defun deterred-activitywatch-indicators--offset-boundaries (db start end)
  "Return possible historical offset changes in DB between START and END.
The sorted list contains UTC seconds for location changes and the
calendar boundaries used by `deterred-locations--dst-offset-hours'.
Include both sides of its strict DST start comparison."
  (let ((boundaries (mapcar #'car
                           (sqlite-select
                            db "SELECT timestamp FROM location_times
                                WHERE timestamp > ? AND timestamp < ?"
                            (list start end)))))
    (cl-loop for year from (nth 5 (decode-time start))
             to (nth 5 (decode-time end))
             do
             (push (time-convert (encode-time 0 0 0 1 1 year) 'integer) boundaries)
             (dolist (month '(3 10))
               (let ((boundary
                      (time-convert
                       (encode-time 0 0 1
                                    (nth 1 (calendar-nth-named-day -1 0 month year))
                                    month year)
                       'integer)))
                 (push boundary boundaries)
                 (push (1+ boundary) boundaries))))
    (sort (delete-dups (seq-filter (lambda (time) (< start time end)) boundaries)) #'<)))

(defun deterred-activitywatch-indicators--offset-spans
    (db hostname start end boundaries)
  "Return constant-offset spans for HOSTNAME in DB over [START, END).
Each span is (START END OFFSET), all in seconds.  BOUNDARIES contains
possible changes from `deterred-activitywatch-indicators--offset-boundaries'.
Preserve `deterred-locations-offset-at' rules and missing-history errors."
  (let ((fixed (caar (sqlite-select
                     db "SELECT timezone FROM location_static_hostnames WHERE hostname = ?"
                     (list hostname))))
        spans)
    (if fixed
        (list (list start end (* 3600 fixed)))
      (dolist (next (append (seq-filter (lambda (time) (< start time end)) boundaries)
                           (list end)))
        (let ((offset (deterred-locations-offset-at start hostname db)))
          (if (and spans (= offset (nth 2 (car spans))))
              (setf (nth 1 (car spans)) next)
            (push (list start next offset) spans)))
        (setq start next))
      (nreverse spans))))

(defun deterred-activitywatch-indicators--add-period
    (table start end offset lower upper interval)
  "Add an activity period [START, END) with OFFSET to TABLE.
LOWER and UPPER are optional calendar-coordinate limits; INTERVAL is
the clock bucket length in seconds.  TABLE maps (DATE BUCKET) keys to
lists of UTC (START . END) pieces.  DATE is UTC midnight representing
the historical local date, and BUCKET is its zero-based interval index."
  (let ((wall (max (+ start offset) (or lower (+ start offset))))
        (limit (min (+ end offset) (or upper (+ end offset)))))
    (while (< wall limit)
      (let* ((day (- wall (mod wall 86400)))
             (bucket (/ (- wall day) interval))
             (next (min limit (+ day (* (1+ bucket) interval))))
             (key (list day bucket)))
        (push (cons (- wall offset) (- next offset)) (gethash key table))
        (setq wall next)))))

(defun deterred-activitywatch-indicators--union-seconds (periods)
  "Return the duration of the union of UTC PERIODS, each (START . END)."
  (let ((total 0) end)
    (dolist (period (sort (copy-sequence periods) (lambda (a b) (< (car a) (car b)))))
      (cl-incf total (max 0 (- (cdr period) (max (car period) (or end (car period))))))
      (setq end (max (or end (cdr period)) (cdr period))))
    total))

(defun deterred-activitywatch-indicators--notafk (start end hostnames)
  "Return a time-of-day activity profile for START, END and HOSTNAMES.
START and END are optional date-widget timestamps; an empty HOSTNAMES
selection includes all hosts.  Use `deterred-indicator-timeline-interval'.

Return a plist with the following keys:
- `:kind' - `timeline';
- `:value' - a list of (START END FRACTION) buckets, with boundaries
  in seconds since midnight and FRACTION between zero and one;
- `:min', `:max' - zero and one;
- `:aggregate' - `mean'.

A day counts when a bucket contains at least 60 seconds of recorded
non-AFK time.  Merge overlapping UTC pieces across hosts within each
historical local date and clock bucket.  Repeated clock hours count
once per date; their separate UTC durations accumulate.  Every date
in the selected range contributes to the denominator, including dates
without records and missing spring-forward clock buckets.

Missing bounds use the first/last matching local dates.  With no data
and an explicit range, return zero buckets; without enough bounds to
establish a range, return an empty `:value'."
  (let* ((interval deterred-indicator-timeline-interval)
         (lower (deterred-activitywatch-indicators--calendar-time start))
         (upper (when end (+ 86400 (deterred-activitywatch-indicators--calendar-time end))))
         (db (deterred-db--init))
         (offsets (sqlite-select db "SELECT timezone, dst_mode FROM location
                                     UNION SELECT timezone, NULL FROM location_static_hostnames"))
         (minimum (* 3600 (apply #'min (or (mapcar #'car offsets) '(0)))))
         (maximum (* 3600 (apply #'max
                                (or (mapcar (lambda (row)
                                              (+ (car row) (if (cadr row) 1 0)))
                                            offsets)
                                    '(0)))))
         (utc-lower (when lower (- lower maximum)))
         (utc-upper (when upper (- upper minimum)))
         (rows
          (sqlite-select
           db (concat
               "SELECT hostname, notafk_start_timestamp, notafk_end_timestamp
                FROM activitywatch_notafk_period WHERE notafk_end_timestamp > notafk_start_timestamp"
               (when lower " AND notafk_end_timestamp > ?")
               (when upper " AND notafk_start_timestamp < ?")
               (deterred-activitywatch-indicators--in "hostname" hostnames)
               " ORDER BY hostname, notafk_start_timestamp, notafk_end_timestamp")
           (append (when utc-lower (list utc-lower))
                   (when utc-upper (list utc-upper)) hostnames)))
         (table (make-hash-table :test #'equal))
         first-day last-day)
    (unless (memq interval '(600 900 1200 1800 3600))
      (user-error "Unsupported ActivityWatch interval: %s" interval))
    (when (and lower upper (>= lower upper))
      (user-error "Start date is after end date"))
    ;; Do not require timezone history for portions outside the query envelope.
    (dolist (row rows)
      (when utc-lower (setf (cadr row) (max utc-lower (cadr row))))
      (when utc-upper (setf (caddr row) (min utc-upper (caddr row)))))
    (when rows
      (let ((boundaries
             (deterred-activitywatch-indicators--offset-boundaries
              db (apply #'min (mapcar #'cadr rows))
              (apply #'max (mapcar #'caddr rows)))))
        (dolist (group (seq-group-by #'car rows))
          (let* ((periods (cdr group))
                 (spans (deterred-activitywatch-indicators--offset-spans
                         db (car group) (cadar periods)
                         (apply #'max (mapcar #'caddr periods)) boundaries)))
            (dolist (period periods)
              (let ((start (cadr period)) (end (caddr period)))
                (while (and spans (<= (cadar spans) start)) (pop spans))
                (let ((rest spans))
                  (while (and rest (< (caar rest) end))
                    (let ((span (pop rest)))
                      (deterred-activitywatch-indicators--add-period
                       table (max start (car span)) (min end (cadr span))
                       (nth 2 span) lower upper interval))))))))))
    (let ((counts (make-vector (/ 86400 interval) 0)))
      (maphash
       (lambda (key periods)
         (setq first-day (min (or first-day (car key)) (car key))
               last-day (max (or last-day (car key)) (car key)))
         (when (>= (deterred-activitywatch-indicators--union-seconds periods) 60)
           (cl-incf (aref counts (cadr key)))))
       table)
      (setq lower (or lower first-day)
            upper (or upper (when last-day (+ last-day 86400))))
      (list :kind 'timeline :min 0 :max 1 :aggregate 'mean
            :value (when (and lower upper (< lower upper))
                     (cl-loop for count across counts for i from 0
                              collect (list (* i interval) (* (1+ i) interval)
                                            (/ (float count) (/ (- upper lower) 86400)))))))))

(defun deterred-activitywatch-indicators--daily (start end hostnames apps share)
  "Return daily hours or application SHARE for selected HOSTNAMES and APPS."
  (let* ((app-predicate (deterred-activitywatch-indicators--in "app" apps))
         (selected (if app-predicate
                       (concat "SUM(CASE WHEN 1=1" app-predicate
                               " THEN total_duration ELSE 0 END)")
                     "SUM(total_duration)"))
         (expression (if share
                         (concat "COALESCE(100.0 * " selected
                                 " / NULLIF(SUM(total_duration), 0), 0)")
                       (concat selected " / 3600.0"))))
    (deterred-indicator-data--daily-rows
     (sqlite-select (deterred-db--init)
                    (concat "SELECT day, " expression
                            " FROM activitywatch_currentwindow_agg WHERE day BETWEEN ? AND ?"
                            (deterred-activitywatch-indicators--in "hostname" hostnames)
                            " GROUP BY day ORDER BY day")
                    (append apps (list (deterred-activitywatch-indicators--date start)
                                       (deterred-activitywatch-indicators--date end)) hostnames))
     0 (if share "%" "hours"))))

(defun deterred-activitywatch-indicators--daily-hours (start end hostnames apps)
  "Return selected application hours by recorded day."
  (deterred-activitywatch-indicators--daily start end hostnames apps nil))

(defun deterred-activitywatch-indicators--daily-share (start end hostnames apps)
  "Return selected applications' percentage of all application time by day."
  (deterred-activitywatch-indicators--daily start end hostnames apps t))

(deterred-indicator-define activitywatch-hours
  :daily deterred-activitywatch-indicators--daily-hours
  :title "Application time (hours)" :group "ActivityWatch"
  :description "Sums hours with a selected application in the foreground while
ActivityWatch marked the user active. Simultaneous use of multiple computers
can double-count time. Days without matching records contribute zero."
  :params
  ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
   (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-hostnames :name "Hostnames"
    :options (eval (deterred-activitywatch-indicators--options 'hostname)))
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-apps :name "Applications"
    :options (eval (deterred-activitywatch-indicators--options 'app))))
  :body (list :kind 'bar :value
              (deterred-activitywatch-indicators--hours
               (caar (deterred-activitywatch-indicators--applications
                      start-date end-date activitywatch-hostnames activitywatch-apps)))))

(deterred-indicator-define activitywatch-daily-hours
  :title "Average not-AFK time (hours)" :group "ActivityWatch"
  :description "Divides active application hours by the number of distinct dates
with matching records. Simultaneous activity on multiple computers counts
once per computer. Returns zero if no dates match."
  :params
  ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
   (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-hostnames :name "Hostnames"
    :options (eval (deterred-activitywatch-indicators--options 'hostname)))
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-apps :name "Applications"
    :options (eval (deterred-activitywatch-indicators--options 'app))))
  :body (let ((row (car (deterred-activitywatch-indicators--applications
                         start-date end-date activitywatch-hostnames activitywatch-apps))))
          (list :kind 'bar :value
                (if (zerop (cadr row)) 0
                  (deterred-activitywatch-indicators--hours
                   (/ (float (car row)) (cadr row)))))))

(deterred-indicator-define activitywatch-apps
  :title "Time by application (hours)" :group "ActivityWatch"
  :description "Sums active foreground hours by stored application name, counting
overlapping time on each computer separately. Shows the top five applications
by default and combines the rest as Other."
  :params
  ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
   (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-hostnames :name "Hostnames"
    :options (eval (deterred-activitywatch-indicators--options 'hostname)))
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-apps :name "Applications"
    :options (eval (deterred-activitywatch-indicators--options 'app)))
   (deterred-indicator-param-number :key activitywatch-top-apps :name "Top N apps"))
  :body (deterred-activitywatch-indicators--stack
         (deterred-activitywatch-indicators--applications
          start-date end-date activitywatch-hostnames activitywatch-apps 'app)
         (or activitywatch-top-apps 5)))

(deterred-indicator-define activitywatch-hostnames
  :title "Time by computer (hours)" :group "ActivityWatch"
  :description "Sums active foreground hours for the selected applications by
hostname. Each computer contributes its full time, so the combined total can
exceed elapsed time."
  :params
  ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
   (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-hostnames :name "Hostnames"
    :options (eval (deterred-activitywatch-indicators--options 'hostname)))
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-apps :name "Applications"
    :options (eval (deterred-activitywatch-indicators--options 'app))))
  :body (deterred-activitywatch-indicators--stack
         (deterred-activitywatch-indicators--applications
          start-date end-date activitywatch-hostnames activitywatch-apps 'hostname)))

(deterred-indicator-define activitywatch-app-share
  :daily deterred-activitywatch-indicators--daily-share
  :title "Selected applications' share (%)" :group "ActivityWatch"
  :description "Divides active time in the selected applications by active time
in all applications on the same computers, counting overlaps on each computer.
Calculates the percentage for the whole period or separately per day, with
zero for an empty denominator."
  :params
  ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
   (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-hostnames :name "Hostnames"
    :options (eval (deterred-activitywatch-indicators--options 'hostname)))
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-apps :name "Applications"
    :options (eval (deterred-activitywatch-indicators--options 'app))))
  :body (let ((selected (caar (deterred-activitywatch-indicators--applications
                              start-date end-date activitywatch-hostnames activitywatch-apps)))
              (total (caar (deterred-activitywatch-indicators--applications
                           start-date end-date activitywatch-hostnames nil))))
          (list :kind 'bar :min 0 :max 100
                :value (if (zerop total) 0
                         (* 100.0 (/ selected (float total)))))))

(deterred-indicator-define activitywatch-notafk-profile
  :title "Not-AFK time per interval" :group "ActivityWatch"
  :description "For each local clock interval, returns the fraction of dates
with at least 60 seconds of recorded activity. Uses historical time offsets
and merges overlapping activity across computers within each interval.
Dates without tracking count as inactive."
  :interval-dependent t
  :params
  ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
   (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
   (deterred-indicator-param-completing-read-multiple
    :key activitywatch-hostnames :name "Hostnames"
    :options (eval (deterred-activitywatch-indicators--options 'hostname))))
  :body (deterred-activitywatch-indicators--notafk start-date end-date activitywatch-hostnames))

(provide 'deterred-activitywatch-indicators)
;;; deterred-activitywatch-indicators.el ends here
