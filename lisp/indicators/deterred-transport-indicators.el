;;; deterred-transport-indicators.el --- Transport indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Imported Podorozhnik and Yandex Taxi records describe trips and known
;; ruble fares, not trip duration or distance.  Historical location offsets
;; determine their time of day, as in the Transport dashboard.
;; Weekly trip rates include inactive dates and equal seven times the
;; daily rate over the selected or inferred calendar range.

;;; Code:

(require 'deterred-indicator-data)
(require 'deterred-locations)

(defun deterred-transport-indicators--rows (start end sources modes routes &optional daily-aggregate)
  "Return trips selected by START, END, SOURCES, MODES and ROUTES.
Each row is (TIMESTAMP TRANSPORT COST).  COST is a ruble amount or
nil when unknown.  Empty filter lists select all values.  With the
internal SQL expression DAILY-AGGREGATE, return (DATE VALUE) rows."
  (let ((where (deterred-indicator-data--where
                start end "timestamp"
                (list (cons "source" sources) (cons "transport" modes)
                      (cons "route" routes)))))
    (sqlite-select
     (deterred-db--init)
     (concat "SELECT "
             (if daily-aggregate (concat "date(timestamp, 'unixepoch', 'localtime'), " daily-aggregate)
               "timestamp, transport, cost")
             " FROM transport_trips WHERE 1 = 1" (car where)
             (if daily-aggregate " GROUP BY 1" " ORDER BY timestamp")) (cdr where))))

(defun deterred-transport-indicators--daily-trips (start end sources modes routes)
  "Count trips between START and END per day matching SOURCES, MODES and ROUTES."
  (deterred-indicator-data--daily-rows
   (deterred-transport-indicators--rows start end sources modes routes "count(*)") 0 "trips"))

(defun deterred-transport-indicators--daily-cost (start end sources modes routes)
  "Sum known fares per day from START to END for SOURCES, MODES and ROUTES."
  (deterred-indicator-data--daily-rows
   (deterred-transport-indicators--rows start end sources modes routes "sum(cost)") nil "RUB"))

(defun deterred-transport-indicators--daily-fare (start end sources modes routes)
  "Average known fares per day from START to END for SOURCES, MODES and ROUTES."
  (deterred-indicator-data--daily-rows
   (deterred-transport-indicators--rows start end sources modes routes "avg(cost)") nil "RUB"))

(defmacro deterred-transport-indicators--define (name title description stacked body &optional daily)
  "Define Transport indicator NAME with TITLE, DESCRIPTION and filtered BODY.
When STACKED is non-nil, add a Top N parameter.  DAILY is a daily evaluator."
  (declare (indent 4))
  `(deterred-indicator-define ,name :title ,title :description ,description
     :group "Transport" :daily ,daily
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key transport-sources :name "Transport sources"
       :options (eval (deterred-indicator-data--options "SELECT DISTINCT source FROM transport_trips ORDER BY source")))
      (deterred-indicator-param-completing-read-multiple
       :key transport-modes :name "Transport modes"
       :options (eval (deterred-indicator-data--options "SELECT DISTINCT transport FROM transport_trips ORDER BY transport")))
      (deterred-indicator-param-completing-read-multiple
       :key transport-routes :name "Routes"
       :options (eval (deterred-indicator-data--options "SELECT DISTINCT route FROM transport_trips ORDER BY route")))
      ,@(when stacked '((deterred-indicator-param-number :key transport-top :name "Top N"))))
     :body (let ((rows (deterred-transport-indicators--rows
                       start-date end-date transport-sources transport-modes transport-routes)))
             ,body)))

(deterred-transport-indicators--define transport-trips "Trips"
    "Counts imported trip records, including those with unknown fares.
Daily groups trips by local date and gives zero on days without trips."
    nil
  (deterred-indicator-data--bar (length rows))
  deterred-transport-indicators--daily-trips)

(deterred-transport-indicators--define transport-weekly-trips "Average weekly trips"
    "Multiplies the trip count by seven and divides by all calendar days,
including days without trips. Missing bounds use the first and last
matching trip dates."
    nil
  (deterred-indicator-data--average (length rows) start-date end-date (mapcar #'car rows) 7))

(deterred-transport-indicators--define transport-cost "Transport cost (RUB)"
    "Sums known fares in rubles for the range or each local date.
Missing fares can make the total incomplete. A period without any
known fares has an unknown cost."
    nil
  (let ((costs (delq nil (mapcar #'caddr rows))))
    (deterred-indicator-data--bar (when costs (apply #'+ costs))))
  deterred-transport-indicators--daily-cost)

(deterred-transport-indicators--define transport-average-fare "Average fare (RUB)"
    "Averages known fares in rubles per trip, excluding trips without
a recorded fare. Daily computes this average separately for each local
date and leaves dates without known fares blank."
    nil
  (let ((costs (delq nil (mapcar #'caddr rows))))
    (deterred-indicator-data--bar (when costs (/ (apply #'+ costs) (float (length costs))))))
  deterred-transport-indicators--daily-fare)

(deterred-transport-indicators--define transport-modes "Trips by transport"
    "Counts trips by transport mode regardless of fare. Combines modes
below the top N as Other."
    t
  (deterred-indicator-data--stack (mapcar (lambda (row) (list (cadr row) 1)) rows) transport-top))

(deterred-transport-indicators--define transport-cost-by-mode "Cost by transport (RUB)"
    "Sums known fares in rubles by transport mode and combines modes
below the top N as Other. Missing fares are skipped and the result is
unknown if no fare is recorded."
    t
  (let ((known (cl-loop for row in rows when (numberp (caddr row))
                        collect (list (cadr row) (caddr row)))))
    (if known (deterred-indicator-data--stack known transport-top)
      (deterred-indicator-data--bar nil))))

(deterred-transport-indicators--define transport-profile "Trips per interval"
    "Counts trips by time of day across the whole range, using the
registered location at each timestamp to determine local time.
Each trip counts once regardless of duration."
    nil
  (let ((db (deterred-db--init)))
    (deterred-indicator-data--event-timeline
     (mapcar (lambda (row)
               (list (car row) (deterred-locations-offset-at (car row) nil db))) rows)
     nil nil)))

(provide 'deterred-transport-indicators)
;;; deterred-transport-indicators.el ends here
