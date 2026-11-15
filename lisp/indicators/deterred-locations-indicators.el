;;; deterred-locations-indicators.el --- Registered-location indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Registration changes imply stays until the next change or query end.
;; These are inferred stays, not GPS tracking.  Unknown earlier history is
;; not attributed to any location.  Durations are expressed in 24-hour days.

;;; Code:

(require 'deterred-indicator-data)
(require 'deterred-locations)

(defun deterred-locations-indicators--known-p (end)
  "Return non-nil when location history is known at END, or now if nil."
  (caar (sqlite-select (deterred-db--init)
                       "SELECT 1 FROM location_times WHERE timestamp <= ? LIMIT 1"
                       (list (or end (floor (float-time)))))))

(defun deterred-locations-indicators--durations (start end locations)
  "Return registered stay durations for START, END and LOCATIONS.
START and END are inclusive widget timestamps; nil END means now.
LOCATIONS contains selected IDs, or nil for all.  Include the last
registration before START and carry it forward to the next change.
Return (NAME SECONDS) rows, or nil if no known stays match.  Unknown
history before the first registration is not assigned a location."
  (when (and start end (> start end)) (user-error "Start date is after end date"))
  (let* ((limit (if end (1+ end) (float-time)))
         (rows (sqlite-select
                (deterred-db--init)
                "SELECT l.id, l.name, t.timestamp FROM location_times t
                 JOIN location l ON l.id = t.location_id
                 WHERE t.timestamp < ? ORDER BY t.timestamp, l.id" (list limit)))
         values)
    (while rows
      (let* ((row (pop rows))
             (begin (max (nth 2 row) (or start (nth 2 row))))
             (finish (min limit (if rows (nth 2 (car rows)) limit))))
        (when (and (< begin finish) (or (not locations) (member (car row) locations)))
          (push (list (cadr row) (- finish begin)) values))))
    (nreverse values)))

(defun deterred-locations-indicators--snapshot (end)
  "Return the registered location at END, or now when END is nil.
Return an object result whose value is nil if location is unknown,
or an alist with these keys:
- `name': the registered location's display name;
- `utc-offset': its DST-adjusted offset east of UTC, in seconds.
Earlier Start date and duration filters do not affect this snapshot."
  (let* ((time (or end (floor (float-time))))
         (db (deterred-db--init)))
    (list :kind 'obj :value
          (when (deterred-locations-indicators--known-p time)
            (let ((location (deterred-locations-locate-at db time)))
              (list (cons 'name (alist-get 'name location))
                    (cons 'utc-offset (* 3600 (alist-get 'timezone location)))))))))

(defmacro deterred-locations-indicators--define (name title stacked &rest body)
  "Define a duration indicator NAME with TITLE and BODY.
When STACKED is non-nil, include a Top N parameter."
  (declare (indent 3))
  `(deterred-indicator-define ,name :title ,title :group "Locations"
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key locations-selected :name "Locations"
       :options (eval (deterred-indicator-data--options "SELECT name, id FROM location ORDER BY name")))
      ,@(when stacked '((deterred-indicator-param-number :key locations-top :name "Top N"))))
     :body (let ((rows (deterred-locations-indicators--durations
                       start-date end-date locations-selected)))
             (if (or rows (deterred-locations-indicators--known-p end-date))
                 (progn ,@body)
               (deterred-indicator-data--bar nil)))))

(deterred-locations-indicators--define locations-days "Time in selected locations (days)" nil
  (deterred-indicator-data--bar (/ (apply #'+ (mapcar #'cadr rows)) 86400.0)))

(deterred-locations-indicators--define locations-by-location "Time by location (days)" t
  (deterred-indicator-data--stack rows locations-top 86400))

(deterred-indicator-define locations-at-end
  :title "Location at period end" :group "Locations"
  :body (progn (ignore start-date) (deterred-locations-indicators--snapshot end-date)))

(provide 'deterred-locations-indicators)
;;; deterred-locations-indicators.el ends here
