;;; deterred-digikam-indicators.el --- digiKam indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Count imported photos and their resolved album/historical locations.
;; Camera timestamps prefer creation time, with modification as fallback.
;; Locations are inferred metadata rather than precise GPS observations.
;; Weekly photo rates are seven times the count divided by every calendar
;; date in the selected or inferred range, including days without photos.

;;; Code:

(require 'deterred-indicator-data)
(require 'deterred-locations)

(defun deterred-digikam-indicators--rows (start end cameras albums locations &optional daily)
  "Return photos selected by START, END, CAMERAS, ALBUMS and LOCATIONS.
Each row is (TIMESTAMP CAMERA LOCATION-NAME).  ALBUMS and LOCATIONS
contain IDs; empty filter lists select all values.  Unknown camera
and location metadata is represented by the string Unknown.  With
DAILY, return photo counts per local date."
  (let ((where (deterred-indicator-data--where
                start end "p.timestamp"
                (list (cons "p.camera" cameras) (cons "p.album_id" albums)
                      (cons "p.location_id" locations)))))
    (sqlite-select
     (deterred-db--init)
     (concat "SELECT "
             (if daily "date(p.timestamp, 'unixepoch', 'localtime'), count(*)"
               "p.timestamp, COALESCE(NULLIF(p.camera, ''), 'Unknown'), COALESCE(l.name, 'Unknown')")
             " FROM digikam_photo_with_location p"
             (unless daily " LEFT JOIN location l ON l.id = p.location_id")
             " WHERE 1 = 1" (car where)
             (if daily " GROUP BY 1" " ORDER BY p.timestamp")) (cdr where))))

(defun deterred-digikam-indicators--daily-photos (start end cameras albums locations)
  "Count photos per day from START to END with CAMERAS, ALBUMS and LOCATIONS."
  (deterred-indicator-data--daily-rows
   (deterred-digikam-indicators--rows start end cameras albums locations t) 0 "photos"))

(defmacro deterred-digikam-indicators--define (name title stacked body &optional daily)
  "Define digiKam indicator NAME with TITLE and BODY.
When STACKED is non-nil, add a Top N parameter for its composition.
DAILY is an optional daily evaluator."
  (declare (indent 3))
  `(deterred-indicator-define ,name :title ,title :group "digiKam" :daily ,daily
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key digikam-cameras :name "Cameras"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT camera FROM digikam_photo WHERE camera IS NOT NULL ORDER BY camera")))
      (deterred-indicator-param-completing-read-multiple
       :key digikam-albums :name "Albums"
       :options (eval (deterred-indicator-data--options "SELECT path, id FROM digikam_album ORDER BY path")))
      (deterred-indicator-param-completing-read-multiple
       :key digikam-locations :name "Locations"
       :options (eval (deterred-indicator-data--options "SELECT name, id FROM location ORDER BY name")))
      ,@(when stacked '((deterred-indicator-param-number :key digikam-top :name "Top N"))))
     :body (let ((rows (deterred-digikam-indicators--rows
                       start-date end-date digikam-cameras digikam-albums digikam-locations)))
             ,body)))

(deterred-digikam-indicators--define digikam-photos "Photos" nil
  (deterred-indicator-data--bar (length rows))
  deterred-digikam-indicators--daily-photos)

(deterred-digikam-indicators--define digikam-weekly-photos "Average weekly photos" nil
  (deterred-indicator-data--average (length rows) start-date end-date (mapcar #'car rows) 7))

(deterred-digikam-indicators--define digikam-cameras "Photos by camera" t
  (deterred-indicator-data--stack (mapcar (lambda (row) (list (cadr row) 1)) rows) digikam-top))

(deterred-digikam-indicators--define digikam-locations "Photos by location" t
  (deterred-indicator-data--stack (mapcar (lambda (row) (list (caddr row) 1)) rows) digikam-top))

(deterred-digikam-indicators--define digikam-profile "Photos per interval" nil
  (let ((db (deterred-db--init)))
    (deterred-indicator-data--event-timeline
     (mapcar (lambda (row)
               (list (car row) (deterred-locations-offset-at (car row) nil db))) rows)
     nil nil)))

(provide 'deterred-digikam-indicators)
;;; deterred-digikam-indicators.el ends here
