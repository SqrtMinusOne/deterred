;;; deterred-mpd-indicators.el --- MPD indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Listening time estimates use the full song duration for each recorded
;; play.  The occupancy profile unions [playback start, start + duration)
;; spans; it cannot recover pauses, skips, or actual listening duration.
;; Loading this file only registers indicator definitions.

;;; Code:

(require 'deterred-indicator-data)

(defun deterred-mpd-indicators--query
    (select start end artists albums hostnames &optional group spans)
  "Select MPD data with SELECT between START and END.
ARTISTS, ALBUMS and HOSTNAMES are optional selections.  ALBUMS uses
the combined album/artist label.  GROUP is an optional SQL grouping
expression.  With SPANS, include overlapping estimated listening
spans instead of selecting plays by their start.  Return SQL rows."
  (deterred-indicator-data--range start end nil)
  (deterred-db-select-template
   (deterred-db--init)
   (concat "SELECT " select " FROM mpd_song_listened msl
     JOIN mpd_song ms ON ms.id = msl.mpd_song_id
     WHERE ms.duration > 0 AND msl.timestamp IS NOT NULL"
           (if spans
               " [[AND msl.timestamp + ms.duration > :start]]"
             " [[AND msl.timestamp >= :start]]")
           " [[AND msl.timestamp <= :end]]
     [[AND ms.album_artist IN :artists]]
     [[AND ms.album || ' (' || ms.album_artist || ')' IN :albums]]
     [[AND msl.hostname IN :hostnames]]"
           (when group (concat " GROUP BY " group)))
   `((:start . ,start) (:end . ,end) (:artists . ,artists)
     (:albums . ,albums) (:hostnames . ,hostnames))))

(defun deterred-mpd-indicators--result
    (kind start end artists albums hostnames &optional top)
  "Return MPD result KIND for dates and filter selections.
START, END, ARTISTS, ALBUMS and HOSTNAMES follow
`deterred-mpd-indicators--query'.  TOP limits stacked categories.
For `daily-hours', divide estimated hours by every selected or inferred
calendar date, including dates without plays.
Return a result plist accepted by `deterred-indicator-define'."
  (pcase kind
    ('hours
     (deterred-indicator-data--bar
      (/ (caar (deterred-mpd-indicators--query
                "coalesce(sum(ms.duration), 0)" start end artists albums hostnames))
         3600.0)))
    ('daily-hours
     (let ((row (car (deterred-mpd-indicators--query
                       "coalesce(sum(ms.duration), 0), min(msl.timestamp), max(msl.timestamp)"
                       start end artists albums hostnames))))
       (deterred-indicator-data--average
        (/ (car row) 3600.0) start end (delq nil (cdr row)))))
    ('profile
     (deterred-indicator-data--occupancy
      (deterred-mpd-indicators--query
       "msl.timestamp, msl.timestamp + ms.duration"
       start end artists albums hostnames nil t)
      start end))
    (_
     (let ((dimension
            (pcase kind
              ('artist "coalesce(nullif(ms.album_artist, ''), 'Unknown')")
              ('album "ms.album || ' (' || ms.album_artist || ')'")
              ('decade "CASE WHEN ms.year BETWEEN 1000 AND 9999
                          THEN cast(ms.year / 10 * 10 AS TEXT) || 's'
                          ELSE 'Unknown' END")
              (_ (error "Unknown MPD indicator kind: %s" kind)))))
       (deterred-indicator-data--stack
        (deterred-mpd-indicators--query
         (concat dimension ", sum(ms.duration)")
         start end artists albums hostnames dimension)
        top 3600.0)))))

(defun deterred-mpd-indicators--daily-hours (start end artists albums hostnames)
  "Sum estimated track hours on each playback start date."
  (deterred-indicator-data--daily-rows
   (deterred-mpd-indicators--query
    "date(msl.timestamp, 'unixepoch', 'localtime'), sum(ms.duration) / 3600.0"
    start end artists albums hostnames "1")
   0 "hours"))

(defmacro deterred-mpd-indicators--define (name title description kind &optional stacked)
  "Define MPD indicator NAME with TITLE, DESCRIPTION and result KIND.
With STACKED, expose the Top N parameter."
  `(deterred-indicator-define ,name
     :title ,title :description ,description :group "MPD"
     ,@(when (eq kind 'hours) '(:daily deterred-mpd-indicators--daily-hours))
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key mpd-artists :name "Album artists"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT album_artist FROM mpd_song ORDER BY album_artist")))
      (deterred-indicator-param-completing-read-multiple
       :key mpd-albums :name "Albums"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT album || ' (' || album_artist || ')' FROM mpd_song ORDER BY 1")))
      (deterred-indicator-param-completing-read-multiple
       :key mpd-hostnames :name "Hostnames"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT hostname FROM mpd_song_listened WHERE hostname IS NOT NULL ORDER BY hostname")))
      ,@(when stacked
          '((deterred-indicator-param-number :key mpd-top :name "Top N"))))
     :body (deterred-mpd-indicators--result
            ',kind start-date end-date mpd-artists mpd-albums mpd-hostnames
            ,(when stacked 'mpd-top))))

(deterred-mpd-indicators--define mpd-hours "Estimated listening time (hours)"
  "Sums full track durations in hours for plays starting in the range,
ignoring pauses and skips. Daily assigns each play to its local start
date and gives zero for days without plays."
  hours)
(deterred-mpd-indicators--define mpd-daily-hours "Average daily listening time (hours)"
  "Divides full track hours for plays starting in the range by all
calendar days, including silent days. Missing bounds use the first and
last matching play dates. The average is unknown if the range cannot be
determined."
  daily-hours)
(deterred-mpd-indicators--define mpd-artists "Listening time by artist"
  "Sums full track durations in hours by album artist for plays starting
in the range. Missing album artists count as Unknown. Artists below the
top N are grouped as Other."
  artist t)
(deterred-mpd-indicators--define mpd-albums "Listening time by album"
  "Sums full track durations in hours for plays starting in the range. The
album title and album artist together identify each album. Albums below
the top N are grouped as Other."
  album t)
(deterred-mpd-indicators--define mpd-decades "Listening time by release decade"
  "Sums full track durations in hours by release decade for plays starting
in the range. Missing years and years outside 1000–9999 count as
Unknown. Decades below the top N are grouped as Other."
  decade t)
(deterred-mpd-indicators--define mpd-profile "Listening time per interval"
  "Shows the mean fraction of each local minute covered by estimated
playback across all days in the range. Each play spans its full track
duration. Overlapping plays count once, including plays that started
before the range."
  profile)

(provide 'deterred-mpd-indicators)
;;; deterred-mpd-indicators.el ends here
