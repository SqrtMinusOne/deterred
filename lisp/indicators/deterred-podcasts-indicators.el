;;; deterred-podcasts-indicators.el --- Podcast indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; AntennaPod retains a cumulative snapshot per episode.  Date filters use
;; last-played time; recorded hours may include listening in earlier periods.
;; Weekly episode rates count played snapshots, including partially played
;; episodes, over all dates in the selected or inferred range.
;; Loading this file only registers indicator definitions.

;;; Code:

(require 'deterred-indicator-data)

(defun deterred-podcasts-indicators--query (select start end feeds languages &optional group)
  "Select played episode snapshots by last-played date, feed and language.
SELECT and GROUP are SQL expressions supplied by the indicator."
  (deterred-indicator-data--range start end nil)
  (deterred-db-select-template
   (deterred-db--init)
   (concat "SELECT " select "
            FROM podcasts_listened pl JOIN podcasts_feed pf ON pf.id = pl.feed_id
            WHERE pl.played_duration > 0
            [[AND pl.timestamp >= :start]] [[AND pl.timestamp <= :end]]
            [[AND pl.feed_id IN :feeds]]
            [[AND coalesce(nullif(pf.language, ''), 'Unknown') IN :languages]]"
           (when group (concat " GROUP BY " group)))
   `((:start . ,start) (:end . ,end) (:feeds . ,feeds) (:languages . ,languages))))

(defun deterred-podcasts-indicators--result
    (kind start end feeds languages &optional top)
  "Return podcast result KIND for START, END, FEEDS and LANGUAGES.
FEEDS contains feed IDs.  Dates select episodes by last-played time.
TOP limits breakdowns.  Return an indicator result plist containing
hours, a count of played episodes, or an alist of category hours.
KIND `weekly-episodes' averages played episodes over all calendar dates
in the selected or inferred range, including dates without listening."
  (let* ((dimension (pcase kind
                      ('feed "pf.title || ' (' || pf.id || ')'")
                      ('language "coalesce(nullif(pf.language, ''), 'Unknown')")))
         (rows (deterred-podcasts-indicators--query
                (if dimension (concat dimension ", sum(pl.played_duration)")
                  (pcase kind
                    ('episodes "count(*)")
                    ('weekly-episodes "count(*), min(pl.timestamp), max(pl.timestamp)")
                    (_ "coalesce(sum(pl.played_duration), 0)")))
                start end feeds languages dimension)))
    (if dimension (deterred-indicator-data--stack rows top 3600.0)
      (if (eq kind 'weekly-episodes)
          (deterred-indicator-data--average
           (caar rows) start end (delq nil (cdar rows)) 7)
        (deterred-indicator-data--bar
         (if (eq kind 'episodes) (caar rows) (/ (caar rows) 3600.0)))))))

(defun deterred-podcasts-indicators--daily-hours (start end feeds languages)
  "Attribute cumulative recorded episode hours to the last-played date."
  (deterred-indicator-data--daily-rows
   (deterred-podcasts-indicators--query
    "date(pl.timestamp, 'unixepoch', 'localtime'), sum(pl.played_duration) / 3600.0"
    start end feeds languages "1")
   0 "hours"))

(defun deterred-podcasts-indicators--daily-episodes (start end feeds languages)
  "Count played episode snapshots, including partial plays, by last-played date."
  (deterred-indicator-data--daily-rows
   (deterred-podcasts-indicators--query
    "date(pl.timestamp, 'unixepoch', 'localtime'), count(*)"
    start end feeds languages "1")
   0 "episodes"))

(defmacro deterred-podcasts-indicators--define (name title description kind &optional stacked)
  "Define podcast indicator NAME with TITLE, DESCRIPTION and KIND.
With STACKED, expose the Top N parameter."
  `(deterred-indicator-define ,name
     :title ,title :description ,description :group "Podcasts"
     ,@(pcase kind
         ('hours '(:daily deterred-podcasts-indicators--daily-hours
                   :daily-title "Recorded podcast hours by last-played date"))
         ('episodes '(:daily deterred-podcasts-indicators--daily-episodes
                      :daily-title "Played episodes by last-played date")))
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key podcasts-feeds :name "Feeds"
       :options (eval (deterred-indicator-data--options
                       "SELECT title || ' (' || id || ')', id FROM podcasts_feed ORDER BY title, id")))
      (deterred-indicator-param-completing-read-multiple
       :key podcasts-languages :name "Languages"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT coalesce(nullif(language, ''), 'Unknown') FROM podcasts_feed ORDER BY 1")))
      ,@(when stacked
          '((deterred-indicator-param-number :key podcasts-top :name "Top N"))))
     :body (deterred-podcasts-indicators--result
            ',kind start-date end-date podcasts-feeds podcasts-languages
            ,(when stacked 'podcasts-top))))

(deterred-podcasts-indicators--define podcasts-hours "Recorded podcast time (hours)"
  "Sums the cumulative hours AntennaPod recorded for episodes last played
in the range. Daily attributes all hours to each episode's local
last-played date, including time spent listening earlier."
  hours)
(deterred-podcasts-indicators--define podcasts-feeds "Podcast time by feed"
  "Sums cumulative listening hours by feed ID for episodes last played in
the range. Totals can include listening before the range. Feeds below
the top N are grouped as Other."
  feed t)
(deterred-podcasts-indicators--define podcasts-languages "Podcast time by language"
  "Sums cumulative hours, including earlier listening, by feed language
for episodes last played in the range. Missing languages count as
Unknown. Languages below the top N are grouped as Other."
  language t)
(deterred-podcasts-indicators--define podcasts-episodes "Played episodes"
  "Counts each episode with positive recorded listening time once,
including partially played episodes. The range and Daily counts use the
local last-played date, so a replay can move an episode to a later
date."
  episodes)
(deterred-podcasts-indicators--define podcasts-weekly-episodes "Average episodes per week"
  "Averages episodes per day by last-played date and multiplies by seven.
Partial plays and inactive days count. The rate is unknown if missing
dates cannot be inferred from plays."
  weekly-episodes)

(provide 'deterred-podcasts-indicators)
;;; deterred-podcasts-indicators.el ends here
