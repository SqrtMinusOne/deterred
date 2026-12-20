;;; deterred-read-it-later-indicators.el --- Read-it-later indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Only archived articles are imported.  Wallabag uses archive timestamps;
;; Readeck uses bookmark update timestamps, which are a proxy for reading.
;; Languages belong to hosts, not individual articles.  Loading this file
;; only registers indicator definitions.

;;; Code:

(require 'deterred-indicator-data)

(defun deterred-read-it-later-indicators--result
    (kind start end websites providers languages &optional top daily)
  "Return read-it-later result KIND for dates and filter selections.
START and END select stored read/archive timestamps; WEBSITES,
PROVIDERS and LANGUAGES select hosts, importers and host languages.
TOP limits breakdowns.  Return an indicator result plist: article
count, category counts, mean delay in days, or archive-event timeline.
The `daily-articles' rate divides by every selected or inferred calendar
date, including dates without archived articles.  With DAILY, group
an article count or mean delay by local archive date."
  (deterred-indicator-data--range start end nil)
  (let* ((dimension (pcase kind
                      ('website "a.host")
                      ('language "coalesce(nullif(h.language, ''), 'Unknown')")))
         (select (cond
                  (dimension (concat dimension ", count(*)"))
                  ((eq kind 'delay)
                   "avg(CASE WHEN a.created_at > 0 AND a.read_at >= a.created_at
                         THEN (a.read_at - a.created_at) / 86400.0 END)")
                  ((eq kind 'profile) "a.read_at")
                  ((eq kind 'daily-articles) "count(*), min(a.read_at), max(a.read_at)")
                  (t "count(*)")))
         (rows
          (deterred-db-select-template
           (deterred-db--init)
           (concat "SELECT " (when daily "date(a.read_at, 'unixepoch', 'localtime'), ")
                   select " FROM read_it_later_article a
                   LEFT JOIN read_it_later_host h ON h.host = a.host
                   WHERE 1 = 1 [[AND a.read_at >= :start]] [[AND a.read_at <= :end]]
                   [[AND a.host IN :websites]] [[AND a.provider IN :providers]]
                   [[AND coalesce(nullif(h.language, ''), 'Unknown') IN :languages]]"
                   (cond (daily " GROUP BY 1")
                         (dimension (concat " GROUP BY " dimension))))
           `((:start . ,start) (:end . ,end) (:websites . ,websites)
             (:providers . ,providers) (:languages . ,languages)))))
    (cond (daily (deterred-indicator-data--daily-rows
                  rows (when (eq kind 'articles) 0) (if (eq kind 'delay) "days" "articles")))
          (dimension (deterred-indicator-data--stack rows top))
          ((eq kind 'profile)
           (deterred-indicator-data--event-timeline (mapcar #'car rows) start end))
          ((eq kind 'daily-articles)
           (deterred-indicator-data--average (caar rows) start end (delq nil (cdar rows))))
          (t (deterred-indicator-data--bar (caar rows))))))

(defun deterred-read-it-later-indicators--daily-count (start end websites providers languages)
  "Count archived articles per day between START and END.
Filter by WEBSITES, PROVIDERS and LANGUAGES."
  (deterred-read-it-later-indicators--result 'articles start end websites providers languages nil t))

(defun deterred-read-it-later-indicators--daily-delay (start end websites providers languages)
  "Average valid archive delays per day between START and END.
Filter by WEBSITES, PROVIDERS and LANGUAGES."
  (deterred-read-it-later-indicators--result 'delay start end websites providers languages nil t))

(defmacro deterred-read-it-later-indicators--define (name title description kind &optional stacked daily)
  "Define read-it-later indicator NAME with TITLE, DESCRIPTION and KIND.
With STACKED, expose the Top N parameter.  DAILY is a daily evaluator."
  `(deterred-indicator-define ,name
     :title ,title :description ,description :group "Read It Later" :daily ,daily
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key read-it-later-websites :name "Websites"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT host FROM read_it_later_article ORDER BY host")))
      (deterred-indicator-param-completing-read-multiple
       :key read-it-later-providers :name "Providers"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT provider FROM read_it_later_article WHERE provider IS NOT NULL ORDER BY provider")))
      (deterred-indicator-param-completing-read-multiple
       :key read-it-later-languages :name "Host languages"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT coalesce(nullif(h.language, ''), 'Unknown')
                        FROM read_it_later_article a LEFT JOIN read_it_later_host h ON h.host = a.host ORDER BY 1")))
      ,@(when stacked
          '((deterred-indicator-param-number :key read-it-later-top :name "Top N"))))
     :body (deterred-read-it-later-indicators--result
            ',kind start-date end-date read-it-later-websites read-it-later-providers
            read-it-later-languages ,(when stacked 'read-it-later-top))))

(deterred-read-it-later-indicators--define read-it-later-articles "Articles read"
  "Counts archived articles over the range or per local day, with zero on
days without matches. Wallabag supplies the archive time. Readeck uses
the bookmark update time as a proxy for reading."
  articles nil deterred-read-it-later-indicators--daily-count)
(deterred-read-it-later-indicators--define read-it-later-daily-articles "Average daily articles archived"
  "Divides the archived article count by all calendar days in the range,
including inactive days. Dates use Wallabag archive times or Readeck
bookmark updates as a proxy. The average is unknown if missing bounds
cannot be inferred from matching articles."
  daily-articles)
(deterred-read-it-later-indicators--define read-it-later-websites "Articles by website"
  "Counts archived articles by website host. The range uses Wallabag
archive times or Readeck bookmark updates as a proxy for reading. Hosts
below the top N are grouped as Other."
  website t)
(deterred-read-it-later-indicators--define read-it-later-languages "Articles by language"
  "Counts archived articles by the language assigned to their website,
with missing languages grouped as Unknown. Dates use Wallabag archive
times or Readeck bookmark updates as a proxy for reading. Languages
below the top N are grouped as Other."
  language t)
(deterred-read-it-later-indicators--define read-it-later-delay "Save-to-read delay (days)"
  "Averages days from saving to the Wallabag archive time or the Readeck
bookmark update used as a proxy. Daily groups delays by that later
event’s local date. The mean is unknown if no articles have a positive
save timestamp and a nonnegative delay."
  delay nil deterred-read-it-later-indicators--daily-delay)
(deterred-read-it-later-indicators--define read-it-later-profile "Archive events per interval"
  "Totals archived articles by local time of day across all selected
dates. Event times use Wallabag archives or Readeck bookmark updates as
a proxy for reading."
  profile)

(provide 'deterred-read-it-later-indicators)
;;; deterred-read-it-later-indicators.el ends here
