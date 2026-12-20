;;; deterred-wakatime-indicators.el --- WakaTime indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Daily summary totals and heartbeat-derived occupancy are separate
;; datasets and need not agree.  Calendar averages include inactive dates.
;; Folder attribution uses the longest selected literal path prefix.

;;; Code:

(require 'deterred-indicator-data)

(defun deterred-wakatime-indicators--records (start end projects &optional dimension)
  "Return daily summary rows matching START, END, PROJECTS and DIMENSION.

START and END are optional inclusive Unix timestamps.  PROJECTS is a
list of stored project IDs; nil selects all projects.  DIMENSION is
nil, `language', or `editor'.  Each row contains:
- TIMESTAMP: stored daily summary timestamp;
- SECONDS: the daily total;
- NAME: project, language, or editor name;
- ROOT: the project's root directory, or nil."
  (let* ((table (pcase dimension
                  ('nil "wakatime_grand_total")
                  ('language "wakatime_languages")
                  ('editor "wakatime_editors")
                  (_ (error "Unknown WakaTime dimension: %s" dimension))))
         (name (if dimension "s.name" "p.name"))
         (where (deterred-indicator-data--where
                 start end "s.timestamp" (list (cons "s.project_id" projects)))))
    (sqlite-select
     (deterred-db--init)
     (concat (format "SELECT s.timestamp, s.total_seconds, %s, p.project_root
                      FROM %s s JOIN wakatime_projects p ON p.id = s.project_id
                      WHERE 1 = 1" name table)
             (car where))
     (cdr where))))

(defun deterred-wakatime-indicators--hours (rows)
  "Return the total hours in daily summary ROWS."
  (/ (apply #'+ (mapcar #'cadr rows)) 3600.0))

(defun deterred-wakatime-indicators--folder-options ()
  "Return stored project roots and their parent directories as choices."
  (let (folders)
    (dolist (path (deterred-indicator-data--options
                  "SELECT DISTINCT project_root FROM wakatime_projects
                   WHERE project_root IS NOT NULL AND project_root != ''"))
      (let ((folder (directory-file-name path)))
        (while (and folder (not (member folder '("" "/" "."))))
          (push folder folders)
          (let ((parent (file-name-directory folder)))
            (setq folder (when parent (directory-file-name parent)))))))
    (sort (delete-dups folders) #'string<)))

(defun deterred-wakatime-indicators--folders (rows folders top)
  "Return a stacked-hours result attributing ROWS to FOLDERS.

Match each project root against the longest selected prefix in
FOLDERS.  Retain unmatched rows as Other, then limit the breakdown
to TOP categories using `deterred-indicator-data--stack'."
  (let ((folders (sort (copy-sequence folders)
                       (lambda (a b) (> (length a) (length b))))))
    (deterred-indicator-data--stack
     (mapcar (lambda (row)
               (list (or (and (nth 3 row)
                              (seq-find (lambda (folder) (string-prefix-p folder (nth 3 row)))
                                        folders))
                         "Other")
                     (cadr row)))
             rows)
     top 3600.0)))

(defun deterred-wakatime-indicators--profile (start end projects)
  "Return mean coding occupancy for START, END and selected PROJECTS.

Union overlapping heartbeat-derived spans before measuring clock
coverage.  Every calendar date contributes, including inactive dates.
Return a `timeline' result with fractions and `:aggregate' `mean'."
  (when (and start end (> start end))
    (user-error "Start date is after end date"))
  (let ((spans (sqlite-select
                (deterred-db--init)
                (concat "SELECT start_timestamp, end_timestamp FROM wakatime_item
                         WHERE end_timestamp > start_timestamp"
                        (when start " AND end_timestamp > ?")
                        (when end " AND start_timestamp <= ?")
                        (deterred-indicator-data--in "project_id" projects))
                (append (when start (list start)) (when end (list end)) projects))))
    (deterred-indicator-data--occupancy spans start end)))

(defun deterred-wakatime-indicators--daily (start end projects)
  "Read daily summary hours for PROJECTS from START through END."
  (let ((where (deterred-indicator-data--where
                start end "s.timestamp" (list (cons "s.project_id" projects)))))
    (deterred-indicator-data--daily-rows
     (sqlite-select
      (deterred-db--init)
      (concat "SELECT date(s.timestamp, 'unixepoch', 'localtime'), SUM(s.total_seconds) / 3600.0
               FROM wakatime_grand_total s JOIN wakatime_projects p ON p.id = s.project_id
               WHERE 1=1" (car where) " GROUP BY 1 ORDER BY 1")
      (cdr where))
     0 "hours")))

(defmacro deterred-wakatime-indicators--define (name title description body &optional top folders daily)
  "Define WakaTime indicator NAME with TITLE, DESCRIPTION and BODY.
TOP adds a category-limit selector; FOLDERS adds folder selection."
  (declare (indent 3))
  `(deterred-indicator-define ,name
     :title ,title :description ,description :group "WakaTime" :daily ,daily
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key wakatime-projects :name "Coding projects"
       :options (eval (deterred-indicator-data--options
                       "SELECT name, id FROM wakatime_projects ORDER BY name, id")))
      ,@(when top '((deterred-indicator-param-number :key wakatime-top :name "Top N coding categories")))
      ,@(when folders '((deterred-indicator-param-completing-read-multiple
                         :key wakatime-folders :name "Coding folders"
                         :options (eval (deterred-wakatime-indicators--folder-options))))))
     :body ,body))

(deterred-wakatime-indicators--define wakatime-hours "Coding time (hours)"
    "Sums the daily project totals reported by WakaTime and converts seconds
to hours. Missing summaries contribute zero. Project totals can differ
from time inferred from heartbeats."
  (deterred-indicator-data--bar
   (deterred-wakatime-indicators--hours
    (deterred-wakatime-indicators--records start-date end-date wakatime-projects)))
  nil nil deterred-wakatime-indicators--daily)

(deterred-wakatime-indicators--define wakatime-daily-hours "Average daily coding time (hours)"
    "Divides hours from the selected projects' daily summaries by the number
of calendar days. Inactive dates and dates with missing summaries both
contribute zero hours."
  (let* ((rows (deterred-wakatime-indicators--records start-date end-date wakatime-projects))
         (days (deterred-indicator-data--days start-date end-date (mapcar #'car rows))))
    (deterred-indicator-data--bar
     (when (and days (> days 0)) (/ (deterred-wakatime-indicators--hours rows) days)))))

(deterred-wakatime-indicators--define wakatime-projects "Coding time by project"
    "Sums coding hours from daily project summaries by stored project name.
Combines projects below the top N as Other."
  (deterred-indicator-data--stack
   (mapcar (lambda (row) (list (nth 2 row) (cadr row)))
           (deterred-wakatime-indicators--records start-date end-date wakatime-projects))
   wakatime-top 3600.0) t)

(deterred-wakatime-indicators--define wakatime-languages "Coding time by language"
    "Sums the hours WakaTime attributed to each language across the selected
projects' daily summaries. Combines languages below the top N as Other."
  (deterred-indicator-data--stack
   (mapcar (lambda (row) (list (nth 2 row) (cadr row)))
           (deterred-wakatime-indicators--records start-date end-date wakatime-projects 'language))
   wakatime-top 3600.0) t)

(deterred-wakatime-indicators--define wakatime-editors "Coding time by editor"
    "Sums the hours WakaTime attributed to each editor across the selected
projects' daily summaries. Combines editors below the top N as Other."
  (deterred-indicator-data--stack
   (mapcar (lambda (row) (list (nth 2 row) (cadr row)))
           (deterred-wakatime-indicators--records start-date end-date wakatime-projects 'editor))
   wakatime-top 3600.0) t)

(deterred-wakatime-indicators--define wakatime-folders "Coding time by folder"
    "Assigns each project's daily hours to the longest selected literal prefix
of its stored root path. Each project counts once. Missing or unmatched
roots fall under Other, including all projects when no folders are selected."
  (deterred-wakatime-indicators--folders
   (deterred-wakatime-indicators--records start-date end-date wakatime-projects)
   wakatime-folders wakatime-top) t t)

(deterred-wakatime-indicators--define wakatime-profile "Coding occupancy per interval"
    "Reports the mean fraction of each local clock minute covered by coding
spans inferred from heartbeats. Merges overlapping spans and includes days
without records as zero. Coverage can differ from WakaTime's daily summaries."
  (deterred-wakatime-indicators--profile start-date end-date wakatime-projects))

(provide 'deterred-wakatime-indicators)
;;; deterred-wakatime-indicators.el ends here
