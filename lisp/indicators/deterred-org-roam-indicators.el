;;; deterred-org-roam-indicators.el --- Org Roam indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; File-backed note counts from the imported Git history.  Creation is
;; excluded from revisions.  The stock at End date includes older notes;
;; incomplete tag removal/re-addition history is not used as a filter.

;;; Code:

(require 'deterred-indicator-data)

(defun deterred-org-roam-indicators--count (kind start end &optional daily)
  "Return a note-count bar for KIND between START and END.

KIND is `created', `revised', `deleted', or `stock'.  START and END
are optional inclusive Unix timestamps.  For `stock', ignore START
and use the current time when END is nil.

With DAILY, group creation, revision or deletion counts by calendar
date.  Otherwise return a bar with a numeric value."
  (if (eq kind 'stock)
      (setq start nil end (or end (time-convert nil 'integer)))
    (when (and start end (> start end))
      (user-error "Start date is after end date")))
  (let* ((column (pcase kind
                   ('created "n.timestamp")
                   ('revised "m.timestamp")
                   ('deleted "n.timestamp_deleted")
                   ('stock nil)
                   (_ (error "Unknown Org Roam count: %s" kind))))
         (query
          (if (eq kind 'stock)
              "SELECT count(*) FROM org_roam_node
               WHERE timestamp <= ?
                 AND (timestamp_deleted IS NULL OR timestamp_deleted > ?)"
            (concat "SELECT "
             (when daily (format "date(%s, 'unixepoch', 'localtime'), " column))
             (if (eq kind 'revised)
                 "count(DISTINCT n.id) FROM org_roam_node n
                  JOIN org_roam_node_modification m ON n.id = m.node_id
                  WHERE m.timestamp != n.timestamp"
               (format "count(*) FROM org_roam_node n WHERE %s IS NOT NULL" column))
             (when start (format " AND %s >= ?" column))
             (when end (format " AND %s <= ?" column))
             (when daily " GROUP BY 1"))))
         (values (if (eq kind 'stock) (list end end)
                   (append (when start (list start)) (when end (list end))))))
    (let ((rows (sqlite-select (deterred-db--init) query values)))
      (if daily (deterred-indicator-data--daily-rows rows 0 "notes")
        (list :kind 'bar :value (caar rows))))))

(defun deterred-org-roam-indicators--daily-created (start end)
  "Count notes created per day between START and END."
  (deterred-org-roam-indicators--count 'created start end t))

(defun deterred-org-roam-indicators--daily-revised (start end)
  "Count distinct notes revised per day between START and END."
  (deterred-org-roam-indicators--count 'revised start end t))

(defun deterred-org-roam-indicators--daily-deleted (start end)
  "Count notes deleted per day between START and END."
  (deterred-org-roam-indicators--count 'deleted start end t))

(defun deterred-org-roam-indicators--daily-stock (start end)
  "Count notes present at the end of each local day between START and END."
  (let* ((days (deterred-indicator--date-intervals start end "1d"))
         ;; Count older, still-open notes on the first date.  Subsequent
         ;; dates need only creation and deletion deltas.
         (changes (sqlite-select
                   (deterred-db--init)
                   "WITH spans AS (
                      SELECT max(timestamp, ?1) AS opened, timestamp_deleted AS closed
                      FROM org_roam_node WHERE timestamp <= ?2
                        AND (timestamp_deleted IS NULL
                             OR (timestamp_deleted >= ?1 AND timestamp_deleted > timestamp))
                    ), changes AS (
                      SELECT opened AS instant, 1 AS delta FROM spans UNION ALL
                      SELECT closed, -1 FROM spans WHERE closed <= ?2
                    )
                    SELECT date(instant, 'unixepoch', 'localtime'), sum(delta)
                    FROM changes GROUP BY 1 ORDER BY 1" (list start end)))
         (stock 0)
         rows)
    (dolist (day days)
      (let ((date (deterred-indicator-data--date (alist-get 'start-date day))))
        (when (equal date (caar changes)) (cl-incf stock (cadr (pop changes))))
        (push (list date stock) rows)))
    (deterred-indicator-data--daily-rows (nreverse rows) 0 "notes")))

(deterred-indicator-define org-roam-created
  :title "Notes created" :group "Org Roam"
  :description "Counts note files by the first addition of each file in imported
Git history. The commit's author date can differ from the writing date.
Days without additions count as zero."
  :daily deterred-org-roam-indicators--daily-created
  :body (deterred-org-roam-indicators--count 'created start-date end-date))

(deterred-indicator-define org-roam-revised
  :title "Notes revised" :group "Org Roam"
  :description "Counts distinct notes modified in Git, excluding changes at
the creation timestamp. Daily counts each note once per day, so adding the
daily counts can exceed the number of distinct notes revised in the period."
  :daily deterred-org-roam-indicators--daily-revised
  :body (deterred-org-roam-indicators--count 'revised start-date end-date))

(deterred-indicator-define org-roam-deleted
  :title "Notes deleted" :group "Org Roam"
  :description "Counts note files by the deletion date recorded in imported Git
history. Each file has a single stored deletion timestamp. Days without
recorded deletions count as zero."
  :daily deterred-org-roam-indicators--daily-deleted
  :body (deterred-org-roam-indicators--count 'deleted start-date end-date))

(deterred-indicator-define org-roam-stock
  :title "Notes at period end" :group "Org Roam"
  :description "Counts notes created by the end date with no recorded deletion
by then, including notes created before the start date. Daily reports the
count at the end of each local day, carrying it forward on unchanged days."
  :daily deterred-org-roam-indicators--daily-stock :daily-title "Notes at day end"
  :body (deterred-org-roam-indicators--count 'stock start-date end-date))

(provide 'deterred-org-roam-indicators)
;;; deterred-org-roam-indicators.el ends here
