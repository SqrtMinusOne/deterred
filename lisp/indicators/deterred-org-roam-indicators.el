;;; deterred-org-roam-indicators.el --- Org Roam indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; File-backed note counts from the imported Git history.  Creation is
;; excluded from revisions.  The stock at End date includes older notes;
;; incomplete tag removal/re-addition history is not used as a filter.

;;; Code:

(require 'deterred-db)
(require 'deterred-indicator)

(defun deterred-org-roam-indicators--count (kind start end)
  "Return a note-count bar for KIND between START and END.

KIND is `created', `revised', `deleted', or `stock'.  START and END
are optional inclusive Unix timestamps.  For `stock', ignore START
and use the current time when END is nil.

Return a plist with `:kind' `bar' and numeric `:value'."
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
            (concat
             (if (eq kind 'revised)
                 "SELECT count(DISTINCT n.id) FROM org_roam_node n
                  JOIN org_roam_node_modification m ON n.id = m.node_id
                  WHERE m.timestamp != n.timestamp"
               (format "SELECT count(*) FROM org_roam_node n WHERE %s IS NOT NULL" column))
             (when start (format " AND %s >= ?" column))
             (when end (format " AND %s <= ?" column)))))
         (values (if (eq kind 'stock) (list end end)
                   (append (when start (list start)) (when end (list end))))))
    (list :kind 'bar :value (caar (sqlite-select (deterred-db--init) query values)))))

(deterred-indicator-define org-roam-created
  :title "Notes created" :group "Org Roam"
  :body (deterred-org-roam-indicators--count 'created start-date end-date))

(deterred-indicator-define org-roam-revised
  :title "Notes revised" :group "Org Roam"
  :body (deterred-org-roam-indicators--count 'revised start-date end-date))

(deterred-indicator-define org-roam-deleted
  :title "Notes deleted" :group "Org Roam"
  :body (deterred-org-roam-indicators--count 'deleted start-date end-date))

(deterred-indicator-define org-roam-stock
  :title "Notes at period end" :group "Org Roam"
  :body (deterred-org-roam-indicators--count 'stock start-date end-date))

(provide 'deterred-org-roam-indicators)
;;; deterred-org-roam-indicators.el ends here
