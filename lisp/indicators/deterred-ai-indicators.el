;;; deterred-ai-indicators.el --- AI usage indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Imported usage only: these definitions never import logs or refresh prices.
;; Effective usage excludes daily Claude estimates superseded by observations.
;; Costs are known stored prices, not invoices.  Token totals use total_tokens
;; without adding reasoning tokens again.  Recorded diffs need not survive.

;;; Code:

(require 'deterred-ai)
(require 'deterred-indicator-data)

(defun deterred-ai-indicators--options (kind)
  "Return completion options for AI filter KIND."
  (deterred-indicator-data--options
   (if (eq kind 'project)
       "SELECT name || ' [' || id || ']', id FROM wakatime_projects
        WHERE id IN (SELECT project_id FROM ai_usage_effective) ORDER BY name, id"
     (let ((column (alist-get kind '((provider . "provider") (model . "model_name")
                                    (hostname . "hostname") (quality . "data_quality")))))
       (unless column (error "Unknown AI filter: %s" kind))
       (format "SELECT DISTINCT %s FROM ai_usage_effective WHERE %s IS NOT NULL ORDER BY %s"
               column column column)))))

(defun deterred-ai-indicators--midnight (date)
  "Return ISO DATE's midnight in `deterred-ai-time-zone' as Unix seconds."
  (let ((decoded (parse-time-string date)))
    (time-convert (encode-time 0 0 0 (nth 3 decoded) (nth 4 decoded)
                              (nth 5 decoded) deterred-ai-time-zone) 'integer)))

(defun deterred-ai-indicators--where (start end providers models hosts projects qualities)
  "Return (SQL . BINDINGS) for the requested AI usage filters.
START and END select stored usage dates, falling back to timestamps in
`deterred-ai-time-zone' only for records without a stored date.  Other
arguments are selected values; empty lists impose no restriction."
  (when (and start end (> start end)) (user-error "Start date is after end date"))
  (let ((where (deterred-indicator-data--where
                nil nil "u.timestamp"
                `(("u.provider" . ,providers) ("u.model_name" . ,models)
                  ("u.hostname" . ,hosts) ("u.project_id" . ,projects)
                  ("u.data_quality" . ,qualities))))
        sql bindings)
    (when start
      (let ((date (deterred-indicator-data--date start)))
        (setq sql " AND (u.usage_date >= ? OR (u.usage_date IS NULL AND u.timestamp >= ?))"
              bindings (list date (deterred-ai-indicators--midnight date)))))
    (when end
      (let ((date (deterred-indicator-data--date end))
            (next (format-time-string "%F" (+ 86400 (deterred-indicator-data--day end)) t)))
        (setq sql (concat sql " AND (u.usage_date <= ? OR (u.usage_date IS NULL AND u.timestamp < ?))")
              bindings (append bindings (list date (deterred-ai-indicators--midnight next))))))
    (cons (concat sql (car where)) (append bindings (cdr where)))))

(defun deterred-ai-indicators--dates (where)
  "Return boundary dates for records selected by SQL/bindings pair WHERE.
Keep stored usage dates and derive missing dates in `deterred-ai-time-zone'.
The returned ISO date strings establish a full calendar-day denominator."
  (let ((row (car (sqlite-select
                   (deterred-db--init)
                   (concat "SELECT min(u.usage_date), max(u.usage_date),
                     min(CASE WHEN u.usage_date IS NULL THEN u.timestamp END),
                     max(CASE WHEN u.usage_date IS NULL THEN u.timestamp END)
                     FROM ai_usage_effective u WHERE 1 = 1" (car where)) (cdr where)))))
    (delq nil (list (car row) (cadr row)
                    (deterred-indicator-data--date (nth 2 row) deterred-ai-time-zone)
                    (deterred-indicator-data--date (nth 3 row) deterred-ai-time-zone)))))

(defun deterred-ai-indicators--timeline (where)
  "Return tokens by time of day for the SQL/bindings pair WHERE.
Use each record's timestamp in `deterred-ai-time-zone': the turn start
for Codex or message time for Claude.  Exclude daily stats, which have
no observed time of day.  Date selection retains stored usage dates,
as in `deterred-ai-indicators--where'.

Return a plist with the following keys:
- `:kind': `timeline';
- `:aggregate': `sum', adding tokens when display intervals are combined;
- `:min': zero;
- `:value': sorted (START END TOKENS) one-second buckets since midnight.
  TOKENS is the total across all selected dates; omitted buckets are zero."
  (let ((counts (make-hash-table :test #'eql)) values)
    (dolist (row (sqlite-select
                 (deterred-db--init)
                 (concat "SELECT u.timestamp, sum(u.total_tokens)
                    FROM ai_usage_effective u WHERE u.is_stats = 0"
                         (car where) " GROUP BY u.timestamp") (cdr where)))
      (let* ((time (decode-time (car row) deterred-ai-time-zone))
             (second (+ (decoded-time-second time)
                        (* 60 (decoded-time-minute time))
                        (* 3600 (decoded-time-hour time)))))
        (puthash second (+ (cadr row) (gethash second counts 0)) counts)))
    (maphash (lambda (second tokens)
               (push (list second (1+ second) tokens) values)) counts)
    (list :kind 'timeline :aggregate 'sum :min 0
          :value (sort values (lambda (a b) (< (car a) (car b)))))))

(defun deterred-ai-indicators--sum-expression (metric)
  "Return the SQL aggregate for token or priced cost METRIC."
  (pcase metric
    ((or 'cost 'daily-cost)
     "sum(CASE WHEN u.pricing_status IN ('priced', 'historical', 'not-applicable')
               THEN u.usd_cost END) / 1000000.0")
    ((or 'tokens 'daily-tokens) "sum(u.total_tokens)")
    (_ (error "Unknown AI metric: %s" metric))))

(defun deterred-ai-indicators--daily (metric start end providers models hosts projects qualities)
  "Group METRIC by usage date for START, END and selected AI filters.
Group stored dates in SQLite.  For legacy rows with no usage date,
convert their timestamps using `deterred-ai-time-zone'."
  (let* ((where (deterred-ai-indicators--where start end providers models hosts projects qualities))
         (rows (sqlite-select
                (deterred-db--init)
                (concat "SELECT u.usage_date, CASE WHEN u.usage_date IS NULL THEN u.timestamp END, "
                        (deterred-ai-indicators--sum-expression metric)
                        " FROM ai_usage_effective u WHERE 1 = 1" (car where) " GROUP BY 1, 2")
                (cdr where)))
         (totals (make-hash-table :test #'equal))
         values)
    (pcase-dolist (`(,stored-date ,timestamp ,value) rows)
      (let* ((date (or stored-date (deterred-indicator-data--date timestamp deterred-ai-time-zone)))
             (previous (gethash date totals)))
        (puthash date (if (numberp value) (+ (or previous 0) value) previous) totals)))
    (maphash (lambda (date value) (push (list date value) values)) totals)
    (deterred-indicator-data--daily-rows values 0 (if (eq metric 'cost) "USD" "tokens"))))

(defun deterred-ai-indicators--daily-tokens (start end providers models hosts projects qualities)
  "Count daily tokens between START and END with the selected AI filters."
  (deterred-ai-indicators--daily 'tokens start end providers models hosts projects qualities))

(defun deterred-ai-indicators--daily-cost (start end providers models hosts projects qualities)
  "Sum daily known cost between START and END with the selected AI filters."
  (deterred-ai-indicators--daily 'cost start end providers models hosts projects qualities))

(defun deterred-ai-indicators--value (metric dimension start end providers models hosts projects qualities top)
  "Return an AI result for METRIC, DIMENSION and the selected filters.
METRIC is `cost', `tokens', `daily-cost', `daily-tokens', `timeline'
or `changes'.  The timeline follows `deterred-ai-indicators--timeline'.
Daily averages include every selected or inferred calendar date, including
dates with no usage; cost averages retain only known priced cost.
DIMENSION is nil, `model' or
`project'.  Filters follow `deterred-ai-indicators--where'; TOP limits
breakdowns through `deterred-indicator-data--stack'.  Project breakdowns
combine projects with the same display name.  Missing diff counts
or entirely unpriced usage return an object instead of a measured zero."
  (let* ((where (deterred-ai-indicators--where start end providers models hosts projects qualities))
         (db (deterred-db--init)))
    (cond
     ((eq metric 'timeline) (deterred-ai-indicators--timeline where))
     ((eq metric 'changes)
      (let* ((row (car (sqlite-select
                        db (concat "SELECT sum(f.lines_added), sum(f.lines_removed),
                            count(*), count(f.lines_added), count(f.lines_removed),
                            sum(CASE WHEN f.lines_added IS NOT NULL AND f.lines_removed IS NOT NULL THEN 1 ELSE 0 END)
                            FROM ai_usage_file f JOIN ai_usage_effective u ON u.message_id = f.message_id
                            WHERE 1 = 1" (car where)) (cdr where))))
             (added (car row)) (removed (cadr row)) (count (nth 2 row)))
        (if (or (zerop count) (/= count (nth 3 row)) (/= count (nth 4 row)))
            (list :kind 'obj :value `(("Known added lines" . ,added)
                                      ("Known removed lines" . ,removed)
                                      ("Files with incomplete counts" . ,(- count (or (nth 5 row) 0)))))
          (deterred-indicator-data--stack (list (list "Added" added) (list "Removed" removed))))))
     (t
      (let* ((average (memq metric '(daily-cost daily-tokens)))
             (expression (deterred-ai-indicators--sum-expression metric))
             (label (pcase dimension
                      ('model "u.model_name")
                      ('project "coalesce(p.name, 'Unknown')")
                      ('nil nil)
                      (_ (error "Unknown AI dimension: %s" dimension))))
             (rows (sqlite-select
                    db (concat "SELECT " (when label (concat label ", ")) expression ", count(*)"
                               " FROM ai_usage_effective u"
                               (when (eq dimension 'project) " LEFT JOIN wakatime_projects p ON p.id = u.project_id")
                               " WHERE 1 = 1" (car where)
                               (when label (concat " GROUP BY " label))) (cdr where))))
        (if dimension
            (let ((known (seq-filter #'cadr rows)))
              (if (and rows (null known)) (deterred-indicator-data--bar nil)
                (deterred-indicator-data--stack known top)))
          (let ((value (if (zerop (cadar rows)) 0 (caar rows))))
            (if average
                (deterred-indicator-data--average value start end (deterred-ai-indicators--dates where))
              (deterred-indicator-data--bar value)))))))))

(defmacro deterred-ai-indicators--define (name title description metric &optional dimension daily)
  "Define NAME with TITLE, DESCRIPTION, METRIC, DIMENSION and DAILY evaluator."
  `(deterred-indicator-define ,name :title ,title :description ,description
     :group "AI Usage" :daily ,daily
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple :key ai-providers :name "AI providers"
       :options (eval (deterred-ai-indicators--options 'provider)))
      (deterred-indicator-param-completing-read-multiple :key ai-models :name "AI models"
       :options (eval (deterred-ai-indicators--options 'model)))
      (deterred-indicator-param-completing-read-multiple :key ai-hostnames :name "AI hostnames"
       :options (eval (deterred-ai-indicators--options 'hostname)))
      (deterred-indicator-param-completing-read-multiple :key ai-projects :name "AI projects"
       :options (eval (deterred-ai-indicators--options 'project)))
      (deterred-indicator-param-completing-read-multiple :key ai-quality :name "AI data quality"
       :options (eval (deterred-ai-indicators--options 'quality)))
      ,@(when dimension '((deterred-indicator-param-number :key ai-top :name "Top N AI categories"))))
     :body (deterred-ai-indicators--value ',metric ',dimension start-date end-date
                                        ai-providers ai-models ai-hostnames ai-projects ai-quality
                                        ,(when dimension 'ai-top))))

(deterred-ai-indicators--define ai-cost "Priced usage cost (USD)"
  "Sums known USD costs at stored prices, excluding unpriced usage. This
estimate can differ from actual spending. A period or day with no usage
returns zero, while entirely unpriced usage gives an unknown cost."
  cost nil deterred-ai-indicators--daily-cost)

(deterred-ai-indicators--define ai-tokens "Tokens count"
  "Sums recorded token totals, including cached input and counting reasoning
tokens only once within output. Claude estimates fill gaps on computers
and dates without raw Claude records. Days without usage contribute zero."
  tokens nil deterred-ai-indicators--daily-tokens)

(deterred-ai-indicators--define ai-daily-cost "Average daily cost (USD)"
  "Divides the estimated USD cost of priced usage by all calendar days,
including days without usage or prices. Actual spending may differ.
Returns zero for no usage and an unknown value for wholly unpriced usage."
  daily-cost)

(deterred-ai-indicators--define ai-daily-tokens "Average daily tokens"
  "Divides total tokens by the number of calendar days, including days
without usage. Includes Claude estimates only for dates and computers
without raw Claude records."
  daily-tokens)

(deterred-ai-indicators--define ai-tokens-profile "Tokens per interval"
  "Sums tokens by time of day in the configured AI time zone. Uses the
recorded start of each Codex turn by model and the timestamp of each
Claude message. Excludes daily estimates that lack a time of day."
  timeline)

(deterred-ai-indicators--define ai-cost-model "Cost by model (USD)"
  "Sums known USD costs by model at stored prices, so totals can differ
from actual spending. Omits unpriced usage and returns an unknown value
if all usage lacks prices. Combines models below the top N as Other."
  cost model)

(deterred-ai-indicators--define ai-tokens-model "Tokens by model"
  "Sums recorded tokens by model name across providers. Includes Claude
estimates where raw records are missing for that computer and date.
Combines models below the top N as Other."
  tokens model)

(deterred-ai-indicators--define ai-cost-project "Cost by project (USD)"
  "Estimates USD costs by WakaTime project name, grouping unmatched usage
as Unknown and projects below the top N as Other. Skips unpriced usage
and returns an unknown value if all usage lacks prices. Actual spending
may differ."
  cost project)

(deterred-ai-indicators--define ai-changes "Recorded code changes (lines)"
  "Sums lines added and removed in recorded file edits. Repeated edits can
count the same line more than once, even if later reverted. If data is
missing, reports the known totals and how many file records lack counts."
  changes)

(provide 'deterred-ai-indicators)
;;; deterred-ai-indicators.el ends here
