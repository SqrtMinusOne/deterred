;;; deterred-hledger-indicators.el --- hledger indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Read the configured journal through hledger's JSON reports.  Period end
;; dates are inclusive; net worth retains opening balances before Start.
;; Commodities stay separate unless a selected conversion yields one unit.
;; Queries share the source cache and never refresh market prices.

;;; Code:

(require 'json)
(require 'deterred-hledger)
(require 'deterred-hledger-exchange)
(require 'deterred-indicator-data)

(defun deterred-hledger-indicators--input-state (args)
  "Return cache fingerprints for the configured journal and files in ARGS.
Recognize --file=PATH, --file PATH and -f PATH.  Each result contains
the absolute path, modification time, size, and inode.  Track explicit
price inputs as well as the main journal; included journals follow
the existing `deterred-hledger--with-cache' invalidation contract."
  (let ((files (list deterred-hledger-file)))
    (while args
      (let ((arg (pop args)))
        (cond
         ((string-prefix-p "--file=" arg) (push (substring arg 7) files))
         ((member arg '("--file" "-f")) (when args (push (pop args) files))))))
    (mapcar
     (lambda (file)
       (let* ((path (expand-file-name file))
              (attrs (file-attributes path)))
         (list path (file-attribute-modification-time attrs)
               (file-attribute-size attrs) (file-attribute-inode-number attrs))))
     (delete-dups files))))

(defun deterred-hledger-indicators--call (args &optional json)
  "Run hledger with ARGS against the configured journal.
Return stdout as a string, or parsed JSON when JSON is non-nil.
Pass arguments directly without a shell, ignore automatic CLI config
files, and signal command failures.  Cache successful results through
`deterred-hledger--with-cache', separating arguments, JSON mode, binary
and input-file fingerprints.  Failed commands are never cached."
  (unless (and deterred-hledger-binary (executable-find deterred-hledger-binary))
    (user-error "Configure deterred-hledger-binary first"))
  (unless deterred-hledger-file (user-error "Configure deterred-hledger-file first"))
  (car
   (deterred-hledger--with-cache
       (list 'indicator-call deterred-hledger-binary args json
             (deterred-hledger-indicators--input-state args))
     ;; Wrap the value so even JSON null can be retained by the source cache.
     (list
      (with-temp-buffer
        (let ((status (apply #'call-process deterred-hledger-binary nil t nil "--no-conf"
                             (concat "--file=" (expand-file-name deterred-hledger-file)) args)))
          (unless (equal status 0) (error "hledger failed: %s" (string-trim (buffer-string)))))
        (if json (progn (goto-char (point-min))
                        (json-parse-buffer :object-type 'alist :array-type 'list
                                           :null-object nil :false-object nil))
          (buffer-string)))))))

(defun deterred-hledger-indicators--options (command)
  "Return completion strings from the hledger listing COMMAND."
  (split-string (deterred-hledger-indicators--call (list command)) "\n" t))

(defun deterred-hledger-indicators--query (kind filters)
  "Return a list of hledger query arguments for KIND and FILTERS.
KIND is `expenses', `income', `net-income' or `net-worth'.  FILTERS
maps query prefixes to lists of patterns.  OR values of one filter;
AND different filters and the report's account types.

Pass patterns as individual arguments, preserving spaces, quotes and
regexp escapes without invoking hledger's boolean-expression quoting.
Only status alternatives use an expression, with validated literals."
  (let ((parts (list (concat "type:" (pcase kind
                                       ('expenses "X") ('income "R")
                                       ('net-income "RX") ('net-worth "AL")
                                       (_ (error "Unknown financial metric: %s" kind)))))))
    (dolist (filter filters)
      (when (cdr filter)
        (push
         (pcase (car filter)
           ("status"
            (unless (seq-every-p (lambda (value) (member value '("" "!" "*"))) (cdr filter))
              (user-error "Unknown hledger transaction status"))
            (concat "expr:("
                    (mapconcat (lambda (value) (concat "status:" value)) (cdr filter) " or ")
                    ")"))
           ("type" (concat "type:" (apply #'concat (cdr filter))))
           (_ (concat (car filter) ":"
                      (if (cddr filter)
                          (mapconcat (lambda (value) (concat "(" value ")")) (cdr filter) "|")
                        (cadr filter)))))
         parts)))
    (nreverse parts)))

(defun deterred-hledger-indicators--amounts (amounts &optional sign)
  "Return an alist of commodity strings and numeric totals from AMOUNTS.
AMOUNTS is a parsed hledger mixed amount; SIGN defaults to one.
Combine repeated commodities without combining different units."
  (let (values)
    (dolist (amount amounts)
      (let ((commodity (alist-get 'acommodity amount))
            (quantity (alist-get 'floatingPoint (alist-get 'aquantity amount))))
        (cl-incf (alist-get commodity values 0 nil #'equal) (* (or sign 1) quantity))))
    (sort values (lambda (a b) (string< (car a) (car b))))))

(defun deterred-hledger-indicators--args (kind start end filters exchange &optional breakdown depth daily)
  "Build the balance report arguments shared by aggregate and daily indicators."
  (append
   '("balance" "--output-format=json" "--flat")
   (when start (list (concat "--begin=" (deterred-indicator-data--date start))))
   (when end
     (list (concat "--end=" (format-time-string
                             "%F" (+ 86400 (deterred-indicator-data--day end)) t))))
   (when (eq breakdown 'payee) '("--pivot=payee"))
   (when (and (eq breakdown 'account) depth) (list (format "--depth=%d" depth)))
   (when exchange
     (cons (concat "--exchange=" exchange)
           (cl-loop for (path . _) in deterred-hledger-exchange-params
                    when (file-exists-p path) collect
                    (concat "--file=" (expand-file-name path)))))
   (when daily '("--daily" "--empty" "--depth=0"))
   (when (and daily (eq kind 'net-worth)) '("--historical"))
   (deterred-hledger-indicators--query kind filters)))

(defun deterred-hledger-indicators--daily (kind start end filters exchange)
  "Read daily KIND balances from START through END, including opening net worth.
Require a single commodity across the series.  Use FILTERS, EXCHANGE and
the same input files and cache as the aggregate indicators."
  (let* ((args (deterred-hledger-indicators--args kind start end filters exchange nil nil t))
         (report (deterred-hledger-indicators--call args t))
         (sign (if (memq kind '(income net-income)) -1 1))
         (dates (alist-get 'prDates report))
         (amounts (alist-get 'prrAmounts (alist-get 'prTotals report)))
         (commodities (cdr (assoc "cur" filters)))
         values units)
    (unless (and (assq 'prDates report) (assq 'prTotals report)
                 (= (length dates) (length amounts)))
      (error "Unexpected hledger daily report"))
    (cl-loop for period in dates for balances in amounts
             for date = (car period)
             for sum = 0 do
             (dolist (amount (deterred-hledger-indicators--amounts balances sign))
               ;; hledger emits a unitless zero for dates with no postings.
               (unless (and (equal (car amount) "") (zerop (cdr amount)))
                 (cl-pushnew (car amount) units :test #'equal))
               (cl-incf sum (cdr amount)))
             (when (cdr units)
               (user-error "Select one commodity or an exchange target for daily financial indicators"))
             (push (cons (if (stringp date) date (alist-get 'contents date)) sum) values))
    (list :values (nreverse values) :missing 0
          :unit (or (car units) exchange (and (length= commodities 1) (car commodities))))))

(defun deterred-hledger-indicators--value (kind breakdown start end filters exchange depth top)
  "Return the financial indicator for KIND, BREAKDOWN and selected filters.
KIND and FILTERS follow `deterred-hledger-indicators--query'.  BREAKDOWN
is nil, `account' or `payee'.  START/END are inclusive date widgets;
net worth ignores START and defaults END to today.  EXCHANGE selects
a target commodity using only existing configured price files.  DEPTH
limits account breakdowns; TOP limits categories.

Return a `bar' for single-commodity flows, a `bar-stacked' for a
single-commodity breakdown, or an `obj' whose value is an alist of
\(COMMODITY . AMOUNT).  Net income and net worth always return objects."
  (when (eq kind 'net-worth) (setq start nil end (or end (float-time))))
  (when (and start end (> start end)) (user-error "Start date is after end date"))
  (when (and depth (not (and (integerp depth) (> depth 0))))
    (user-error "Account depth must be a positive integer"))
  (let* ((report (deterred-hledger-indicators--call
                  (deterred-hledger-indicators--args kind start end filters exchange breakdown depth) t))
         (sign (if (memq kind '(income net-income)) -1 1))
         (totals (deterred-hledger-indicators--amounts (cadr report) sign)))
    (if breakdown
        (let* ((rows (mapcar (lambda (row)
                              (cons (car row) (deterred-hledger-indicators--amounts (nth 3 row) sign)))
                            (car report)))
               (commodities (delete-dups (apply #'append (mapcar (lambda (row) (mapcar #'car (cdr row))) rows)))))
          (when (cdr commodities)
            (user-error "A financial breakdown requires one commodity; select a commodity or available exchange target"))
          (deterred-indicator-data--stack
           (mapcar (lambda (row) (list (car row) (or (cdadr row) 0))) rows) top))
      (if (memq kind '(net-income net-worth)) (list :kind 'obj :value totals)
        (if (cdr totals) (list :kind 'obj :value totals)
          (deterred-indicator-data--bar (or (cdar totals) 0)))))))

(defmacro deterred-hledger-indicators--define (name title description kind &optional breakdown)
  "Define NAME with TITLE and DESCRIPTION for financial KIND and BREAKDOWN."
  (let ((daily (unless breakdown (intern (format "deterred-%s--daily" name))))
        (filters '(list (cons "acct" hledger-accounts) (cons "cur" hledger-commodities)
                  (cons "payee" hledger-payees) (cons "desc" hledger-descriptions)
                  (cons "tag" hledger-tags) (cons "note" hledger-notes)
                  (cons "code" hledger-codes) (cons "status" hledger-status)
                  (cons "type" hledger-types))))
    `(progn
       ,@(when daily
           `((defun ,daily (start-date end-date hledger-accounts hledger-commodities
                            hledger-payees hledger-descriptions hledger-tags hledger-notes
                            hledger-codes hledger-exchange hledger-status hledger-types)
               ,(concat "Return " title " per date.")
               (deterred-hledger-indicators--daily ',kind start-date end-date
                                                  ,filters hledger-exchange))))
       (deterred-indicator-define ,name :title ,title :description ,description :group "hledger"
         :daily ,daily :daily-title ,(when (eq kind 'net-worth) "Closing net worth")
         :params
         ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
          (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
          ,@(mapcar (lambda (field)
                      `(deterred-indicator-param-completing-read-multiple
                        :key ,(intern (concat "hledger-" (car field))) :name ,(concat "hledger " (car field))
                        :options (eval (deterred-hledger-indicators--options ,(car field)))))
                    '(("accounts") ("commodities") ("payees") ("descriptions") ("tags") ("notes") ("codes")))
          (deterred-indicator-param-completing-read :key hledger-exchange :name "Exchange target"
           :options (eval (deterred-hledger-indicators--options "commodities")))
          (deterred-indicator-param-completing-read-multiple :key hledger-status :name "hledger status"
           :options (("Unmarked" . "") ("Pending" . "!") ("Cleared" . "*")))
          (deterred-indicator-param-completing-read-multiple :key hledger-types :name "Account types"
           :options (("Assets" . "A") ("Cash" . "C") ("Liabilities" . "L")
                     ("Equity" . "E") ("Revenue" . "R") ("Expenses" . "X")))
          ,@(when (eq breakdown 'account)
              '((deterred-indicator-param-number :key hledger-depth :name "Account depth")))
          ,@(when breakdown '((deterred-indicator-param-number :key hledger-top :name "Top N financial categories"))))
         :body (deterred-hledger-indicators--value
                ',kind ',breakdown start-date end-date
                ,filters
                hledger-exchange ,(when (eq breakdown 'account) 'hledger-depth)
                ,(when breakdown 'hledger-top))))))

(deterred-hledger-indicators--define hledger-expenses "Expenses"
  "Sums postings to expense accounts, so refunds reduce the total.
Reports each commodity separately unless converted. Daily requires a
single resulting commodity and returns zero on days without postings."
  expenses)

(deterred-hledger-indicators--define hledger-income "Income"
  "Sums revenue postings and reverses their sign so ordinary income is
positive. Reports each commodity separately unless converted. Daily requires
a single resulting commodity and returns zero on days without postings."
  income)

(deterred-hledger-indicators--define hledger-net-income "Net income"
  "Subtracts expenses from revenue for the selected period, keeping
commodities separate unless converted. Daily reports the difference for
each day in a single commodity, with zero on days without postings."
  net-income)

(deterred-hledger-indicators--define hledger-expenses-account "Expenses by account"
  "Sums expense postings by account at the selected depth, including
refunds with their original sign. Requires a single commodity after any
conversion and combines accounts below the top N as Other."
  expenses account)

(deterred-hledger-indicators--define hledger-expenses-payee "Expenses by payee"
  "Groups signed expense postings by hledger payee, so refunds reduce
the payee's total. Requires a single commodity after any conversion
and combines payees below the top N as Other."
  expenses payee)

(deterred-hledger-indicators--define hledger-net-worth "Net worth at period end"
  "Reports assets less liabilities at the end date, including balances
from before the start date. Keeps commodities separate unless converted.
Daily requires one resulting commodity and reports each day's closing balance."
  net-worth)

(provide 'deterred-hledger-indicators)
;;; deterred-hledger-indicators.el ends here
