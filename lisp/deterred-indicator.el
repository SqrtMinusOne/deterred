;;; deterred-indicator.el --- Indicator functionality for DETERRED -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel

;; Author: Korytov Pavel <thexcloud@gmail.com>
;; Maintainer: Korytov Pavel <thexcloud@gmail.com>
;; Homepage: https://github.com/SqrtMinusOne/deterred.el

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Define indicators with `deterred-indicator-define' and configure them
;; with `deterred-indicator-query'.  See `deterred-indicator-aggregate-params'
;; for normal groups, pivot groups, and parameter combinations.

;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'wid-edit)
(require 'pp)
(require 'deterred-utils)
(require 'deterred-dashboard)
(require 'deterred-timeline)
(require 'deterred-indicator-calendar)

;;; Parameter groups

(cl-defstruct deterred-indicator-group
  "A normal group of indicator parameter values.

The slots are:
- `id' - an integer identifying this group within its query buffer;
- `name' - an optional human-readable string, or nil;
- `params' - an alist, where keys are parameter symbols and values
  are the values supplied by their widgets.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  id name params)

(cl-defstruct deterred-indicator-pivot-group
  "A pivot group of alternative normal groups.

The slots are:
- `id' - an integer identifying this pivot within its query buffer;
- `keys' - a list of parameter symbols assigned to this pivot;
- `groups' - an ordered list of `deterred-indicator-group' instances,
  each supplying alternative values for those parameters.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  id keys groups)

(defun deterred-indicator--parse-date-interval (interval)
  "Parse INTERVAL as a positive count of calendar days, weeks, months or years.

INTERVAL is a string such as \"1d\", \"2w\", \"3m\", or \"1y\".
Return (COUNT . UNIT), where COUNT is a positive integer and UNIT is
one of the symbols `d', `w', `m', or `y'.  Signal a user error otherwise."
  (let ((text (and (stringp interval) (downcase (string-trim interval)))))
    (unless (and text
                 (string-match "\\`\\([0-9]+\\)\\([dwmy]\\)\\'" text)
                 (> (string-to-number (match-string 1 text)) 0))
      (user-error "Use a positive date interval such as 1d, 1w, 1m, or 1y"))
    (cons (string-to-number (match-string 1 text))
          (intern (match-string 2 text)))))

(defun deterred-indicator--date-interval-boundary (date count unit)
  "Advance decoded DATE by COUNT calendar units of UNIT at local midnight.

UNIT is from `deterred-indicator--parse-date-interval'.  DATE is already
aligned to its unit.  Return an integer UNIX timestamp, allowing local
days to vary with DST."
  (let ((day (decoded-time-day date))
        (month (decoded-time-month date))
        (year (decoded-time-year date)))
    (pcase unit
      ('d (cl-incf day count))
      ('w (cl-incf day (* 7 count)))
      ('m (cl-incf month count))
      ('y (cl-incf year count))
      (_ (error "Unknown date interval unit: %s" unit)))
    (time-convert (encode-time 0 0 0 day month year) 'integer)))

(defun deterred-indicator--date-intervals (start end interval)
  "Split the inclusive date range START through END into INTERVAL groups.

START and END are date-widget timestamps; ignore their time of day.
INTERVAL uses `deterred-indicator--parse-date-interval' syntax.  Align
weeks to Monday, months to their first day, and years to January 1.
Day intervals start on START's date.  Clip the first and last groups
to the requested range.  Calendar stepping preserves local midnight
across DST and includes leap days.

Return a list of parameter alists with the following keys:
- `start-date' - the group's inclusive start, at local midnight;
- `end-date' - the group's inclusive end, one second before the next
  interval or the day after END, whichever comes first."
  (unless (and (numberp start) (numberp end))
    (user-error "Start and end dates are required"))
  (pcase-let* ((`(,count . ,unit) (deterred-indicator--parse-date-interval interval))
               (date (decode-time start))
               (first (deterred-indicator--date-interval-boundary date 0 'd))
               (limit (deterred-indicator--date-interval-boundary (decode-time end) 1 'd)))
    (when (>= first limit)
      (user-error "Start date is after end date"))
    (pcase unit
      ('w (cl-decf (decoded-time-day date) (mod (1- (decoded-time-weekday date)) 7)))
      ('m (setf (decoded-time-day date) 1))
      ('y (setf (decoded-time-day date) 1 (decoded-time-month date) 1)))
    (let ((current first) (index 1) groups)
      (while (< current limit)
        (let ((next (min limit (deterred-indicator--date-interval-boundary
                               date (* index count) unit))))
          (unless (> next current)
            (user-error "Date interval does not advance past the start date"))
          (push (list (cons 'start-date current) (cons 'end-date (1- next))) groups)
          (setq current next)
          (cl-incf index)))
      (nreverse groups))))

(defun deterred-indicator--date-interval-name (params interval)
  "Return a concise name for date PARAMS generated for INTERVAL.

PARAMS is an alist with `start-date' and `end-date' timestamps from
`deterred-indicator--date-intervals'.  Use years, months, or ISO weeks
for complete calendar periods, e.g. 2026, 2026-01, or 2026-W01.
Partial years covering complete months use month names; other partial
periods use exact dates.  Compress shared range prefixes, e.g.
2026-01–03 or 2026-01-15–31, retaining both years when they differ."
  (let* ((start (alist-get 'start-date params))
         (end (alist-get 'end-date params))
         (first (decode-time start))
         (after (decode-time (1+ end)))
         (unit (cdr (deterred-indicator--parse-date-interval interval)))
         (whole-months (and (= (decoded-time-day first) 1)
                            (= (decoded-time-day after) 1)))
         (pattern (cond
                   ((and (eq unit 'y) whole-months
                         (= (decoded-time-month first) 1)
                         (= (decoded-time-month after) 1)) "%Y")
                   ((and (memq unit '(m y)) whole-months) "%Y-%m")
                   ((and (eq unit 'w)
                         (= (decoded-time-weekday first) 1)
                         (= (decoded-time-weekday after) 1)) "%G-W%V")
                   (t "%Y-%m-%d")))
         (from (format-time-string pattern start))
         (to (format-time-string pattern end)))
    (if (equal from to) from
      (let ((left (split-string from "-"))
            (right (split-string to "-")))
        (while (and (cdr left) (cdr right) (equal (car left) (car right)))
          (pop left)
          (pop right))
        (when (and (equal pattern "%G-W%V") (null (cdr right)))
          (setf (car right) (substring (car right) 1)))
        (concat from "–" (string-join right "-"))))))

(defun deterred-indicator--parameter-label (value definition)
  "Return a readable string for parameter VALUE using DEFINITION.

DEFINITION is an entry from `deterred-indicator--resolve-params', or
nil.  Show dates as YYYY-MM-DD and completion values by their labels."
  (let ((options (plist-get (cddr definition) :options)))
    (cond
     ((null value) "nil")
     ((and (eq (cadr definition) 'deterred-indicator-param-date-range)
           (numberp value))
      (format-time-string "%Y-%m-%d" value))
     ((eq (cadr definition) 'deterred-indicator-param-completing-read)
      (deterred-dashboard--completing-read-label value options))
     ((eq (cadr definition) 'deterred-indicator-param-completing-read-multiple)
      (mapconcat (lambda (item)
                   (or (deterred-dashboard--completing-read-label item options) "nil"))
                 value ", "))
     ((stringp value) value)
     (t (prin1-to-string value)))))

(defun deterred-indicator--group-name (group keys definitions)
  "Return GROUP's trimmed name, or derive one from parameter KEYS.

DEFINITIONS is the alist from `deterred-indicator--resolve-params',
or nil to use key symbols as labels.  Use definition order when
available.  Join labels and values with semicolons, e.g.
\"Extra: 5; Amount: 5\".  Return nil for an unnamed
group with no active keys.  See `deterred-indicator-aggregate-params'."
  (let ((name (string-trim (or (deterred-indicator-group-name group) "")))
        (keys (append (seq-filter (lambda (key) (memq key keys))
                                  (mapcar #'car definitions))
                      (seq-remove (lambda (key) (assq key definitions)) keys))))
    (if (not (string-empty-p name)) name
      (when keys
        (mapconcat
         (lambda (key)
           (let ((definition (assq key definitions)))
             (format "%s: %s"
                     (or (plist-get (cddr definition) :name) (symbol-name key))
                     (deterred-indicator--parameter-label
                      (alist-get key (deterred-indicator-group-params group)) definition))))
         keys "; ")))))

(defun deterred-indicator-aggregate-params
    (pivot-groups parameter-keys &optional param-definitions)
  "Return parameter combinations for PIVOT-GROUPS and PARAMETER-KEYS.

A normal group is an optional name and a set of parameter values.
A pivot group contains alternative normal groups that use the same
parameter keys.  Each parameter key belongs to one pivot group.

For example, to compare message counts by date range and person:
- pivot group 1, containing the start-date and end-date parameters:
  - normal group \"name 1\": the first start date and end date;
  - normal group \"name 2\": the second start date and end date;
- pivot group 2, containing the person parameter:
  - normal group \"person 1\": the first person;
  - normal group \"person 2\": the second person.

Aggregation selects one normal group from each pivot group and merges
their parameters.  The example produces four combinations, in order:
- (\"name 1\" \"person 1\");
- (\"name 1\" \"person 2\");
- (\"name 2\" \"person 1\");
- (\"name 2\" \"person 2\").

PIVOT-GROUPS is an ordered list of `deterred-indicator-pivot-group'
instances.  PARAMETER-KEYS is a list of symbols identifying the
parameters required by the enabled indicators.
PARAM-DEFINITIONS optionally supplies resolved widget definitions
from `deterred-indicator--resolve-params' for automatic group names.

Return a list of plists with the following keys:
- `:names' - a list of normal group names, one per pivot in
  PIVOT-GROUPS order.  Trim supplied names; for blank names, join the
  active parameter labels and values, e.g. \"Extra: 5; Amount: 5\".
  Use parameter symbols as labels without PARAM-DEFINITIONS, and nil
  for an unnamed group with no active parameters;
- `:params' - an alist of merged parameter values:
  - each key is a parameter symbol in PARAMETER-KEYS that belongs to
    the selected group's pivot;
  - each value is the value supplied by that group's widget, or nil
    if unset.  Values cached for other pivots or disabled indicators
    are excluded.

The last pivot varies fastest.  Pivots with no active parameters
still contribute their groups; duplicate names or values do not
collapse combinations.  Return nil if PIVOT-GROUPS is nil or any
pivot has no normal groups.  Signal an error if an active parameter
key is assigned more than once."
  (let ((rows (when pivot-groups (list (list :names nil :params nil))))
        owned)
    (dolist (pivot pivot-groups)
      (let ((keys (seq-filter
                   (lambda (key) (memq key parameter-keys))
                   (deterred-indicator-pivot-group-keys pivot))))
        (dolist (key keys)
          (when (memq key owned)
            (error "Parameter %s belongs to multiple pivots" key))
          (push key owned))
        (setq rows
              (cl-loop
               for row in rows append
               (cl-loop
                for group in (deterred-indicator-pivot-group-groups pivot)
                for name = (deterred-indicator--group-name group keys param-definitions)
                for params = (deterred-indicator-group-params group)
                collect
                (list :names
                      (append (plist-get row :names)
                              (list name))
                      :params
                      (copy-tree
                       (append (plist-get row :params)
                               (mapcar (lambda (key)
                                         (cons key (alist-get key params)))
                                       keys)))))))))
    rows))

;;; Indicator definitions

(defvar deterred-indicators nil
  "A list of DETERRED indicators.

An element of the list contains:
- indicator's unique key;
- indicator function's name;
- indicator's title;
- indicator's param expression;
- indicator's selection group name (defaults to \"General\");
- whether changing the timeline interval requires reevaluation;
- optional daily evaluator (t or a function symbol), daily title and
  daily color thresholds;
- optional description of the measurement.

See `deterred-indicator-define' for details.")

(defun deterred-indicator--group (indicator)
  "Return the selection group name of registry entry INDICATOR.

Entries without a group belong to \"General\".  These groups organize
indicator selection, independently of normal and pivot parameter groups."
  (let ((group (nth 4 indicator)))
    (if (and (stringp group) (not (string-blank-p group)))
        (string-trim group)
      "General")))

(defvar-local deterred-indicator-query--view 'normal
  "Current query view, either `normal' or `daily'.")

(defun deterred-indicator--available-p (indicator view)
  "Return whether registry entry INDICATOR is available in VIEW."
  (if (eq view 'daily) (nth 6 indicator) (nth 1 indicator)))

(defun deterred-indicator--title (entry)
  "Return the title of registry ENTRY for the current view."
  (or (and (eq deterred-indicator-query--view 'daily) (nth 7 entry))
      (nth 2 entry)))

(defun deterred-indicator--daily-thresholds (entry)
  "Return the fixed daily color thresholds for registry ENTRY, or nil."
  (nth 8 entry))

(defun deterred-indicator--description (entry)
  "Return the description of registry ENTRY as one paragraph, or nil."
  (when-let ((description (nth 9 entry)))
    (string-join (split-string description) " ")))

(defun deterred-indicator--groups ()
  "Return distinct selection group names sorted alphabetically, ignoring case."
  (seq-sort-by #'downcase #'string<
               (delete-dups (cl-loop for entry in deterred-indicators
                                     when (deterred-indicator--available-p
                                           entry deterred-indicator-query--view)
                                     collect (deterred-indicator--group entry)))))

(defvar-local deterred-indicator-params nil
  "Parameter values for the normal group currently being edited.

This is an alist, where each key is a parameter symbol and each value
is the value supplied by its widget.  The query interface dynamically
binds this variable while rendering widgets or handling their
notifications.  It is normally nil outside those bindings.

See `deterred-indicator-aggregate-params' for normal and pivot groups.")

(defvar-local deterred-indicators-enabled nil
  "Selected indicator keys from `deterred-indicators'.

Selections are remembered while their selection group is disabled.")

(cl-defun deterred-indicator-param-date-range (&key key name kind)
  "A date parameter function for DETERRED indicators.

Show the parsed date beside the editable field.
For KEY, NAME and KIND see `deterred-dashboard-widget-date'."
  (deterred-dashboard-widget-date
   :key key :name name :kind kind :display-date t
   :place deterred-indicator-params))

(cl-defun deterred-indicator-param-number (&key key name)
  "A number parameter function for DETERRED indicators.

For KEY, NAME see `deterred-dashboard-widget-number'."
  (deterred-dashboard-widget-number
   :key key :name name :size 20
   :place deterred-indicator-params))

(cl-defun deterred-indicator-param-checkbox (&key key name)
  "A boolean parameter function for DETERRED indicators.

For KEY and NAME see `deterred-dashboard-widget-checkbox'.
Store t or nil in `deterred-indicator-params'."
  (deterred-dashboard-widget-checkbox
   :key key :name name
   :place deterred-indicator-params))

(cl-defun deterred-indicator-param-completing-read
    (&key key name options (prompt "Select: "))
  "A single-choice parameter function for DETERRED indicators.

For KEY, NAME, OPTIONS and PROMPT see
`deterred-dashboard-widget-completing-read'.  Store the selected value
in `deterred-indicator-params', or nil for an empty selection."
  (deterred-dashboard-widget-completing-read
   :key key :name name :options options :prompt prompt
   :place deterred-indicator-params))

(cl-defun deterred-indicator-param-completing-read-multiple
    (&key key name options (prompt "Select: ") (separator ";"))
  "A multiple-choice parameter function for DETERRED indicators.

For KEY, NAME, OPTIONS, PROMPT and SEPARATOR see
`deterred-dashboard-widget-completing-read-multiple'.  Store a list of
selected values in `deterred-indicator-params', or nil for no selection."
  (deterred-dashboard-widget-completing-read-multiple
   :key key :name name :options options :prompt prompt :separator separator
   :place deterred-indicator-params))

(cl-defmacro deterred-indicator-define
    (name &key
          (params '((deterred-indicator-param-date-range
                     :key start-date :name "Start date" :kind from)
                    (deterred-indicator-param-date-range
                     :key end-date :name "End date" :kind to)))
          title description (group "General") interval-dependent body daily daily-title daily-thresholds)
  "Define a DETERRED indicator.

An indicator is a function that accepts parameters and returns a value
based on a DETERRED datasource.

NAME is the indicator's unique key.

PARAMS defines the parameters the indicator accepts.  It is an alist,
where each key is a function that renders a widget that allows the
user to tune the parameter.  The values are a plist of the function's
parameters.

The `:key' parameter is mandatory.  The parameter function must put
the value of the parameter under that key in
`deterred-indicator-params'.

The built-in parameter functions are:
- `deterred-indicator-param-date-range'
- `deterred-indicator-param-number'
- `deterred-indicator-param-checkbox'
- `deterred-indicator-param-completing-read'
- `deterred-indicator-param-completing-read-multiple'

The default value for PARAMS is a date range.

TITLE is an optional human-readable indicator name.
DESCRIPTION is an optional string explaining the measurement and units.
GROUP is a selection group name, defaulting to \"General\".  The query
first selects groups, then indicators within them.  All selected
indicators share parameters regardless of their selection group.

INTERVAL-DEPENDENT, when non-nil, reevaluates the indicator when the
Interval control changes, using the last executed parameters.  BODY
can read `deterred-indicator-timeline-interval' for seconds per bucket.

BODY is an expression that returns the requisite value.  It is
executed with parameter values from PARAMS bound to their variables.

DAILY opts into daily calendars.  With t, evaluate the numeric BODY
with each day's start-date and end-date.  A function symbol evaluates
the entire inclusive range once, taking the same positional arguments
as BODY.  Return (:values ((ISO-DATE . NUMBER-OR-NIL) ...)
:missing NUMBER-OR-NIL :unit STRING-OR-NIL).  Each ISO-DATE (YYYY-MM-DD)
must be unique and inside the requested range.  An explicit nil or a
nil MISSING denotes an unknown value.  UNIT is optional.  A daily
definition must declare start-date and end-date.  Omit BODY to register
a daily-only provider.  DAILY-TITLE overrides TITLE in Daily.
DAILY-THRESHOLDS is an optional literal list of four increasing positive
magnitudes, for example (0.5 2 4 8).  A nonzero daily value below the
first cutoff gets a faint tint.  Each cutoff starts a new shade.  When
omitted, the calendar scales to the observed values for each sign.

BODY returns a plist with the following keys:
- `:kind' - `obj' (default), `bar', `bar-stacked', or `timeline';
- `:value' - any object for `obj', a number for `bar', or an alist
  of (NAME . NUMBER) pairs for `bar-stacked', with string names.
  For `timeline', a sorted list of (START END VALUE) buckets with
  equal positive widths, no overlaps, and finite numeric values.
  START and END are seconds from midnight, with exclusive END,
  within 0 to 86400; missing buckets represent zero;
- `:min', `:max' - optional display limits, defaulting to 0 and the
  indicator's maximum across all parameter combinations.  Stacked
  bars use their totals; timelines use their resampled bucket values;
- `:aggregate' - timeline resampling: `mean' (default) for rates, or
  `sum' for counts.  Partial overlaps contribute proportionally.

Non-plist results are treated as `obj' values.  Renderers are defined
in `deterred-indicator-render'."
  (declare (indent defun))
  (deterred-dashboard--require-arguments name params)
  (unless (or body (and daily (not (eq daily t))))
    (error "An indicator needs a body or a daily range evaluator"))
  (when daily-thresholds
    (unless daily
      (error "Daily thresholds for %s require a daily evaluator" name))
    (unless (and (proper-list-p daily-thresholds) (length= daily-thresholds 4)
                 (cl-every #'deterred-indicator--finite-number-p daily-thresholds)
                 (apply #'< 0 daily-thresholds))
      (error "Daily thresholds for %s require four increasing positive numbers" name)))
  (unless title (setq title (prin1-to-string name)))
  (let ((keys (mapcar (lambda (k) (plist-get (cdr k) :key)) params))
        (fn-name (intern (format "deterred-indicator--%s-eval" name))))
    (when (and daily (not (and (symbolp daily)
                               (memq 'start-date keys) (memq 'end-date keys))))
      (error "Daily indicators require a function symbol or t and both date parameters"))
    `(progn
       ,@(when body `((defun ,fn-name (,@keys) ,body)))
       (setf (alist-get ',name deterred-indicators)
             (list ',(and body fn-name) ,title ',params ,group ,interval-dependent
                   ,@(when (or daily description) `(',daily ,daily-title))
                   ,@(when (or daily-thresholds description) `(',daily-thresholds))
                   ,@(when description `(,description)))))))

(deterred-indicator-define random
  :params
  ((deterred-indicator-param-number
    :name "Random limit" :key random-limit))
  :title "Example: random value"
  :description "Draws a random integer from zero up to the truncated limit
  (exclusive). The limit defaults to 100 and is at least one."
  :group "Example"
  :body (random (max 1 (truncate (or random-limit 100)))))

(deterred-indicator-define example-object
  :params
  ((deterred-indicator-param-number
    :name "Amount" :key amount))
  :title "Example: object"
  :description "Returns the supplied amount in an object, defaulting to 40."
  :group "Example"
  :body (list :kind 'obj :value (list :amount (or amount 40))))

(deterred-indicator-define random-2
  :params
  ((deterred-indicator-param-number
    :name "Random limit" :key random-limit))
  :title "Example: bar"
  :description "Shows a random integer as a bar, from zero up to the truncated
  limit (exclusive). The limit defaults to 100 and is at least one."
  :group "Example"
  :body (list :kind 'bar :value (random (max 1 (truncate (or random-limit 100))))))

(deterred-indicator-define example-stacked
  :params
  ((deterred-indicator-param-number
    :name "Amount" :key amount)
   (deterred-indicator-param-number
    :name "Extra" :key extra))
  :title "Example: stacked bar"
  :description "Stacks the supplied amount and extra value as two segments,
  defaulting to 40 and 20 respectively."
  :group "Example"
  :body (list :kind 'bar-stacked
              :value (list (cons "First" (or amount 40))
                           (cons "Second" (or extra 20)))))

(defun deterred-indicator--resolve-params (indicators)
  "Resolve a unified parameter list for INDICATORS.

INDICATORS is a list of indicator keys from `deterred-indicators'.

Return an alist, where each key is a unique parameter symbol and
each value is a cons cell:
- the car is the function that renders the parameter widget;
- the cdr is a plist of keyword arguments for that function.  Values
  of the form (eval EXPR) are replaced with the result of evaluating EXPR.

Each entry therefore has the form (KEY FUNCTION :key KEY :name NAME
...).  Preserve declaration order across INDICATORS, using the first
definition of each shared key.  Signal an error for unregistered indicators."
  (let (params)
    (dolist (indicator-key indicators)
      (let* ((indicator (alist-get indicator-key deterred-indicators)))
        (unless indicator
          (error "Indicator %s not found" indicator-key))
        (dolist (param (nth 2 indicator))
          (let ((key (plist-get (cdr param) :key)))
            (unless (alist-get key params)
              (setf (alist-get key params)
                    (cons
                     (car param)
                     (cl-loop
                      for (key value) on (cdr param) by #'cddr
                      append (list key (if (and (listp value) (eq (car value) 'eval))
                                           (eval (cadr value) t) value))))))))))
    (nreverse params)))

;;; Timeline data

(defcustom deterred-indicator-timeline-interval 1200
  "Seconds per displayed indicator timeline bucket.

Each query keeps its own value.  Changing it resamples saved results
and reevaluates indicators declared with `:interval-dependent'."
  :type '(choice (const :tag "10 Minutes" 600)
                 (const :tag "15 Minutes" 900)
                 (const :tag "20 Minutes" 1200)
                 (const :tag "30 Minutes" 1800)
                 (const :tag "Hour" 3600))
  :group 'deterred)

(defun deterred-indicator--finite-number-p (value)
  "Return non-nil if VALUE is a finite number."
  (or (integerp value)
      (and (floatp value) (= value value) (/= (abs value) 1.0e+INF))))

(defun deterred-indicator--validate-timeline (buckets)
  "Validate timeline BUCKETS and return them.

BUCKETS is a sorted list of (START END VALUE) triples.  START and END
are seconds from midnight with 0 <= START < END <= 86400.  Require
equal widths, no overlaps, and finite numbers.  Empty lists are valid."
  (unless (proper-list-p buckets)
    (error "A timeline requires a list of (START END VALUE) buckets"))
  (let (width (previous-end 0))
    (dolist (bucket buckets)
      (unless (and (proper-list-p bucket) (= (length bucket) 3)
                   (seq-every-p #'deterred-indicator--finite-number-p bucket))
        (error "Timeline buckets require three finite numbers"))
      (pcase-let ((`(,start ,end ,_) bucket))
        (unless (and (<= 0 start) (< start end) (<= end 86400))
          (error "Timeline bounds must satisfy 0 <= START < END <= 86400"))
        (unless (>= start previous-end)
          (error "Timeline buckets must be sorted and not overlap"))
        (unless (or (null width) (= width (- end start)))
          (error "Timeline buckets must have equal widths"))
        (setq width (- end start) previous-end end))))
  buckets)

(defun deterred-indicator--resample-timeline (buckets interval &optional aggregate)
  "Resample BUCKETS to INTERVAL seconds across a complete day.

BUCKETS has the structure described by `deterred-indicator--validate-timeline'.
Return a list of (START END VALUE) triples from 0 to 86400.
INTERVAL must be a positive integer dividing 86400.  Missing spans
contribute zero.  AGGREGATE is `mean' (default) or `sum': weight means
by overlap divided by INTERVAL, and sums by overlap divided by the
source bucket width.  Treat values as uniform within each source bucket."
  (deterred-indicator--validate-timeline buckets)
  (unless (and (integerp interval) (> interval 0) (zerop (% 86400 interval)))
    (error "Timeline interval must be a positive divisor of 86400"))
  (setq aggregate (or aggregate 'mean))
  (unless (memq aggregate '(mean sum))
    (error "Timeline aggregation must be mean or sum"))
  (let ((remaining buckets))
    (cl-loop for start from 0 below 86400 by interval
             for end = (+ start interval)
             collect
             (let ((tail remaining) (value 0.0))
               (while (and tail (< (caar tail) end))
                 (pcase-let* ((`(,from ,to ,amount) (pop tail))
                              (overlap (max 0 (- (min end to) (max start from)))))
                   (cl-incf value (* amount (/ (float overlap)
                                              (if (eq aggregate 'sum)
                                                  (- to from) interval))))))
               (while (and remaining (<= (cadar remaining) end))
                 (pop remaining))
               (unless (deterred-indicator--finite-number-p value)
                 (error "Resampled timeline value is not finite"))
               (list start end value)))))

;;; Result rendering

(defcustom deterred-indicator-bar-width 80
  "Width of indicator bars, in display columns.

Numeric values and legends are displayed to the right of this area."
  :type 'natnum
  :group 'deterred)

(defcustom deterred-indicator-bar-label-min-width 3
  "Minimum segment width, in columns, for an inline stacked-bar name.

Names that do not fit, including names of smaller or invisible
segments, appear in a legend to the right."
  :type 'natnum
  :group 'deterred)

(defcustom deterred-indicator-bar-colors
  '("#5e81ac" "#a3be8c" "#ebcb8b" "#d08770"
    "#b48ead" "#88c0d0" "#bf616a")
  "Colors used for indicator bars and timelines.

Ordinary bars and timelines cycle through this palette by combination.
Stacked bars use the same color for each category name across all
combinations of an indicator."
  :type '(repeat color)
  :group 'deterred)

(defun deterred-indicator--combination-context (context index)
  "Copy CONTEXT with the bar or timeline color for combination INDEX.

INDEX is one-based.  Set `:color' from `deterred-indicator-bar-colors',
preserving the shared limits and stacked category colors in `:colors'."
  (let ((palette (or deterred-indicator-bar-colors '("#5e81ac"))))
    (plist-put (copy-sequence context) :color
               (nth (mod (1- index) (length palette)) palette))))

(defun deterred-indicator--bar-limits (result context)
  "Return the lower and upper display limits for RESULT as a cons cell.

RESULT is a normalized bar or timeline result plist.  Its `:min' and
`:max' override the defaults, which are zero and CONTEXT's `:max'."
  (let ((minimum (or (plist-get result :min) 0))
        (maximum (or (plist-get result :max) (plist-get context :max) 0)))
    (when (< maximum minimum)
      (error "Display maximum %s is below minimum %s" maximum minimum))
    (cons minimum maximum)))

(defun deterred-indicator--stack-limits (values)
  "Return the negative and positive totals in stacked VALUES.

VALUES is an alist of (NAME . NUMBER) pairs.  Return (MIN . MAX),
where MIN sums negative numbers and MAX sums positive numbers.
This gives every nonzero stack the same total display width,
including stacks whose signed total is zero."
  (let ((negative 0) (positive 0))
    (dolist (entry values)
      (if (< (cdr entry) 0) (cl-incf negative (cdr entry))
        (cl-incf positive (cdr entry))))
    (cons negative positive)))

(defun deterred-indicator--bar-position (value minimum maximum)
  "Map VALUE within MINIMUM and MAXIMUM to a bar column.

Return an integer between zero and `deterred-indicator-bar-width',
clipping values outside the limits.  Equal limits map to zero."
  (if (<= maximum minimum)
      0
    (round (* deterred-indicator-bar-width
              (max 0.0 (min 1.0 (/ (- value minimum)
                                  (float (- maximum minimum)))))))))

(defun deterred-indicator--bar-color (name context)
  "Return the color for category NAME from CONTEXT.

CONTEXT's `:colors' is an alist of category strings and colors.
Use CONTEXT's `:color' for bars, timelines, or unassigned categories,
falling back to the first configured bar color."
  (or (and name (alist-get name (plist-get context :colors) nil nil #'equal))
      (plist-get context :color)
      (car deterred-indicator-bar-colors)
      "#5e81ac"))

(defun deterred-indicator--bar-segment (width color &optional label help)
  "Return a colored segment of WIDTH display columns.

COLOR is a color string.  Without LABEL, use colored square glyphs
as in the timeline.  With LABEL, center it on a colored background;
the caller must ensure that it fits.  HELP is the mouse tooltip."
  (propertize
   (if label
       (let* ((padding (- width (string-width label)))
              (left (/ padding 2)))
         (concat (make-string left ?\s) label
                 (make-string (- padding left) ?\s)))
     (make-string width ?■))
   'face
   (if label
       (let ((rgb (color-values color)))
         `(:background ,color
           :foreground ,(if (and rgb
                                 (> (+ (* 0.2126 (nth 0 rgb))
                                       (* 0.7152 (nth 1 rgb))
                                       (* 0.0722 (nth 2 rgb)))
                                    32767))
                            "#000000" "#ffffff")))
     `(:foreground ,color))
   'help-echo help))

(defun deterred-indicator--format-value (value)
  "Format VALUE for display without changing the stored value.

Print finite floats of magnitude at least one with one decimal place,
and smaller nonzero floats with two significant digits after leading
zeros.  Print float zero as 0.0.  Use `prin1-to-string' for other values,
including integers and objects containing floats."
  (cond
   ((not (and (floatp value) (deterred-indicator--finite-number-p value)))
    (prin1-to-string value))
   ((zerop value) "0.0")
   ((>= (abs value) 1) (format "%.1f" value))
   (t
    (let* ((scientific (format "%.1e" value))
           (exponent (string-to-number
                      (substring scientific (1+ (string-match "e" scientific))))))
      (format (format "%%.%df" (- 1 exponent)) value)))))

(defun deterred-indicator-render-obj (result _context)
  "Return the printed `:value' of RESULT, rounding scalar floats for display.

RESULT is a normalized indicator result plist.  CONTEXT is unused."
  (deterred-indicator--format-value (plist-get result :value)))

(defun deterred-indicator-render-bar (result context)
  "Return a fixed-width bar and the numeric value of RESULT.

RESULT is a normalized `bar' result plist.  CONTEXT contains the
indicator-wide automatic `:max'.  Explicit `:min' and `:max' in
RESULT override the scale.  The bar starts at zero, clipped to the
scale; the value printed to its right is never clipped."
  (let* ((value (plist-get result :value))
         (limits (deterred-indicator--bar-limits result context))
         (zero (deterred-indicator--bar-position 0 (car limits) (cdr limits)))
         (end (deterred-indicator--bar-position value (car limits) (cdr limits)))
         (left (min zero end))
         (right (max zero end)))
    (concat (make-string left ?\s)
            (deterred-indicator--bar-segment
             (- right left) (deterred-indicator--bar-color nil context)
             nil (deterred-indicator--format-value value))
            (make-string (- deterred-indicator-bar-width right) ?\s)
            "  " (deterred-indicator--format-value value))))

(defun deterred-indicator-render-bar-stacked (result context)
  "Return a stacked bar, its total, and any required legend for RESULT.

RESULT's `:value' is an alist of category strings and numeric values.
CONTEXT supplies the indicator-wide `:max' and a `:colors' alist.
Explicit `:min' and `:max' in RESULT override the scale, unless
CONTEXT's `:normalize' is non-nil.  Normalization uses each row's
negative and positive totals as its limits, preserving actual values.
An all-zero stack remains blank.

Positive and negative values stack separately from zero.  Clip their
visible portions to the scale.  Center names in segments where they
fit; show the remaining names and values in a legend to the right.
Each segment also has a tooltip with its name and actual value."
  (let* ((values (plist-get result :value))
         (limits (if (plist-get context :normalize)
                     (deterred-indicator--stack-limits values)
                   (deterred-indicator--bar-limits result context)))
         (positive 0)
         (negative 0)
         segments legend)
    (dolist (entry values)
      (let* ((name (car entry))
             (value (cdr entry))
             (label (replace-regexp-in-string "[\n\r\t]+" " " name))
             (color (deterred-indicator--bar-color name context))
             (start (if (< value 0) negative positive))
             (end (+ start value))
             (left (deterred-indicator--bar-position
                    (min start end) (car limits) (cdr limits)))
             (right (deterred-indicator--bar-position
                     (max start end) (car limits) (cdr limits)))
             (width (- right left))
             (inline (and (> width 0)
                          (>= width deterred-indicator-bar-label-min-width)
                          (<= (string-width label) width)))
             (help (format "%s: %s" label (deterred-indicator--format-value value))))
        (if (< value 0) (setq negative end) (setq positive end))
        (when (> width 0)
          (push (list left right
                      (deterred-indicator--bar-segment
                       width color (if inline label "") help))
                segments))
        (unless inline
          (push (concat (deterred-indicator--bar-segment 1 color nil help)
                        " " help)
                legend))))
    (let ((position 0)
          parts)
      (dolist (segment (sort segments (lambda (a b) (< (car a) (car b)))))
        (push (make-string (- (car segment) position) ?\s) parts)
        (push (nth 2 segment) parts)
        (setq position (nth 1 segment)))
      (push (make-string (- deterred-indicator-bar-width position) ?\s) parts)
      (concat (apply #'concat (nreverse parts))
              "  " (deterred-indicator--format-value (+ positive negative))
              (when legend
                (concat "  " (string-join (nreverse legend) "  ")))))))

(defun deterred-indicator--timeline-time (seconds)
  "Format SECONDS from midnight as HH:MM, including 24:00."
  (format "%02d:%02d" (/ (truncate seconds) 3600)
          (% (/ (truncate seconds) 60) 60)))

(defun deterred-indicator--timeline-ruler (&optional interval)
  "Return a time-of-day ruler for INTERVAL seconds per timeline cell.

INTERVAL defaults to `deterred-indicator-timeline-interval'.  Place
labels at cell boundaries, leaving at least one column between them."
  (let* ((interval (or interval deterred-indicator-timeline-interval))
         (cell-width (max 1 (string-width deterred-timeline-symbol)))
         (width (* (/ 86400 interval) cell-width))
         (stride (ceiling 6 cell-width))
         (ruler (make-string width ?\s)))
    (cl-loop for cell from 0 below (/ 86400 interval) by stride
             for position = (* cell cell-width)
             when (<= (+ position 5) width)
             do (store-substring ruler position
                                 (deterred-indicator--timeline-time (* cell interval))))
    ruler))

(defun deterred-indicator-render-timeline (result context)
  "Return a shaded time-of-day timeline for RESULT using CONTEXT.

RESULT's `:value' contains equal-width (START END VALUE) buckets;
see `deterred-indicator--resample-timeline'.  Resample using `:aggregate'
and `deterred-indicator-timeline-interval', with one glyph per interval.
CONTEXT supplies the shared `:max' and combination `:color'; RESULT's
`:min' and `:max' override the scale.  When CONTEXT's `:normalize' is
non-nil, use zero and this row's largest resampled value instead.
Zero rows remain blank.  Tooltips retain actual times and values,
including for blank cells.  Empty source data displays \"No data\"."
  (if (null (plist-get result :value))
      "No data"
    (let* ((buckets (deterred-indicator--resample-timeline
                     (plist-get result :value) deterred-indicator-timeline-interval
                     (plist-get result :aggregate)))
           (limits (if (plist-get context :normalize)
                       (cons 0 (apply #'max 0 (mapcar #'caddr buckets)))
                     (deterred-indicator--bar-limits result context)))
           (minimum (car limits))
           (maximum (cdr limits))
           (color (deterred-indicator--bar-color nil context))
           (background (face-background 'default nil t))
           (cell-width (max 1 (string-width deterred-timeline-symbol))))
      (unless (and background (color-values background))
        (setq background "#ffffff"))
      (mapconcat
       (lambda (bucket)
         (pcase-let* ((`(,start ,end ,value) bucket)
                      (coefficient (if (<= maximum minimum) 0
                                     (max 0.0 (min 1.0 (/ (- value minimum)
                                                          (float (- maximum minimum)))))))
                      (cell (deterred-timeline--make-elem color coefficient background)))
           (propertize (concat cell
                               (make-string (max 0 (- cell-width (string-width cell))) ?\s))
                       'help-echo (format "%s–%s: %s"
                                          (deterred-indicator--timeline-time start)
                                          (deterred-indicator--timeline-time end)
                                          (deterred-indicator--format-value value)))))
       buckets ""))))

(defvar deterred-indicator-render
  '((obj . deterred-indicator-render-obj)
    (bar . deterred-indicator-render-bar)
    (bar-stacked . deterred-indicator-render-bar-stacked)
    (timeline . deterred-indicator-render-timeline))
  "Alist of indicator result kinds and rendering functions.

Each key is a kind symbol.  Each function accepts two plists:
- RESULT - the normalized indicator output, with `:kind', `:value',
  and optional `:min', `:max', and timeline `:aggregate';
- CONTEXT - shared information for this indicator's results:
  - `:max' - the maximum value, stacked total, or resampled timeline value;
  - `:color' - the current parameter combination's bar or timeline color;
  - `:colors' - an alist of stacked category strings and colors;
  - `:normalize' - scale each stack or timeline to its own maximum.

Return a string to insert in the result view, optionally with text
properties.  See `deterred-indicator-define' for result kinds.")

;;; Result evaluation

(defun deterred-indicator--normalize-result (value)
  "Convert indicator VALUE to a result plist.

Return a plist with `:kind' and `:value', retaining any extra keys.
A keyword plist without `:kind' defaults to `obj'.  Other values
become (:kind obj :value VALUE)."
  (if (and (proper-list-p value)
           (cl-evenp (length value))
           (cl-loop for (key _) on value by #'cddr always (keywordp key)))
      (let ((result (plist-put (copy-sequence value)
                               :kind (or (plist-get value :kind) 'obj))))
        (unless (plist-member result :value)
          (setq result (plist-put result :value nil)))
        result)
    (list :kind 'obj :value value)))

(defun deterred-indicator--validate-result (result)
  "Validate normalized indicator RESULT and return it.

RESULT is a plist from `deterred-indicator--normalize-result'.
Signal an error for unregistered kinds, invalid values, or non-numeric
limits.  Stacks contain (NAME . NUMBER) pairs with string names;
timelines follow `deterred-indicator--validate-timeline'."
  (let ((kind (plist-get result :kind))
        (value (plist-get result :value)))
    (unless (assq kind deterred-indicator-render)
      (error "Unknown indicator result kind: %S" kind))
    (when (eq kind 'bar)
      (unless (deterred-indicator--finite-number-p value)
        (error "A bar value must be a finite number")))
    (when (eq kind 'bar-stacked)
      (unless (and (proper-list-p value)
                   (seq-every-p
                    (lambda (entry)
                      (and (consp entry) (stringp (car entry))
                           (deterred-indicator--finite-number-p (cdr entry))))
                    value))
        (error "A stacked bar requires an alist of (NAME . NUMBER) pairs")))
    (when (eq kind 'timeline)
      (deterred-indicator--validate-timeline value)
      (unless (memq (plist-get result :aggregate) '(nil mean sum))
        (error "Timeline aggregation must be mean or sum")))
    (when (memq kind '(bar bar-stacked timeline))
      (dolist (key '(:min :max))
        (when (and (plist-get result key)
                   (not (deterred-indicator--finite-number-p
                         (plist-get result key))))
          (error "%s must be a finite number" key)))
      (when (and (plist-get result :max)
                 (< (plist-get result :max) (or (plist-get result :min) 0)))
          (error "Display maximum %s is below minimum %s"
               (plist-get result :max) (or (plist-get result :min) 0)))))
  result)

(defun deterred-indicator--result-maximum (result)
  "Return the scale maximum of normalized RESULT, or zero for objects.

Use the total for stacked bars and the maximum resampled value for
timelines at `deterred-indicator-timeline-interval'."
  (pcase (plist-get result :kind)
    ('bar (plist-get result :value))
    ('bar-stacked (apply #'+ (mapcar #'cdr (plist-get result :value))))
    ('timeline (apply #'max 0 (mapcar #'caddr
                                     (deterred-indicator--resample-timeline
                                      (plist-get result :value)
                                      deterred-indicator-timeline-interval
                                      (plist-get result :aggregate)))))
    (_ 0)))

(defun deterred-indicator--result-context (rows)
  "Return shared rendering settings for evaluated ROWS.

Each row has a normalized `:result' or an `:error' string.
Return a plist with the following keys:
- `:max' - the maximum successful bar value, stacked total, or
  resampled timeline value, at least zero;
- `:colors' - an alist from stacked category names to color strings,
  assigned in first-seen order from `deterred-indicator-bar-colors'."
  (let ((maximum 0)
        (palette (or deterred-indicator-bar-colors '("#5f87d7")))
        colors)
    (dolist (row rows)
      (when-let ((result (plist-get row :result)))
        (condition-case nil
            (setq maximum (max maximum (deterred-indicator--result-maximum result)))
          ;; Resampling errors are displayed by the renderer for the affected row.
          (error nil))
        (when (eq (plist-get result :kind) 'bar-stacked)
          (dolist (entry (plist-get result :value))
            (unless (assoc (car entry) colors)
              (push (cons (car entry)
                          (nth (mod (length colors) (length palette)) palette))
                    colors))))))
    (list :max maximum :colors (nreverse colors))))

(defun deterred-indicator--evaluate (indicators combinations)
  "Evaluate INDICATORS for each of the parameter COMBINATIONS.

INDICATORS is a list of keys from `deterred-indicators'.
COMBINATIONS is the output of `deterred-indicator-aggregate-params';
see that function for normal and pivot groups.

Return a list of plists with the following keys:
- `:key' - the indicator key;
- `:title' - the indicator's display title;
- `:group' - its selection group name;
- `:rows' - a list of plists, one per combination:
  - `:names', `:params' - the combination's names and parameter alist;
  - `:result' - the normalized indicator result on success;
  - `:error' - an error message on failure, instead of `:result';
- `:context' - shared limits and colors from
  `deterred-indicator--result-context'.

Evaluate each combination once, passing parameters in the order
declared by the indicator.  A failed row does not stop other rows."
  (mapcar
   (lambda (key)
     (let ((indicator (alist-get key deterred-indicators)))
       (unless indicator (error "Indicator %s not found" key))
       (let* ((keys (mapcar (lambda (param) (plist-get (cdr param) :key))
                            (nth 2 indicator)))
              (rows
               (mapcar
                (lambda (combination)
                  (let ((row (copy-tree combination)))
                    (condition-case err
                        (let* ((args (mapcar (lambda (param)
                                              (alist-get param (plist-get row :params)))
                                            keys))
                               (result (deterred-indicator--validate-result
                                        (deterred-indicator--normalize-result
                                         (apply (car indicator) args)))))
                          (unless (deterred-indicator--finite-number-p
                                   (deterred-indicator--result-maximum result))
                            (error "Indicator display maximum is not finite"))
                          (plist-put row :result result))
                      (error (plist-put row :error (error-message-string err))))))
                combinations)))
         (list :key key :title (nth 1 indicator)
               :group (deterred-indicator--group (cons key indicator)) :rows rows
               :context (deterred-indicator--result-context rows)))))
   indicators))

;;; Query state

(defvar-local deterred-indicator-groups-enabled nil
  "List of indicator group names enabled in this query.

These select indicator categories, independently of parameter pivot groups.")

(defun deterred-indicator-query--active-indicators ()
  "Return selected indicator keys whose indicator groups are enabled.

Selections in disabled groups remain in `deterred-indicators-enabled'."
  (seq-filter
   (lambda (key)
     (when-let ((indicator (assq key deterred-indicators)))
       (and (deterred-indicator--available-p indicator deterred-indicator-query--view)
            (member (deterred-indicator--group indicator)
                    deterred-indicator-groups-enabled))))
   deterred-indicators-enabled))

(defvar-local deterred-indicator-pivot-groups nil
  "Ordered list of pivot groups in the current indicator query.

Each element is a `deterred-indicator-pivot-group' instance.  Each
parameter key belongs to exactly one pivot.  Normal groups keep their
cached values when a parameter moves to another pivot or its
indicator is disabled.

See `deterred-indicator-aggregate-params' for normal and pivot groups.")

(defvar-local deterred-indicator-query--next-id 0
  "Last integer ID assigned to a normal or pivot group in this buffer.

See `deterred-indicator-aggregate-params' for normal and pivot groups.")

(defvar-local deterred-indicator-query--results nil
  "Last executed results for the displayed view.")

(defvar-local deterred-indicator-query--other-view nil
  "Selections, cached results and folds for the view currently hidden.")

(defvar-local deterred-indicator-query--daily-range nil
  "Parameter group holding the two global Daily date fields.")

(defvar-local deterred-indicator-query--daily-sets nil
  "Alist mapping daily indicator keys to their ordered filter sets.
Each set is a `deterred-indicator-group' with independent filter values.")

(defvar-local deterred-indicator-query--option-cache nil
  "Last selection and resolved widget definitions for each view.")

(defvar deterred-indicator-query--reuse-options nil
  "Non-nil while redrawing cached views without reopening data sources.")

(defvar-local deterred-indicator-query--normalized-indicators nil
  "Indicator keys whose stacked bars or timelines use per-row scales.

Normalization affects rendering only.  Keep this selection across
result refreshes and executions; stored indicator values stay unchanged.")

(defvar-local deterred-indicator-query--window-configuration nil
  "Window configuration to restore when this query is closed.")

(defun deterred-indicator-query--new-group ()
  "Make an empty normal group for the current query.

Return a `deterred-indicator-group' instance with a new integer ID,
an empty name, and nil parameters.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (make-deterred-indicator-group
   :id (cl-incf deterred-indicator-query--next-id) :name ""))

(defun deterred-indicator-query--new-pivot ()
  "Make an empty pivot group for the current query.

Return a `deterred-indicator-pivot-group' instance with a new integer
ID, no assigned parameter keys, and one empty normal group.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (make-deterred-indicator-pivot-group
   :id (cl-incf deterred-indicator-query--next-id)
   :groups (list (deterred-indicator-query--new-group))))

(defun deterred-indicator-query--daily-dates ()
  "Return the date field owner, defaulting to the last 365 local dates."
  (or deterred-indicator-query--daily-range
      (let ((today (decode-time)))
        (setq deterred-indicator-query--daily-range
              (make-deterred-indicator-group
               :params (list (cons 'start-date (deterred-indicator--date-interval-boundary
                                                today -364 'd))
                             (cons 'end-date (1- (deterred-indicator--date-interval-boundary
                                                 today 1 'd)))))))))

(defun deterred-indicator-query--filter-sets (key)
  "Return the filter sets for KEY, creating its initial set if necessary."
  (or (alist-get key deterred-indicator-query--daily-sets)
      (setf (alist-get key deterred-indicator-query--daily-sets)
            (list (deterred-indicator-query--new-group)))))

(defun deterred-indicator-query--add-set (key)
  "Append an empty filter set for KEY."
  (setf (alist-get key deterred-indicator-query--daily-sets)
        (append (deterred-indicator-query--filter-sets key)
                (list (deterred-indicator-query--new-group)))))

(defun deterred-indicator-query--delete-set (key set)
  "Remove SET from KEY's filter sets."
  (let ((sets (deterred-indicator-query--filter-sets key)))
    (unless (cdr sets) (user-error "Keep one filter set per indicator"))
    (setf (alist-get key deterred-indicator-query--daily-sets) (delq set sets))))

(defun deterred-indicator--expand-daily-series (series index)
  "Validate sparse SERIES and expand it in calendar order using date INDEX."
  (let ((missing (plist-get series :missing))
        (unit (plist-get series :unit))
        (observations (plist-get series :values)))
    (unless (and (plist-member series :values) (proper-list-p observations)
                 (plist-member series :missing)
                 (or (null missing) (deterred-indicator--finite-number-p missing))
                 (or (null unit) (stringp unit)))
      (error "Daily evaluators must return dated values and a missing-day default"))
    (let* ((count (hash-table-count index))
           (values (make-vector count missing))
           (seen (make-bool-vector count nil)))
      (dolist (pair observations)
        (let ((i (and (consp pair) (gethash (car pair) index))))
          (unless (and i (not (aref seen i))
                       (or (null (cdr pair)) (deterred-indicator--finite-number-p (cdr pair))))
            (error "Invalid or duplicate daily measurement: %S" pair))
          (aset seen i t)
          (aset values i (cdr pair))))
      (list :unit unit :values values))))

(defun deterred-indicator--daily-series (entry params range days index)
  "Evaluate ENTRY with filter PARAMS over RANGE.
DAYS holds one pair of bounds per date.  INDEX gives each date's position."
  (let ((keys (mapcar (lambda (spec) (plist-get (cdr spec) :key)) (nth 3 entry)))
        (provider (nth 6 entry)))
    (cl-flet ((args (bounds)
                (let ((values (append bounds params)))
                  (mapcar (lambda (key) (alist-get key values)) keys))))
      (if (eq provider t)
          (list :values
                (vconcat
                 (cl-loop for day in days
                          for raw = (apply (nth 1 entry) (args day))
                          for result = (deterred-indicator--normalize-result raw)
                          for value = (plist-get result :value)
                          unless (and (memq (plist-get result :kind) '(bar obj))
                                      (or (null value) (deterred-indicator--finite-number-p value)))
                          do (error "Daily scalar must be numeric or unknown on %s"
                                    (format-time-string "%F" (alist-get 'start-date day)))
                          collect value)))
        (deterred-indicator--expand-daily-series (apply provider (args range)) index)))))

(defun deterred-indicator-query--evaluate-daily (indicators)
  "Calculate one calendar per filter set of INDICATORS."
  (let* ((input (deterred-indicator-group-params (deterred-indicator-query--daily-dates)))
         (days (deterred-indicator--date-intervals
                (alist-get 'start-date input) (alist-get 'end-date input) "1d"))
         (start (alist-get 'start-date (car days)))
         (end (alist-get 'end-date (car (last days))))
         (range (list (cons 'start-date start) (cons 'end-date end)))
         (dates (vconcat (mapcar (lambda (day) (format-time-string "%F" (alist-get 'start-date day))) days)))
         (index (make-hash-table :test #'equal))
         sections)
    (cl-loop for i from 0 for date across dates do (puthash date i index))
    (dolist (key indicators)
      (let ((entry (assq key deterred-indicators)) rows)
        (cl-loop for set in (deterred-indicator-query--filter-sets key) for n from 1 do
                 (let* ((name (deterred-indicator-group-name set))
                        (series (condition-case err
                                    (deterred-indicator--daily-series
                                     entry (deterred-indicator-group-params set) range days index)
                                  (error (list :error (error-message-string err))))))
                   (push (plist-put series :name (if (string-blank-p (or name "")) (format "Set %d" n) name))
                         rows)))
        (push (list :key key :title (deterred-indicator--title entry)
                    :group (deterred-indicator--group entry)
                    :daily-thresholds (copy-sequence (deterred-indicator--daily-thresholds entry))
                    :rows (nreverse rows))
              sections)))
    (list :dates dates :offset (mod (1- (decoded-time-weekday (decode-time start))) 7)
          :sections (nreverse sections))))

(defun deterred-indicator-query--ensure-param-groups (params)
  "Assign previously unseen parameter keys from PARAMS to the first pivot.

PARAMS is an alist returned by `deterred-indicator--resolve-params'.
Initialize `deterred-indicator-pivot-groups' with one pivot and one
normal group if it is empty.  Preserve existing assignments,
including those for disabled indicators.  Do not render widgets.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (unless deterred-indicator-pivot-groups
    (setq deterred-indicator-pivot-groups
          (list (deterred-indicator-query--new-pivot))))
  (dolist (param params)
    (let ((key (car param)))
      (unless (seq-some
               (lambda (pivot)
                 (memq key (deterred-indicator-pivot-group-keys pivot)))
               deterred-indicator-pivot-groups)
        (setf (deterred-indicator-pivot-group-keys
               (car deterred-indicator-pivot-groups))
              (append (deterred-indicator-pivot-group-keys
                       (car deterred-indicator-pivot-groups))
                      (list key)))))))

(defun deterred-indicator-query--prepare-params ()
  "Resolve fields for the current view, retaining them across view switches.
Normal uses one shared list of fields and assigns them to pivots.
Daily returns each indicator's own filter fields or its source error."
  (let* ((keys (deterred-indicator-query--active-indicators))
         (cached (alist-get deterred-indicator-query--view deterred-indicator-query--option-cache)))
    (if (and deterred-indicator-query--reuse-options cached (equal keys (car cached)))
        (cdr cached)
      (let ((params
             (if (eq deterred-indicator-query--view 'daily)
                 (cl-loop for key in keys collect
                          (cons key (condition-case err
                                        (seq-remove (lambda (field) (memq (car field) '(start-date end-date)))
                                                    (deterred-indicator--resolve-params (list key)))
                                      (error (error-message-string err)))))
               (let ((fields (deterred-indicator--resolve-params keys)))
                 (deterred-indicator-query--ensure-param-groups fields)
                 fields))))
        (setf (alist-get deterred-indicator-query--view deterred-indicator-query--option-cache)
              (cons keys params))
        params))))

(defun deterred-indicator-query--add-pivot ()
  "Append an empty pivot to `deterred-indicator-pivot-groups'.

Return the new `deterred-indicator-pivot-group' instance, containing
one empty normal group and no assigned keys.  Do not render widgets.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (let ((pivot (deterred-indicator-query--new-pivot)))
    (setq deterred-indicator-pivot-groups
          (append deterred-indicator-pivot-groups (list pivot)))
    pivot))

(defun deterred-indicator-query--add-group (pivot)
  "Append an empty normal group to PIVOT.

PIVOT is a `deterred-indicator-pivot-group' instance in the current
query.  Return the new `deterred-indicator-group' instance, with an
empty name and nil parameters.  Do not render widgets.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (let ((group (deterred-indicator-query--new-group)))
    (setf (deterred-indicator-pivot-group-groups pivot)
          (append (deterred-indicator-pivot-group-groups pivot)
                  (list group)))
    group))

(defun deterred-indicator-query--delete-pivot (pivot)
  "Delete PIVOT and move its parameter keys to the first surviving pivot.

PIVOT is a `deterred-indicator-pivot-group' instance in the current
query.  Move all its keys, including those for disabled indicators,
but discard its normal groups and their values.  Signal a user error
if PIVOT is the last pivot.  Do not render widgets.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (unless (cdr deterred-indicator-pivot-groups)
    (user-error "Keep at least one pivot group"))
  (setq deterred-indicator-pivot-groups
        (delq pivot deterred-indicator-pivot-groups))
  (let ((first (car deterred-indicator-pivot-groups)))
    (setf (deterred-indicator-pivot-group-keys first)
          (append (deterred-indicator-pivot-group-keys first)
                  (deterred-indicator-pivot-group-keys pivot))))
  nil)

(defun deterred-indicator-query--delete-group (pivot group)
  "Delete normal GROUP from PIVOT.

PIVOT is a `deterred-indicator-pivot-group' instance in the current
query.  GROUP is one of its `deterred-indicator-group' instances.
Discard GROUP's name and values.  Signal a user error if GROUP is
the last normal group in PIVOT.  Do not render widgets.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (unless (cdr (deterred-indicator-pivot-group-groups pivot))
    (user-error "Keep at least one normal group per pivot"))
  (setf (deterred-indicator-pivot-group-groups pivot)
        (delq group (deterred-indicator-pivot-group-groups pivot)))
  nil)

(defun deterred-indicator-query--delete-all-groups (pivot)
  "Replace PIVOT's normal groups with one empty group and return it.

Keep PIVOT's parameter assignments, but discard all its group names
and cached values.  Do not render widgets.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (let ((group (deterred-indicator-query--new-group)))
    (setf (deterred-indicator-pivot-group-groups pivot) (list group))
    group))

(defun deterred-indicator-query--assign-param (key pivot)
  "Assign parameter KEY to PIVOT, preserving cached values in all groups.

KEY is a parameter symbol.  PIVOT is a
`deterred-indicator-pivot-group' instance in the current query.
Remove KEY from its previous pivot and append it to PIVOT's keys.
Normal groups retain their own values, allowing a parameter to move
away and back without losing edits.  Do not render widgets.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (dolist (old-pivot deterred-indicator-pivot-groups)
    (setf (deterred-indicator-pivot-group-keys old-pivot)
          (delq key (deterred-indicator-pivot-group-keys old-pivot))))
  (setf (deterred-indicator-pivot-group-keys pivot)
        (append (deterred-indicator-pivot-group-keys pivot) (list key)))
  nil)

(defun deterred-indicator-query--add-date-intervals
    (pivot &optional start end interval)
  "Add date interval groups to PIVOT, prompting for omitted arguments.

START and END are inclusive date-widget timestamps.  INTERVAL uses
`deterred-indicator--parse-date-interval' syntax.  Both `start-date'
and `end-date' must be active parameters; assign them to PIVOT.

Return the newly created normal groups, each containing only its
date parameters and named by `deterred-indicator--date-interval-name'.
Append them to existing groups, replacing a sole
unnamed group only when all its parameter values are nil.  Preserve
other groups and cached values.  Do not render widgets.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (unless (memq pivot deterred-indicator-pivot-groups)
    (user-error "The pivot group is no longer part of this query"))
  (let ((params (deterred-indicator--resolve-params
                 (deterred-indicator-query--active-indicators))))
    (unless (and (assq 'start-date params) (assq 'end-date params))
      (user-error "Select indicators with start-date and end-date parameters")))
  (let* ((start (or start (time-convert (org-read-date nil t nil "Start date: ") 'integer)))
         (end (or end (time-convert (org-read-date nil t nil "End date: ") 'integer)))
         (interval (or interval (read-string "Interval (1d, 1w, 1m, 1y): " "1m")))
         (ranges (deterred-indicator--date-intervals start end interval))
         (groups (mapcar (lambda (params)
                           (let ((group (deterred-indicator-query--new-group)))
                             (setf (deterred-indicator-group-params group) params
                                   (deterred-indicator-group-name group)
                                   (deterred-indicator--date-interval-name params interval))
                             group))
                         ranges))
         (existing (deterred-indicator-pivot-group-groups pivot)))
    (when (and (= (length existing) 1)
               (string-blank-p (or (deterred-indicator-group-name (car existing)) ""))
               (seq-every-p (lambda (param) (null (cdr param)))
                            (deterred-indicator-group-params (car existing))))
      (setq existing nil))
    (dolist (key '(start-date end-date))
      (deterred-indicator-query--assign-param key pivot))
    (setf (deterred-indicator-pivot-group-groups pivot) (append existing groups))
    groups))

;;; Query rendering

(defvar-local deterred-indicator-query--params-range nil
  "Cons cell of markers delimiting the contents of the Params section.

The car is the start marker, after the section heading.  The cdr is
the end marker, before the Actions section.  The value is nil before
the Params section is rendered.")

(defvar-local deterred-indicator-query--params-widgets nil
  "List of root widgets owned by the Params section.

These include parameter fields, group names, assignment selectors,
and buttons.  Delete them with `widget-delete' before replacing the
section so their fields and overlays are removed as well.

See `deterred-indicator-aggregate-params' for normal and pivot groups.")

(defvar-local deterred-indicator-query--results-range nil
  "Cons cell of start and end markers for the Results section, or nil.")

(defvar-local deterred-indicator-query--results-widgets nil
  "Root widgets in the Results section, deleted before its refresh.")

(defvar-local deterred-indicator-query--controls-range nil
  "Start and end markers for group and indicator selection controls.")

(defvar-local deterred-indicator-query--controls-widgets nil
  "Root widgets in the group and indicator selection controls.")

(defvar-local deterred-indicator-query--interval-widget nil
  "The Interval control, preserved when selections and Params refresh.")

(defvar-local deterred-indicator-query--group-widget nil
  "The current indicator-group checklist widget.")

(defvar-local deterred-indicator-query--indicator-widgets nil
  "Alist from enabled indicator group names to their checklist widgets.")

(defvar-local deterred-indicator-query--folds nil
  "Saved outline states keyed by semantic heading paths.
Retain removed selection headings so toggling their groups back on
restores their folds.  See `deterred-indicator-query--fold-state'.")

(defun deterred-indicator-query--headings ()
  "Return heading identities and positions in the current query buffer.
Each element is (PATH POSITION LEVEL).  PATH uses the text property
`deterred-indicator-heading' where present, otherwise heading text
and its occurrence among siblings.  Parent paths distinguish equal
normal-group headings in different pivots."
  (save-excursion
    (goto-char (point-min))
    (let ((counts (make-hash-table :test #'equal)) parents headings)
      (while (re-search-forward (concat "^\\(?:" outline-regexp "\\)") nil t)
        (goto-char (match-beginning 0))
        (let* ((position (point))
               (level (funcall outline-level)))
          (while (and parents (>= (caar parents) level)) (pop parents))
          (let* ((parent (cdar parents))
                 (identity (or (get-text-property position 'deterred-indicator-heading)
                               (list 'heading level
                                     (buffer-substring-no-properties position (line-end-position)))))
                 (base (append parent (list identity)))
                 (occurrence (gethash base counts 0))
                 (path (append parent (list (list identity occurrence)))))
            (puthash base (1+ occurrence) counts)
            (push (cons level path) parents)
            (push (list path position level) headings)))
        (forward-line 1))
      (nreverse headings))))

(defun deterred-indicator-query--fold-state ()
  "Save and return the current query's outline state.
Return an alist whose keys are semantic heading paths from
`deterred-indicator-query--headings' and whose values are:
- `closed': the entire subtree is folded;
- `entry': only the heading's body is hidden, with children visible;
- `open': the heading's body is visible.

Ignore headings hidden by a parent.  Retain previously saved states
for headings temporarily removed by indicator-group selection."
  (save-excursion
    (dolist (heading (deterred-indicator-query--headings))
      (goto-char (cadr heading))
      (unless (outline-invisible-p (point))
        (setf (alist-get (car heading) deterred-indicator-query--folds nil nil #'equal)
              (if (not (outline-invisible-p (line-end-position))) 'open
                (if (save-excursion
                      (outline-next-heading)
                      (and (not (eobp))
                           (> (funcall outline-level) (nth 2 heading))
                           (not (outline-invisible-p (point)))))
                    'entry
                  'closed))))))
  (copy-tree deterred-indicator-query--folds))

(defun deterred-indicator-query--restore-fold-state (state)
  "Restore query outline STATE after replacing any section's contents.
STATE is the alist returned by `deterred-indicator-query--fold-state'.
Keep newly added headings open unless a folded parent contains them.
Stable pivot/group IDs preserve folds when display numbers change."
  (setq deterred-indicator-query--folds (copy-tree state))
  (save-excursion
    (outline-show-all)
    (dolist (heading (reverse (deterred-indicator-query--headings)))
      (goto-char (cadr heading))
      (pcase (alist-get (car heading) state nil nil #'equal)
        ('closed (outline-hide-subtree))
        ('entry (outline-hide-entry))))))

(defun deterred-indicator-query--render-param (group param)
  "Render parameter PARAM for normal GROUP.

GROUP is a `deterred-indicator-group' instance.  PARAM is an entry
from the alist returned by `deterred-indicator--resolve-params'.
Call its widget function with its resolved keyword arguments.

Bind `deterred-indicator-params' to GROUP's values during rendering
and widget notifications, saving changes back to GROUP afterward.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (let ((create (symbol-function 'widget-create))
        (deterred-indicator-params (deterred-indicator-group-params group)))
    ;; As in the timeline, adapt legacy widgets without changing their API.
    ;; Renderers need not return their widgets (the date renderer does not).
    (cl-letf (((symbol-function 'widget-create)
               (lambda (&rest args)
                 (let* ((widget (apply create args))
                        (notify (widget-get widget :notify)))
                   (widget-put widget :deterred-indicator-group group)
                   (widget-put widget :deterred-indicator-key (car param))
                   (when notify
                     (widget-put
                      widget :notify
                      (lambda (&rest notify-args)
                        (let ((deterred-indicator-params
                               (deterred-indicator-group-params group)))
                          (unwind-protect
                              (apply notify notify-args)
                            (setf (deterred-indicator-group-params group)
                                  deterred-indicator-params))))))
                   widget))))
      (apply (cadr param) (cddr param)))
    (setf (deterred-indicator-group-params group) deterred-indicator-params)))

(defun deterred-indicator-query--render-assignments (params)
  "Render a pivot selector for each parameter in PARAMS.

PARAMS is an alist returned by `deterred-indicator--resolve-params'.
The selectors assign keys to `deterred-indicator-pivot-groups' and
refresh the Params section when an assignment changes.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (when params
    (insert "Parameter assignments\n"))
  (dolist (param params)
    (let* ((key (car param))
           (owner (seq-find
                   (lambda (pivot)
                     (memq key (deterred-indicator-pivot-group-keys pivot)))
                   deterred-indicator-pivot-groups)))
      (apply #'widget-create 'menu-choice
             :tag (format "%s (%s)" (plist-get (cddr param) :name) key)
             :format "%t: %[%v%]\n"
             :value (deterred-indicator-pivot-group-id owner)
             :deterred-indicator-key key
             :deterred-indicator-role 'assignment
             :notify
             (lambda (widget &rest _)
               (deterred-indicator-query--assign-param
                key (seq-find
                     (lambda (pivot)
                       (eql (widget-value widget)
                            (deterred-indicator-pivot-group-id pivot)))
                     deterred-indicator-pivot-groups))
               (deterred-indicator-query--refresh-params))
             (cl-loop for pivot in deterred-indicator-pivot-groups
                      for index from 1
                      collect `(item :tag ,(format "Pivot group %d" index)
                                     :format "%t"
                                     ,(deterred-indicator-pivot-group-id pivot)))))))

(defun deterred-indicator-query--change-button (label function &rest args)
  "Render a LABEL button that applies FUNCTION to ARGS and refreshes Params."
  (widget-create 'push-button
                 :notify (lambda (&rest _)
                           (apply function args)
                           (deterred-indicator-query--refresh-params))
                 label))

(defun deterred-indicator-query--render-group-name (group)
  "Insert an editable name field owned by GROUP."
  (widget-create
   'editable-field :format "Name: %v\n" :size 30
   :value (string-trim (or (deterred-indicator-group-name group) ""))
   :deterred-indicator-group group :deterred-indicator-role 'group-name
   :notify (lambda (widget &rest _)
             (setf (deterred-indicator-group-name group)
                   (string-trim (widget-value widget))))))

(defun deterred-indicator-query--render-group (pivot group index params)
  "Render normal GROUP within PIVOT using parameter definitions PARAMS.

PIVOT is a `deterred-indicator-pivot-group' instance.  GROUP is one
of its `deterred-indicator-group' instances.  INDEX is its one-based
display number.  PARAMS is an alist returned by
`deterred-indicator--resolve-params'; render only keys assigned to PIVOT.

Render the optional name field, deletion button, and parameter widgets.
Disable deletion if GROUP is PIVOT's only normal group.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (insert (propertize
           (deterred-format "\n" (f-h3 (format "Group %d" index)) "\n")
           'deterred-indicator-heading (list 'group (deterred-indicator-group-id group))
           'rear-nonsticky '(deterred-indicator-heading)))
  (deterred-indicator-query--render-group-name group)
  (let ((delete (deterred-indicator-query--change-button
                 "Delete group" #'deterred-indicator-query--delete-group pivot group)))
    (unless (cdr (deterred-indicator-pivot-group-groups pivot))
      (widget-apply delete :deactivate)))
  (insert "\n")
  (dolist (param params)
    (when (memq (car param) (deterred-indicator-pivot-group-keys pivot))
      (deterred-indicator-query--render-param group param)
      (insert "\n"))))

(defun deterred-indicator-query--render-pivot (pivot index params)
  "Render PIVOT and its normal groups using parameter definitions PARAMS.

PIVOT is a `deterred-indicator-pivot-group' instance.  INDEX is its
one-based display number.  PARAMS is an alist returned by
`deterred-indicator--resolve-params'.

Render the pivot heading, deletion and addition buttons, and each
normal group with `deterred-indicator-query--render-group'.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (insert (propertize
           (deterred-format "\n" (f-h2 (format "Pivot group %d" index)) "\n")
           'deterred-indicator-heading (list 'pivot (deterred-indicator-pivot-group-id pivot))
           'rear-nonsticky '(deterred-indicator-heading)))
  (let ((delete (deterred-indicator-query--change-button
                 "Delete pivot group" #'deterred-indicator-query--delete-pivot pivot)))
    (unless (cdr deterred-indicator-pivot-groups)
      (widget-apply delete :deactivate)))
  (insert " ")
  (deterred-indicator-query--change-button
   "Add group" #'deterred-indicator-query--add-group pivot)
  (insert " ")
  (let ((button (deterred-indicator-query--change-button
                 "Add date intervals" #'deterred-indicator-query--add-date-intervals pivot)))
    (unless (and (assq 'start-date params) (assq 'end-date params))
      (widget-apply button :deactivate)))
  (insert " ")
  (deterred-indicator-query--change-button
   "Delete all groups" #'deterred-indicator-query--delete-all-groups pivot)
  (insert "\n")
  (cl-loop for group in (deterred-indicator-pivot-group-groups pivot)
           for group-index from 1 do
           (deterred-indicator-query--render-group
            pivot group group-index params)))

(defun deterred-indicator-query--render-daily-sets (params)
  "Insert independently editable filter sets using each indicator's PARAMS."
  (pcase-dolist (`(,key . ,fields) params)
    (let* ((entry (assq key deterred-indicators))
           (sets (deterred-indicator-query--filter-sets key)))
      (insert (deterred-format (f-h2 (concat (deterred-indicator--group entry) ": "
                                             (deterred-indicator--title entry)))) "\n")
      (deterred-indicator-query--change-button "Add filter set" #'deterred-indicator-query--add-set key)
      (insert "\n")
      (cl-loop for set in sets for n from 1 do
               (insert (propertize (deterred-format (f-h3 (format "Filter set %d" n)))
                                   'deterred-indicator-heading (list 'set (deterred-indicator-group-id set)))
                       "\n")
               (deterred-indicator-query--render-group-name set)
               (when (cdr sets)
                 (deterred-indicator-query--change-button "Delete filter set"
                                                         #'deterred-indicator-query--delete-set key set)
                 (insert "\n"))
               (if (stringp fields)
                   (insert (propertize fields 'face 'error) "\n")
                 (dolist (param fields)
                   (deterred-indicator-query--render-param set param)
                   (insert "\n")))))))

(defun deterred-indicator-query--render-params-1 (params)
  "Render the contents of the Params section using definitions PARAMS.

PARAMS is an alist returned by `deterred-indicator--resolve-params',
with keys already assigned to `deterred-indicator-pivot-groups'.
Render assignment selectors, group controls, and parameter widgets.
Record the section's widgets and boundary markers for later refresh.

See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (let ((start (point-marker))
        (create (symbol-function 'widget-create)))
    (cl-letf (((symbol-function 'widget-create)
               (lambda (&rest args)
                 (let ((widget (apply create args)))
                   (push widget deterred-indicator-query--params-widgets)
                   widget))))
      (if (eq deterred-indicator-query--view 'daily)
          (deterred-indicator-query--render-daily-sets params)
        (deterred-indicator-query--render-assignments params)
        (deterred-indicator-query--change-button
         "Add pivot group" #'deterred-indicator-query--add-pivot)
        (insert "\n")
        (cl-loop for pivot in deterred-indicator-pivot-groups
                 for index from 1 do
                 (deterred-indicator-query--render-pivot pivot index params))))
    (setq deterred-indicator-query--params-range (cons start (point-marker)))))

(defun deterred-indicator-query--render-params ()
  "Initialize and render the Params section, including its heading.

Prepare parameter definitions and assignments with
`deterred-indicator-query--prepare-params', then render the contents
with `deterred-indicator-query--render-params-1'."
  (let ((params (deterred-indicator-query--prepare-params)))
    (insert (deterred-format "\n" (f-h1 "Params") "\n"))
    (deterred-indicator-query--render-params-1 params)))

(defun deterred-indicator-query--refresh-params ()
  "Refresh an existing Params section after a query change.

Prepare parameter definitions and assignments with
`deterred-indicator-query--prepare-params'.  Delete the old widgets
before replacing their text, then render the prepared parameters
with `deterred-indicator-query--render-params-1'.  Preserve the
surrounding Controls and Actions sections.

Do nothing if the Params section has not been rendered yet."
  (when deterred-indicator-query--params-range
    (save-excursion
      (let ((inhibit-read-only t)
            (range deterred-indicator-query--params-range)
            (folds (deterred-indicator-query--fold-state))
            (params (deterred-indicator-query--prepare-params)))
        (dolist (widget deterred-indicator-query--params-widgets)
          (dolist (property '(value-overlay date-overlay))
            (when-let ((overlay (widget-get widget property)))
              (delete-overlay overlay)))
          (widget-delete widget))
        (setq deterred-indicator-query--params-widgets nil)
        (goto-char (car range))
        (delete-region (car range) (cdr range))
        (set-marker (car range) nil)
        (set-marker (cdr range) nil)
        (deterred-indicator-query--render-params-1 params)
        (widget-setup)
        (deterred-indicator-query--restore-fold-state folds)))))

(defun deterred-indicator-query--result-label (row index)
  "Return the display label for result ROW at one-based INDEX.

ROW contains the `:names' list from `deterred-indicator-aggregate-params'.
Use the combination number when all normal groups are unnamed."
  (let ((names (plist-get row :names)))
    (if (seq-some #'identity names)
        (format "%d. %s" index
                (mapconcat (lambda (name)
                             (replace-regexp-in-string
                              "[\n\r\t]+" " " (or name "Unnamed")))
                           names ", "))
      (format "Combination %d" index))))

(defun deterred-indicator-query--result-string (row context)
  "Return a rendered value or error message for ROW and CONTEXT.

ROW is an evaluated row from `deterred-indicator--evaluate'.
CONTEXT contains the indicator's shared display maximum and colors."
  (condition-case err
      (if-let ((message (plist-get row :error)))
          (propertize (concat "Error: " message) 'face 'error)
        (let* ((result (plist-get row :result))
               (renderer (alist-get (plist-get result :kind)
                                    deterred-indicator-render)))
          (unless renderer
            (error "Unknown indicator result kind: %S" (plist-get result :kind)))
          (funcall renderer result context)))
    (error (propertize (concat "Error: " (error-message-string err)) 'face 'error))))

(defun deterred-indicator-query--render-result-heading (section)
  "Render SECTION's group/title heading and optional Normalize checkbox.

SECTION follows `deterred-indicator--evaluate'.  Offer normalization
when at least one successful row is a stacked bar or timeline.
The checkbox changes display scales without evaluating indicators."
  (let* ((key (plist-get section :key))
         (group (or (plist-get section :group)
                    (deterred-indicator--group (assq key deterred-indicators)))))
    (insert (propertize
             (deterred-format (f-h2 (concat group ": " (plist-get section :title))))
             'deterred-indicator-heading (list 'result key)
             'rear-nonsticky '(deterred-indicator-heading))
            "\n")
    (when (seq-some (lambda (row)
                     (memq (plist-get (plist-get row :result) :kind)
                           '(bar-stacked timeline)))
                   (plist-get section :rows))
      (push
       (widget-create
        'checkbox
        :value (and (memq key deterred-indicator-query--normalized-indicators) t)
        :deterred-indicator-role 'normalize :deterred-indicator-key key
        :help-echo "Scale each row independently; keep its actual values"
        :notify (lambda (widget &rest _)
                  ;; The checkbox stays in place, but refresh deletes its markers.
                  (let ((position (point)))
                    (if (widget-value widget)
                        (cl-pushnew key deterred-indicator-query--normalized-indicators)
                      (setq deterred-indicator-query--normalized-indicators
                            (delq key deterred-indicator-query--normalized-indicators)))
                    (deterred-indicator-query--refresh-results)
                    (goto-char (min position (point-max))))))
       deterred-indicator-query--results-widgets)
      (insert " Normalize\n"))))

(defun deterred-indicator-query--sort-sections (sections)
  "Return SECTIONS in case-insensitive group and title order."
  (seq-sort-by
   (lambda (section)
     (downcase (or (plist-get section :group)
                   (deterred-indicator--group (assq (plist-get section :key) deterred-indicators)))))
   #'string<
   (seq-sort-by (lambda (section) (downcase (plist-get section :title))) #'string< sections)))

(defun deterred-indicator-query--render-calendars (results)
  "Insert daily RESULTS using the dates and scales of the executed query."
  (insert (deterred-format "\n" (f-h1 "Results") "\n"))
  (unless results (insert "No results yet. Press Execute to evaluate the selected indicators.\n"))
  (cl-loop
   for section in (deterred-indicator-query--sort-sections (plist-get results :sections))
   for index from 0
   for (positive negative) = (deterred-indicator-calendar--palette index)
   do (deterred-indicator-query--render-result-heading section)
   (let* ((deterred-indicator-calendar-positive-colors positive)
          (deterred-indicator-calendar-negative-colors negative)
          (thresholds (if (plist-member section :daily-thresholds)
                          (plist-get section :daily-thresholds)
                        (deterred-indicator--daily-thresholds
                         (assq (plist-get section :key) deterred-indicators))))
          (bands (deterred-indicator-calendar--fixed-bands thresholds))
          (rows (plist-get section :rows))
          (scales (deterred-indicator-calendar--scales rows))
          labeled)
     (dolist (row rows)
       (insert (deterred-format (f-h3 (plist-get row :name))) "\n")
       (if-let ((error (plist-get row :error)))
           (insert (propertize error 'face 'error) "\n")
         (let* ((unit (plist-get row :unit))
                (bounds (gethash unit scales)))
           (unless (member unit labeled)
             (deterred-indicator-calendar--legend bounds unit bands)
             (push unit labeled))
           (deterred-indicator-calendar--render
            (plist-get results :dates) (plist-get results :offset) row bounds bands)))))))

(defun deterred-indicator-query--render-results (results)
  "Insert the Results section for evaluated RESULTS.

RESULTS is the list returned by `deterred-indicator--evaluate'.
Render one subsection per indicator, with a row for each parameter
combination.  Sort subsections by group and then title, ignoring case.
Align the value columns within each subsection.
See `deterred-indicator-aggregate-params' for normal and pivot groups."
  (insert (deterred-format "\n" (f-h1 "Results") "\n"))
  (if (null results)
      (insert "No results yet. Press Execute to evaluate the selected indicators.\n")
    (let ((first t)
          (sections (deterred-indicator-query--sort-sections results)))
      (dolist (section sections)
        (unless first (insert "\n"))
        (setq first nil)
        (deterred-indicator-query--render-result-heading section)
        (let* ((rows (plist-get section :rows))
               (labels (cl-loop for row in rows for index from 1
                                collect (deterred-indicator-query--result-label row index)))
               (width (apply #'max 0 (mapcar #'string-width labels)))
               (context (plist-put
                         (copy-sequence (plist-get section :context)) :normalize
                         (memq (plist-get section :key)
                               deterred-indicator-query--normalized-indicators))))
          (if (null rows)
              (insert "No parameter combinations.\n")
            (when (seq-some (lambda (row)
                              (eq (plist-get (plist-get row :result) :kind) 'timeline))
                            rows)
              (insert (make-string (+ width 2) ?\s)
                      (deterred-indicator--timeline-ruler) "\n"))
            (cl-loop for row in rows for label in labels for index from 1 do
                     (insert label (make-string (- width (string-width label)) ?\s)
                             ": "
                             (deterred-indicator-query--result-string
                              row (deterred-indicator--combination-context context index))
                             "\n"))))))))

(defun deterred-indicator-query--refresh-results ()
  "Replace the Results section with `deterred-indicator-query--results'.

Create the section at the end of the buffer if it does not exist.
Delete old result widgets before replacing their text.  Keep parameter
widgets, query controls, normalization choices and heading folds intact."
  (save-excursion
    (let ((inhibit-read-only t)
          (range deterred-indicator-query--results-range)
          (folds (deterred-indicator-query--fold-state)))
      (mapc #'widget-delete deterred-indicator-query--results-widgets)
      (setq deterred-indicator-query--results-widgets nil)
      (if range
          (progn
            (goto-char (car range))
            (delete-region (car range) (cdr range))
            (set-marker (car range) nil)
            (set-marker (cdr range) nil))
        (goto-char (point-max)))
      (let ((start (point-marker)))
        (if (eq deterred-indicator-query--view 'daily)
            (deterred-indicator-query--render-calendars deterred-indicator-query--results)
          (deterred-indicator-query--render-results deterred-indicator-query--results))
        (setq deterred-indicator-query--results-range (cons start (point-marker))))
      (widget-setup)
      (deterred-indicator-query--restore-fold-state folds))))

(defun deterred-indicator-query-execute ()
  "Evaluate the current indicator query and display its results.

Daily evaluates each indicator's filter sets over the shared date range.
Normal compares the combinations from `deterred-indicator-aggregate-params'.
Edits take effect on the next execution."
  (interactive)
  (let ((indicators (deterred-indicator-query--active-indicators)))
    (unless indicators (user-error "Select at least one indicator"))
    (setq deterred-indicator-query--results
          (if (eq deterred-indicator-query--view 'daily)
              (deterred-indicator-query--evaluate-daily indicators)
            (let* ((params (deterred-indicator--resolve-params indicators))
                   (_ (deterred-indicator-query--ensure-param-groups params))
                   (combinations (deterred-indicator-aggregate-params
                                  deterred-indicator-pivot-groups (mapcar #'car params) params)))
              (deterred-indicator--evaluate indicators combinations))))
    (deterred-indicator-query--refresh-results)))

(defun deterred-indicator-query--set-bar-width (widget &rest _)
  "Update this query's bar width from WIDGET and redraw existing results.

Accept positive integer text.  Keep the previous width while the
field is empty or invalid.  Do not evaluate indicators."
  (let ((text (string-trim (widget-value widget))))
    (when (and (string-match-p "\\`[0-9]+\\'" text)
               (> (string-to-number text) 0))
      (setq-local deterred-indicator-bar-width (string-to-number text))
      (when deterred-indicator-query--results
        (deterred-indicator-query--refresh-results)))))

(defun deterred-indicator-query--set-interval (widget &rest _)
  "Apply WIDGET's Interval value to this query and refresh saved results.

Reevaluate indicators declared with `:interval-dependent' using their
last executed `:names' and `:params'.  Retry failed rows, preserving all
other indicator values and pending parameter edits.  Recompute shared
display limits for generic timelines without evaluating them."
  (let ((interval (widget-value widget)))
    (unless (memq interval '(600 900 1200 1800 3600))
      (user-error "Unsupported timeline interval: %S" interval))
    (unless (= interval deterred-indicator-timeline-interval)
      (setq-local deterred-indicator-timeline-interval interval)
      (setq deterred-indicator-query--results
            (mapcar
             (lambda (section)
               (let ((key (plist-get section :key))
                     (rows (plist-get section :rows)))
                 (if (nth 5 (assq key deterred-indicators))
                     (car (deterred-indicator--evaluate
                           (list key)
                           (mapcar (lambda (row)
                                     (list :names (plist-get row :names)
                                           :params (plist-get row :params)))
                                   rows)))
                   (plist-put (copy-sequence section) :context
                              (deterred-indicator--result-context rows)))))
             deterred-indicator-query--results))
      (when deterred-indicator-query--results
        (deterred-indicator-query--refresh-results)))))

(defun deterred-indicator-query--render-selections ()
  "Render group toggles and an indicator checklist for each enabled group.

Sort groups and indicator titles alphabetically, ignoring case.
Track root widgets and boundary markers for safe refresh.  Return
the group checklist, also stored in `deterred-indicator-query--group-widget'."
  (let ((start (point-marker)))
    (insert "Indicator groups\n")
    (setq deterred-indicator-query--indicator-widgets nil
          deterred-indicator-query--group-widget
          (apply #'widget-create 'checklist
                 :value deterred-indicator-groups-enabled
                 :notify (lambda (widget &rest _)
                           ;; Group toggles precede every section they change.
                           (let ((position (point)))
                             (setq deterred-indicator-groups-enabled (widget-value widget))
                             (deterred-indicator-query--refresh-selections)
                             (deterred-indicator-query--refresh-params)
                             (goto-char (min position (point-max)))))
                 (mapcar (lambda (group) `(item :tag ,group ,group))
                         (deterred-indicator--groups))))
    (push deterred-indicator-query--group-widget
          deterred-indicator-query--controls-widgets)
    (dolist (group (deterred-indicator--groups))
      (when (member group deterred-indicator-groups-enabled)
        (insert (deterred-format "\n" (f-h2 (concat group ": Indicators")) "\n"))
        (let* ((indicators (seq-sort-by
                           (lambda (indicator) (downcase (deterred-indicator--title indicator))) #'string<
                           (seq-filter
                            (lambda (indicator)
                              (and (deterred-indicator--available-p indicator deterred-indicator-query--view)
                                   (equal group (deterred-indicator--group indicator))))
                            deterred-indicators)))
               (keys (mapcar #'car indicators))
               (widget
                (apply #'widget-create 'checklist
                       :value (seq-filter (lambda (key) (memq key keys))
                                          deterred-indicators-enabled)
                       :notify (lambda (widget &rest _)
                                 (setq deterred-indicators-enabled
                                       (append
                                        (seq-remove (lambda (key) (memq key keys))
                                                    deterred-indicators-enabled)
                                        (widget-value widget)))
                                 (deterred-indicator-query--refresh-params))
                       (mapcar (lambda (indicator)
                                 `(item :tag ,(deterred-indicator--title indicator) ,(car indicator)))
                               indicators))))
          (push (cons group widget) deterred-indicator-query--indicator-widgets)
          (push widget deterred-indicator-query--controls-widgets))))
    (setq deterred-indicator-query--controls-range (cons start (point-marker)))
    deterred-indicator-query--group-widget))

(defun deterred-indicator-query--refresh-selections ()
  "Refresh group and indicator choices without replacing other controls."
  (save-excursion
    (let ((inhibit-read-only t)
          (range deterred-indicator-query--controls-range)
          (folds (deterred-indicator-query--fold-state)))
      (mapc #'widget-delete deterred-indicator-query--controls-widgets)
      (setq deterred-indicator-query--controls-widgets nil)
      (goto-char (car range))
      (delete-region (car range) (cdr range))
      (set-marker (car range) nil)
      (set-marker (cdr range) nil)
      (deterred-indicator-query--render-selections)
      (widget-setup)
      (deterred-indicator-query--restore-fold-state folds))))

(defconst deterred-indicator-query--setting-variables
  '(deterred-indicator-bar-width deterred-indicator-timeline-interval)
  "Query controls preserved by `deterred-indicator-query-export'.")

(defun deterred-indicator-query--visible-state ()
  "Return live selection and display state for the current view."
  (list :indicators deterred-indicators-enabled :groups deterred-indicator-groups-enabled
        :results deterred-indicator-query--results :folds deterred-indicator-query--folds))

(defun deterred-indicator-query--show-state (state)
  "Install the selections, cached results and folds from STATE."
  (setq deterred-indicators-enabled (plist-get state :indicators)
        deterred-indicator-groups-enabled (plist-get state :groups)
        deterred-indicator-query--results (plist-get state :results)
        deterred-indicator-query--folds (plist-get state :folds)))

(defun deterred-indicator-query--group-state (group)
  "Return the portable name and parameter values of GROUP."
  (list :name (deterred-indicator-group-name group) :params (deterred-indicator-group-params group)))

(defun deterred-indicator-query--state ()
  "Return the current query as a readable plist with these keys:
- `:version' - the saved query format version, currently 2;
- `:view' - either normal or daily;
- `:daily' - daily selections, inclusive date range and per-indicator sets;
- `:indicators' - selected Normal indicator keys, including disabled groups;
- `:groups' - enabled indicator group names;
- `:pivots' - ordered parameter pivots, each with these keys:
  - `:keys' - parameter symbols assigned to the pivot;
  - `:groups' - alternatives, each with `:name' and a `:params' alist;
- `:settings' - bar width and timeline interval variable/value pairs;
- `:normalize' - indicator keys whose results are normalized.

Include inactive parameters and cached values.  Exclude evaluated
results and live widgets.  See `deterred-indicator-aggregate-params'
for the distinction between normal and pivot parameter groups."
  (let* ((active (deterred-indicator-query--visible-state))
         (other deterred-indicator-query--other-view)
         (daily (if (eq deterred-indicator-query--view 'daily) active other))
         (normal (if (eq deterred-indicator-query--view 'daily) other active)))
    (copy-tree
     (list :version 2 :view deterred-indicator-query--view
           :daily (list :groups (plist-get daily :groups) :indicators (plist-get daily :indicators)
                        :range (when deterred-indicator-query--daily-range
                                 (deterred-indicator-group-params deterred-indicator-query--daily-range))
                        :sets (mapcar (lambda (entry)
                                        (cons (car entry) (mapcar #'deterred-indicator-query--group-state
                                                                  (cdr entry))))
                                      deterred-indicator-query--daily-sets))
           :indicators (plist-get normal :indicators) :groups (plist-get normal :groups)
           :pivots (mapcar
                    (lambda (pivot)
                      (list :keys (deterred-indicator-pivot-group-keys pivot)
                            :groups (mapcar #'deterred-indicator-query--group-state
                                            (deterred-indicator-pivot-group-groups pivot))))
                    deterred-indicator-pivot-groups)
           :settings (mapcar (lambda (variable) (cons variable (symbol-value variable)))
                             deterred-indicator-query--setting-variables)
           :normalize deterred-indicator-query--normalized-indicators))))

(defun deterred-indicator-query--read-group (group id)
  "Validate saved GROUP and assign its fresh ID."
  (let ((name (plist-get group :name)) (params (plist-get group :params)))
    (unless (or (null name) (stringp name)) (user-error "Invalid group name"))
    (unless (and (proper-list-p params)
                 (seq-every-p (lambda (pair) (and (consp pair) (symbolp (car pair)))) params))
      (user-error "Invalid group parameters"))
    (make-deterred-indicator-group :id id :name name :params (copy-tree params))))

(defun deterred-indicator-query--read-pivots (pivots)
  "Recreate PIVOTS from the `:pivots' field of a saved query.
Return (LAST-ID . PIVOTS), with fresh group identities.  Reject empty
group collections and duplicate parameter assignments before changing
the current buffer.  See `deterred-indicator-query--state' for the format."
  (unless (and (proper-list-p pivots) pivots) (user-error "A query needs a pivot group"))
  (let ((next-id 0) keys result)
    (dolist (data pivots)
      (let ((groups (plist-get data :groups))
            (assigned (plist-get data :keys)))
        (unless (and (proper-list-p groups) groups)
          (user-error "Each pivot needs a normal group"))
        (unless (and (proper-list-p assigned) (seq-every-p #'symbolp assigned))
          (user-error "Invalid parameter assignments"))
        (dolist (key assigned)
          (when (memq key keys) (user-error "Parameter %s belongs to multiple pivots" key))
          (push key keys))
        (push
         (make-deterred-indicator-pivot-group
          :id (cl-incf next-id) :keys (copy-sequence assigned)
          :groups
          (mapcar
           (lambda (group) (deterred-indicator-query--read-group group (cl-incf next-id)))
           groups)) result)))
    (cons next-id (nreverse result))))

(defun deterred-indicator-query-export ()
  "Display a buffer containing an Elisp form that recreates this query.
The form restores selections, all parameter groups and display settings
in the buffer where it is evaluated.  Press Execute there to calculate
current values.  See `deterred-indicator-query--state' for saved data.
Return the export buffer."
  (interactive)
  (unless (derived-mode-p 'deterred-indicator-query-mode)
    (user-error "Export from an indicator query buffer"))
  (let ((state (deterred-indicator-query--state))
        (buffer (generate-new-buffer "*DETERRED Indicator Query Export*")))
    (with-current-buffer buffer
      (emacs-lisp-mode)
      (insert ";; Evaluate this form in the buffer where you want the query.\n"
              ";; Press Execute to calculate current values.\n\n")
      (let ((print-length nil) (print-level nil) (print-circle t))
        (pp `(progn (require 'deterred) (deterred-indicator-query-restore ',state))
            (current-buffer)))
      (goto-char (point-min))
      (set-buffer-modified-p nil))
    (pop-to-buffer buffer)
    buffer))

(defun deterred-indicator-query--render-main-controls (&optional preserve-groups)
  "Render the Controls section and return its indicator-group checklist.

The view switch precedes the daily date fields or normal display settings.
Group toggles show indicator checklists for the active view.
PRESERVE-GROUPS retains an explicitly empty group selection."
  (unless (or preserve-groups deterred-indicator-query--controls-range
              deterred-indicator-groups-enabled)
    (setq deterred-indicator-groups-enabled
          (delete-dups
           (delq nil (mapcar (lambda (key)
                               (when-let ((indicator (assq key deterred-indicators)))
                                 (deterred-indicator--group indicator)))
                             deterred-indicators-enabled)))))
  (insert (deterred-format (f-h1 "Controls") "\n"))
  (let ((daily (eq deterred-indicator-query--view 'daily)))
    (insert "View  ")
    (dolist (view '(normal daily))
      (let ((label (capitalize (symbol-name view))) (target view))
        (if (eq view deterred-indicator-query--view)
            (insert (propertize label 'face 'bold))
          (widget-create 'push-button :deterred-indicator-role 'view-switch
                         :notify (lambda (&rest _) (deterred-indicator-query--switch-view target))
                         label))
        (insert "  ")))
    (insert "\n")
    (if daily
        (let ((range (deterred-indicator-query--daily-dates)))
          (dolist (param '((start-date deterred-indicator-param-date-range
                                       :key start-date :name "Start date" :kind from)
                           (end-date deterred-indicator-param-date-range
                                     :key end-date :name "End date" :kind to)))
            (deterred-indicator-query--render-param range param)
            (insert "\n"))
          (insert "\n"))
      (widget-create 'editable-field
                     :format "Bar width: %v\n" :size 6
                     :value (number-to-string deterred-indicator-bar-width)
                     :deterred-indicator-role 'bar-width
                     :notify #'deterred-indicator-query--set-bar-width)
      (setq deterred-indicator-query--interval-widget
            (widget-create 'menu-choice
                           :tag "Interval" :format "%[%t%]: %v\n"
                           :value deterred-indicator-timeline-interval
                           :deterred-indicator-role 'interval
                           :notify #'deterred-indicator-query--set-interval
                           '(const :tag "10 Minutes" 600)
                           '(const :tag "15 Minutes" 900)
                           '(const :tag "20 Minutes" 1200)
                           '(const :tag "30 Minutes" 1800)
                           '(const :tag "Hour" 3600)))))
  (widget-create 'push-button :notify (lambda (&rest _) (deterred-indicator-query-export))
                 "Export query")
  (insert "\n")
  (deterred-indicator-query--render-selections))

(defun deterred-indicator-query--render-actions ()
  "Render the Actions section and its Execute button."
  (insert (deterred-format "\n" (f-h1 "Actions") "\n"))
  (widget-create 'push-button
                 :notify (lambda (&rest _)
                           (deterred-indicator-query-execute))
                 "Execute")
  (insert "\n"))

;;; Query interface

(defun deterred-indicator-query--draw (&optional preserve-groups)
  "Draw the complete query.  PRESERVE-GROUPS keeps explicit empty selections."
  (let ((folds deterred-indicator-query--folds))
    (deterred-indicator-query--render-main-controls preserve-groups)
    (deterred-indicator-query--render-params)
    (deterred-indicator-query--render-actions)
    (deterred-indicator-query--refresh-results)
    (widget-setup)
    (when folds (deterred-indicator-query--restore-fold-state folds))))

(defun deterred-indicator-query--switch-view (view)
  "Display VIEW in this query, retaining both views' inputs and results."
  (unless (memq view '(normal daily)) (user-error "Unknown indicator view: %s" view))
  (unless (eq view deterred-indicator-query--view)
    (let ((other deterred-indicator-query--other-view)
          (inhibit-read-only t)
          (deterred-indicator-query--reuse-options t)
          (position (point)))
      (deterred-indicator-query--fold-state)
      (setq deterred-indicator-query--other-view (deterred-indicator-query--visible-state)
            deterred-indicator-query--view view)
      (deterred-indicator-query--show-state other)
      (mapc #'widget-delete (copy-sequence widget-field-list))
      (remove-overlays)
      (erase-buffer)
      (setq deterred-indicator-query--params-range nil
            deterred-indicator-query--results-range nil
            deterred-indicator-query--controls-range nil
            deterred-indicator-query--params-widgets nil
            deterred-indicator-query--results-widgets nil
            deterred-indicator-query--controls-widgets nil
            deterred-indicator-query--interval-widget nil)
      (deterred-indicator-query--draw t)
      (goto-char (min position (point-max))))))

(defun deterred-indicator-query--button-click (event)
  "Handle mouse EVENT, preserving point when a query toggle redraws widgets.
Group and Normalize toggles replace text containing Emacs's saved point
marker.  Restore the clicked window's numeric position after the mouse
handler returns, unless `widget-button-click-moves-point' is enabled."
  (interactive "e")
  (let* ((window (posn-window (event-start event)))
         (position
          (when (and (window-live-p window) (not widget-button-click-moves-point))
            (with-current-buffer (window-buffer window)
              (let ((button (get-char-property (posn-point (event-start event)) 'button)))
                (when (and button
                           (or (eq (widget-get button :deterred-indicator-role) 'view-switch)
                               (and (eq (car-safe button) 'checkbox)
                                    (or (eq (widget-get button :deterred-indicator-role) 'normalize)
                                        (eq (widget-get button :parent)
                                            deterred-indicator-query--group-widget)))))
                  (window-point window)))))))
    (unwind-protect
        (widget-button-click event)
      (when (and position (window-live-p window))
        (with-current-buffer (window-buffer window)
          (set-window-point window (min position (point-max))))))))

(defun deterred-indicator-query-quit ()
  "Close the current query and restore its previous window configuration."
  (interactive)
  (let ((configuration deterred-indicator-query--window-configuration))
    (if (and configuration
             (frame-live-p (window-configuration-frame configuration)))
        (progn
          (kill-buffer (current-buffer))
          (set-window-configuration configuration))
      (quit-window t))))

(defvar deterred-indicator-query-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map widget-keymap)
    (define-key map (kbd "q") #'deterred-indicator-query-quit)
    (define-key map (kbd "<tab>") #'outline-toggle-children)
    (define-key map [remap widget-button-click] #'deterred-indicator-query--button-click)
    (when (fboundp #'evil-define-key*)
      (evil-define-key* '(normal motion) map
        "q" #'deterred-indicator-query-quit
        (kbd "<tab>") #'outline-toggle-children))
    map)
  "A keymap for `deterred-indicator-query-mode'.")

(define-derived-mode deterred-indicator-query-mode fundamental-mode
  "DETERRED Indicators"
  "Major mode for configuring indicator parameters.

Initialize one pivot group containing one unnamed normal group.
Keep bar width and timeline interval in buffer-local settings.
Disable visual line wrapping and truncate long lines after mode hooks.
See `deterred-indicator-aggregate-params' for normal and pivot groups."
  :group 'deterred
  :after-hook (progn
                (visual-line-mode -1)
                (toggle-truncate-lines 1))
  (setq-local deterred-indicator-bar-width deterred-indicator-bar-width)
  (setq-local deterred-indicator-timeline-interval deterred-indicator-timeline-interval)
  (setq deterred-indicator-pivot-groups
        (list (deterred-indicator-query--new-pivot)))
  (outline-minor-mode 1))

(defun deterred-indicator-query--read-daily-sets (sets next-id)
  "Read saved daily SETS using fresh group IDs after NEXT-ID."
  (let (result)
    (dolist (entry sets)
      (unless (and (consp entry) (cdr entry) (proper-list-p (cdr entry))
                   (not (assq (car entry) result))
                   (deterred-indicator--available-p (assq (car entry) deterred-indicators) 'daily))
        (user-error "Invalid daily filter sets for %s" (car-safe entry)))
      (push (cons (car entry)
                  (mapcar (lambda (set) (deterred-indicator-query--read-group set (cl-incf next-id)))
                          (cdr entry)))
            result))
    (cons next-id (nreverse result))))

(defun deterred-indicator-query-restore (state)
  "Recreate saved query STATE in the current buffer.
STATE follows `deterred-indicator-query--state'.  Indicator definitions
must be registered.  Restore display settings buffer-locally, preserving
the settings in other queries.  Press Execute to calculate results.
Return the current buffer."
  (unless (memq (plist-get state :version) '(1 2)) (user-error "Unsupported indicator query version"))
  (when (and (eq (plist-get state :version) 2) (not (memq (plist-get state :view) '(normal daily))))
    (user-error "Invalid saved indicator view"))
  (dolist (view '(normal daily))
    (dolist (key (plist-get (if (eq view 'normal) state (plist-get state :daily)) :indicators))
      (unless (deterred-indicator--available-p (assq key deterred-indicators) view)
        (user-error "Unknown %s indicator: %s" view key))))
  (dolist (setting (plist-get state :settings))
    ;; Accept appearance settings in previously exported queries as well.
    (unless (memq (car setting)
                  (append deterred-indicator-query--setting-variables
                          '(deterred-indicator-bar-colors
                            deterred-indicator-bar-label-min-width deterred-timeline-symbol)))
      (user-error "Unknown query setting: %s" (car setting)))
    (pcase (car setting)
      ('deterred-indicator-bar-width
       (unless (and (integerp (cdr setting)) (> (cdr setting) 0))
         (user-error "Invalid value for %s" (car setting))))
      ('deterred-indicator-bar-label-min-width
       (unless (natnump (cdr setting)) (user-error "Invalid minimum label width")))
      ('deterred-indicator-timeline-interval
       (unless (memq (cdr setting) '(600 900 1200 1800 3600))
         (user-error "Unsupported timeline interval: %s" (cdr setting))))))
  (let* ((pivots (deterred-indicator-query--read-pivots (plist-get state :pivots)))
         (daily (copy-tree (plist-get state :daily)))
         (sets (deterred-indicator-query--read-daily-sets (plist-get daily :sets) (car pivots)))
         (range (plist-get daily :range))
         (normal (list :indicators (copy-sequence (plist-get state :indicators))
                       :groups (copy-sequence (plist-get state :groups))))
         (daily-active (and (eq (plist-get state :version) 2) (eq (plist-get state :view) 'daily)))
         (configuration deterred-indicator-query--window-configuration)
         (inhibit-read-only t))
    (unless (and (proper-list-p range)
                 (seq-every-p (lambda (pair)
                                (and (consp pair) (memq (car pair) '(start-date end-date))
                                     (or (null (cdr pair)) (integerp (cdr pair))))) range))
      (user-error "Invalid daily date fields"))
    (deterred-indicator-query-mode)
    (remove-overlays)
    (erase-buffer)
    (setq deterred-indicator-query--window-configuration configuration
          deterred-indicator-query--view (if daily-active 'daily 'normal)
          deterred-indicator-query--other-view (if daily-active normal daily)
          deterred-indicator-query--daily-range (when range (make-deterred-indicator-group :params range))
          deterred-indicator-query--daily-sets (cdr sets)
          deterred-indicator-pivot-groups (cdr pivots)
          deterred-indicator-query--next-id (car sets)
          deterred-indicator-query--normalized-indicators (copy-sequence (plist-get state :normalize)))
    (dolist (setting (plist-get state :settings))
      (set (make-local-variable (car setting)) (copy-tree (cdr setting))))
    (deterred-indicator-query--show-state (if daily-active daily normal))
    (deterred-indicator-query--draw t)
    (goto-char (point-min))
    (current-buffer)))

(defun deterred-indicator-query ()
  "Open the DETERRED indicator query interface in a full-width window.

Switch to Daily for week-column calendars over one date range, with
independent named filter sets per indicator.  Execute updates the
calendars.  Hover over a day to inspect its value.  RET on a graphical
calendar lets you choose a date; RET on a text cell describes that day.
Normal compares parameter groups as in `deterred-indicator-aggregate-params'.
Use `deterred-indicator-query-quit' to restore the previous window layout."
  (interactive)
  (let ((buffer (generate-new-buffer "*DETERRED Indicators*"))
        (configuration (current-window-configuration))
        (inhibit-read-only t))
    (with-current-buffer buffer
      (deterred-indicator-query-mode)
      (setq deterred-indicator-query--window-configuration configuration)
      (deterred-indicator-query--draw)
      (goto-char (point-min)))
    (pop-to-buffer buffer '(display-buffer-full-frame))))

(provide 'deterred-indicator)
;;; deterred-indicator.el ends here
