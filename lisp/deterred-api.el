;;; deterred-api.el --- Information access API for DETERRED -*- lexical-binding: t -*-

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

;; Noninteractive access to configured sources, registered indicators and
;; stored messages.  Load `deterred' for all built-in indicators.  Except
;; for the Markdown summary, results can be passed to `json-serialize'.

;;; Code:
(require 'cl-lib)
(require 'map)
(require 'shr)
(require 'deterred-db)
(require 'deterred-dispatcher)
(require 'deterred-indicator)

(defcustom deterred-api-indicators
  '(activitywatch-hours
    ai-cost
    ai-tokens
    digikam-photos
    fit-distance
    google-health-resting-heart-rate
    google-health-hrv
    google-health-sleep-hours
    google-health-sleep-onset
    google-health-wake-time
    google-health-steps
    messengers-sent
    messengers-active-contacts
    messengers-hours
    messengers-categories
    messengers-count
    mpd-hours
    mpd-artists
    org-clock-categories
    org-clock-free-weekends
    org-clock-hours
    org-clock-first-start
    org-clock-last-end
    org-clock-late-hours
    org-clock-sessions
    org-clock-task-switches
    org-clock-focus-hours
    org-clock-work-span
    org-roam-created
    podcasts-hours
    podcasts-feeds
    read-it-later-articles
    read-it-later-websites
    transport-modes
    transport-trips)
  "Indicator IDs available for discovery and queries through the API.
Use t for all registered indicators outside the Example group, or a
list of indicator symbols.  An empty list disables all indicators.
Org Journal indicators are always excluded."
  :group 'deterred
  :type '(choice (const :tag "All except examples and journals" t)
                 (repeat (symbol :tag "Indicator ID"))))

(defun deterred-api--range (start-date end-date)
  "Return inclusive local Unix timestamp bounds for START-DATE and END-DATE."
  (cl-flet ((midnight (date)
              (let ((time (and (stringp date)
                               (deterred-utils-parse-iso8601-dateonly date))))
                ;; The parser accepts suffixes and encode-time normalizes dates.
                (unless (and time (equal date (format-time-string "%F" time)))
                  (user-error "Expected a valid YYYY-MM-DD date"))
                time)))
    (let ((start (midnight start-date)) (end (midnight end-date)))
      (when (> start end)
        (user-error "Start date is after end date"))
      (cons start (deterred-utils-ts-to-day-end end)))))

(defun deterred-api--ids (values)
  "Validate VALUES as a list or vector of string IDs and return a list."
  (unless (and (or (vectorp values) (proper-list-p values))
               (seq-every-p (lambda (id) (and (stringp id) (not (string-empty-p id))))
                            values))
    (user-error "Expected a list of nonempty string IDs"))
  (append values nil))

(defun deterred-api--sources (ids)
  "Select non-journal sources matching class names IDS in configured order."
  (let ((sources (cl-loop for source in deterred-sources
                          unless (and (class-p 'deterred-org-journal-tags)
                                      (object-of-class-p source 'deterred-org-journal-tags))
                          when (or (null ids) (member (symbol-name (type-of source)) ids))
                          collect source)))
    (dolist (id ids)
      (unless (seq-some (lambda (source) (string= id (type-of source))) sources)
        (user-error "Unavailable source: %s" id)))
    sources))

(defmacro deterred-api--with-providers (ids &rest body)
  "Run BODY with source class names IDS in a noninteractive buffer."
  (declare (indent 1) (debug (form body)))
  ;; Read the caller's possibly buffer-local sources before switching buffers.
  (let ((sources (gensym)))
    `(let ((,sources (deterred-api--sources ,ids))
           (inhibit-interaction t)
           (inhibit-message t)
           (message-log-max nil))
       (save-match-data
         (save-window-excursion
           (with-temp-buffer
             (let ((deterred-sources ,sources))
               ,@body)))))))

(defun deterred-api--summary-heading-level ()
  "Return the Markdown heading level at the start of this summary line."
  ;; Some renderers mark subheadings with a face alone, e.g. the
  ;; report names above hledger's account sections.
  (pcase (get-text-property (point) 'face)
    ('deterred-faces-section-heading-3 3)
    ('deterred-faces-section-heading-4 4)
    (_ (when-let ((section (magit-section-at)))
         (when (and (oref section content) (= (point) (oref section start)))
           ;; The invisible root is not part of the outline.
           (min 6 (1- (length (magit-section-ident section)))))))))

(defun deterred-api--summary-markdown ()
  "Add Markdown headings to the rendered summary and return it without properties."
  ;; Walk backwards so inserting prefixes never shifts an unvisited heading.
  (goto-char (point-max))
  (while (not (bobp))
    (forward-line -1)
    (when-let ((level (deterred-api--summary-heading-level)))
      (save-excursion
        (unless (or (bobp) (save-excursion (forward-line -1) (eolp)))
          (insert "\n"))
        (insert (make-string level ?#) " ")
        (forward-line 1)
        (unless (eolp) (insert "\n")))))
  (string-trim (buffer-substring-no-properties (point-min) (point-max))))

(defun deterred-api-summary (start-date end-date &optional sources)
  "Return the expanded dispatcher summary as a string with Markdown headings.
The date range uses #, each source and its short summary use ##, and
nested sections use deeper headings.
START-DATE and END-DATE are inclusive local YYYY-MM-DD dates.
SOURCES is a list or vector of class names such as \"deterred-mpd\".
Omit it for all configured sources except Org Journal."
  (pcase-let ((`(,start . ,end) (deterred-api--range start-date end-date)))
    (deterred-api--with-providers (deterred-api--ids sources)
      (let ((deterred-dashboards nil)
            (debug-on-error nil)
            (shr-inhibit-images t)
            (shr-use-fonts nil)
            (magit-section-cache-visibility nil))
        (magit-insert-section (deterred-info)
          (deterred-dispatcher--render-range
           start end (deterred-dispatcher--range-data start end)))
        (deterred-api--summary-markdown)))))

;;; Indicators

(defun deterred-api--registry ()
  "Return the subset of the indicator registry available to the API."
  (cl-loop for entry in deterred-indicators
           for key = (car entry)
           for group = (deterred-indicator--group entry)
           when (and (not (string-prefix-p "org-journal-" (symbol-name key)))
                     (not (equal group "Org Journal Tags"))
                     (if (eq deterred-api-indicators t)
                         (not (equal group "Example"))
                       (memq key deterred-api-indicators)))
           collect entry))

(defun deterred-api--param-type (param)
  "Return the API type for the declared PARAM, without resolving options."
  (pcase (car param)
    ('deterred-indicator-param-date-range "date")
    ('deterred-indicator-param-number "number")
    ('deterred-indicator-param-checkbox "boolean")
    ('deterred-indicator-param-completing-read "choice")
    ('deterred-indicator-param-completing-read-multiple "multi-choice")
    (_ (user-error "Unsupported indicator parameter: %s" (car param)))))

(defun deterred-api--parameter (param)
  "Describe PARAM for indicator discovery."
  (let ((id (symbol-name (plist-get (cdr param) :key))))
    `((id . ,id) (name . ,(or (plist-get (cdr param) :name) id))
      (type . ,(deterred-api--param-type param)))))

(defun deterred-api-indicators ()
  "Return a vector of indicators enabled by `deterred-api-indicators'.
Each entry gives id, title, description, group, normal and daily availability,
and a parameters vector with id, name and type for each declared parameter.
An indicator without a description returns :null for that field."
  (vconcat
   (cl-loop for entry in (deterred-api--registry)
            collect
            `((id . ,(symbol-name (car entry))) (title . ,(nth 2 entry))
              (description . ,(or (deterred-indicator--description entry) :null))
              (group . ,(deterred-indicator--group entry))
              (normal . ,(if (deterred-indicator--available-p entry 'normal) t :false))
              (daily . ,(if (deterred-indicator--available-p entry 'daily) t :false))
              (parameters . ,(cl-map 'vector #'deterred-api--parameter (nth 3 entry)))))))

(defun deterred-api--filter-value (param value)
  "Validate VALUE for PARAM and convert it to the evaluator's input type."
  (let ((type (deterred-api--param-type param)))
    (cl-flet ((choice-p (v) (or (stringp v) (deterred-indicator--finite-number-p v))))
      (cond
       ((equal type "date") (user-error "Supply dates as separate arguments"))
       ((and (equal type "number") (deterred-indicator--finite-number-p value)) value)
       ((and (equal type "boolean") (memq value '(t nil :false))) (eq value t))
       ((and (equal type "choice") (choice-p value)) value)
       ((and (equal type "multi-choice") (or (vectorp value) (proper-list-p value))
             (seq-every-p #'choice-p value))
        (append value nil))
       (t (user-error "Expected %s for %s" type (plist-get (cdr param) :key)))))))

(defun deterred-api--filters (entries params)
  "Resolve shared PARAMS against raw parameter declarations in ENTRIES."
  (unless (or (hash-table-p params) (and (proper-list-p params) (seq-every-p #'consp params)))
    (user-error "Expected one parameter alist or hash table"))
  (let ((specs (cl-loop for entry in entries append (nth 3 entry))))
    (map-apply
     (lambda (id value)
       (unless (or (stringp id) (symbolp id))
         (user-error "Expected a parameter ID"))
       (let ((spec (cl-find id specs :test #'string=
                            :key (lambda (param) (plist-get (cdr param) :key)))))
         (unless spec (user-error "Unknown indicator parameter: %s" id))
         (cons (plist-get (cdr spec) :key) (deterred-api--filter-value spec value))))
     params)))

(defun deterred-api--json-value (value)
  "Convert indicator object VALUE to JSON data, preserving unknowns."
  (cond
   ((null value) :null)
   ((or (stringp value) (deterred-indicator--finite-number-p value)
        (memq value '(t :false :null))) value)
   ((symbolp value) (symbol-name value))
   ((or (hash-table-p value)
        (and (proper-list-p value)
             (or (keywordp (car value))
                 (seq-every-p (lambda (pair)
                                (and (consp pair)
                                     (or (symbolp (car pair)) (stringp (car pair)))))
                              value))))
    ;; Providers such as hledger return string-keyed alists.  json-serialize
    ;; requires a hash table for arbitrary string keys.
    (let ((object (make-hash-table :test #'equal)))
      (map-do (lambda (key item)
                (puthash (if (keywordp key) (substring (symbol-name key) 1)
                           (format "%s" key))
                         (deterred-api--json-value item) object))
              value)
      object))
   ((or (vectorp value) (proper-list-p value))
    (cl-map 'vector #'deterred-api--json-value value))
   (t (error "Unsupported indicator value of type %s" (type-of value)))))

(defun deterred-api--normal-result (result)
  "Keep the kind and raw data of a normalized indicator RESULT."
  (let ((kind (plist-get result :kind))
        (value (plist-get result :value)))
    `((kind . ,(symbol-name kind))
      (value . ,(pcase kind
                  ('bar-stacked
                   (vconcat (cl-loop for (name . amount) in value
                                     collect `((name . ,name) (value . ,amount)))))
                  ('timeline (cl-map 'vector #'vconcat value))
                  (_ (deterred-api--json-value value)))))))

(defun deterred-api--result (section)
  "Extract the single result in SECTION without rendering metadata."
  (let ((row (car (plist-get section :rows))))
    (cons
     (cons 'id (symbol-name (plist-get section :key)))
     (condition-case err
         (cond
          ((plist-get row :error) `((error . ,(plist-get row :error))))
          ((plist-member row :values)
           `((values . ,(deterred-api--json-value (plist-get row :values)))
             (unit . ,(or (plist-get row :unit) :null))))
          (t (deterred-api--normal-result (plist-get row :result))))
       (error `((error . ,(error-message-string err))))))))

(defun deterred-api-indicator-query (indicators start-date end-date &optional view params)
  "Evaluate INDICATORS over inclusive local YYYY-MM-DD START-DATE and END-DATE.
INDICATORS is a list or vector of string IDs.  PARAMS is one shared
alist or hash table keyed by parameter ID.  For example:

  (deterred-api-indicator-query
   [\"messengers-sent\" \"messengers-received\"] \"2026-12-01\" \"2026-12-20\"
   \"daily\" \\='((messengers-chats . (\"chat-id\"))))

VIEW defaults to \"normal\", returning a vector of id, kind and value
objects.  Stacks contain name/value pairs and timelines contain
[start end value] buckets.  For \"daily\", return dates and a results
vector with id, values and unit.  Provider failures yield id and error."
  (let* ((bounds (deterred-api--range start-date end-date))
         (range `((start-date . ,(car bounds)) (end-date . ,(cdr bounds))))
         (mode (pcase view
                 ((or 'nil "normal") 'normal)
                 ("daily" 'daily)
                 (_ (user-error "Expected normal or daily view"))))
         (registry (deterred-api--registry))
         (entries (cl-loop for id in (deterred-api--ids indicators)
                           for entry = (assoc-string id registry)
                           unless (and entry (deterred-indicator--available-p entry mode))
                           do (user-error "Unavailable %s indicator: %s" mode id)
                           collect entry))
         (keys (mapcar #'car entries))
         (filters (deterred-api--filters entries params)))
    (unless keys (user-error "Select at least one indicator"))
    (deterred-api--with-providers nil
      (let ((deterred-indicators registry)
            (deterred-indicator-query--view mode))
        (if (eq mode 'normal)
            (cl-map 'vector #'deterred-api--result
                    (deterred-indicator--evaluate
                     keys (list (list :params (append range filters)))))
          (let* ((deterred-indicator-query--daily-range
                  (make-deterred-indicator-group :params range))
                 (deterred-indicator-query--daily-sets
                  (cl-loop for key in keys
                           collect (list key (make-deterred-indicator-group :params filters))))
                 (daily (deterred-indicator-query--evaluate-daily keys)))
            `((dates . ,(plist-get daily :dates))
              (results . ,(cl-map 'vector #'deterred-api--result
                                  (plist-get daily :sections))))))))))

;;; Messages

(defun deterred-api--message-row (row)
  "Convert SQL nulls and the attachment flag in a fresh chat or message ROW."
  (dolist (field row row)
    (cond ((null (cdr field)) (setcdr field :null))
          ((eq (car field) 'is_attachment)
           (setcdr field (if (zerop (cdr field)) :false t))))))

(defun deterred-api-messages-chats (start-date end-date)
  "List chats active from START-DATE through END-DATE, inclusive.
Dates are local YYYY-MM-DD strings.  Return a vector of alists with
id, name, type and message_count, ordered by decreasing message count."
  (let ((range (deterred-api--range start-date end-date)))
    (cl-map 'vector #'deterred-api--message-row
            (deterred-db-select-alist
             (deterred-db--init)
             "SELECT c.id, c.name, c.type, count(*) AS message_count
              FROM messenger_message m JOIN messenger_chat c ON c.id = m.chat_id
              WHERE m.timestamp BETWEEN ? AND ?
              GROUP BY c.id ORDER BY message_count DESC, c.id"
             (list (car range) (cdr range))))))

(defun deterred-api--index-messages (db query where params)
  "Build a temporary FTS5 index in DB for QUERY using WHERE and PARAMS."
  (condition-case err
      (sqlite-execute db "CREATE VIRTUAL TABLE temp.deterred_api_fts USING
                          fts5(content, content='', columnsize=0, tokenize='unicode61')")
    (sqlite-error (user-error "Cannot initialize SQLite FTS5: %s"
                              (error-message-string err))))
  ;; Validate before indexing.  Ordinary `sqlite-select' can return no
  ;; rows for a malformed MATCH expression instead of signaling an error.
  (condition-case err
      (sqlite-execute db "SELECT rowid FROM temp.deterred_api_fts(?) LIMIT 1"
                      (list query))
    (sqlite-error (user-error "Invalid FTS5 query: %s" (error-message-string err))))
  (pcase-let ((`(,sql . ,values)
               (deterred-db--select-process-template
                (concat "INSERT INTO temp.deterred_api_fts(rowid, content)
                         SELECT m.rowid, m.content FROM messenger_message m " where)
                params)))
    (sqlite-execute db sql values)))

(cl-defun deterred-api-messages
    (start-date end-date &key chat-ids query (search-mode "substring")
                (limit 100) (offset 0))
  "Return a vector of messages from START-DATE through END-DATE, inclusive.
Dates are local YYYY-MM-DD strings.  CHAT-IDS is a list or vector of
chat IDs, defaulting to all chats.  SEARCH-MODE is \"substring\" for
a case-sensitive literal QUERY (optional), or \"fts5\" for a required
SQLite FTS5 expression.  For example:

  (deterred-api-messages \"2026-12-01\" \"2026-12-20\"
                         :search-mode \"fts5\" :query \"release OR deadline*\")

Full-text search builds a temporary index for each call.  Skip OFFSET
messages (default 0) and return up to LIMIT (default 100) in ascending
order by Unix timestamp and message ID.  Each result has id, timestamp,
chat_id, chat_name, sender_id, sender_name, messenger, content and
is_attachment."
  (unless (member search-mode '("substring" "fts5"))
    (user-error "Search mode must be substring or fts5"))
  (unless (or (null query) (stringp query))
    (user-error "Query must be a string"))
  (when (and (equal search-mode "fts5") (or (null query) (string-blank-p query)))
    (user-error "FTS5 requires a nonempty query"))
  (unless (and (integerp limit) (> limit 0) (natnump offset))
    (user-error "Limit must be a positive integer and offset a nonnegative integer"))
  (let* ((fts (equal search-mode "fts5"))
         (range (deterred-api--range start-date end-date))
         (params `((:start . ,(car range)) (:end . ,(cdr range))
                   (:chats . ,(deterred-api--ids chat-ids))
                   (:query . ,query) (:limit . ,limit) (:offset . ,offset)))
         (where "WHERE m.timestamp BETWEEN :start AND :end
                 [[AND m.chat_id IN :chats]]")
         (db (deterred-db--init)))
    (when fts (sqlite-execute db "SAVEPOINT deterred_api_fts"))
    (unwind-protect
        (progn
          (when fts (deterred-api--index-messages db query where params))
          (cl-map 'vector #'deterred-api--message-row
                  (deterred-db-select-template-alist
                   db
                   (concat "SELECT m.id, m.timestamp, m.chat_id, c.name AS chat_name,
                                   m.sender_id, u.name AS sender_name, m.messenger,
                                   m.content, m.is_attachment
                            FROM messenger_message m
                            JOIN messenger_chat c ON c.id = m.chat_id
                            LEFT JOIN messenger_user u ON u.id = m.sender_id "
                           (if fts
                               "JOIN temp.deterred_api_fts(:query) f ON f.rowid = m.rowid"
                             (concat where " [[AND instr(m.content, :query) > 0]]"))
                           " ORDER BY m.timestamp, m.id LIMIT :limit OFFSET :offset")
                   params)))
      ;; Roll back just the temporary index, even inside a caller's transaction.
      (when fts
        (sqlite-execute db "ROLLBACK TO deterred_api_fts")
        (sqlite-execute db "RELEASE deterred_api_fts")))))

(provide 'deterred-api)
;;; deterred-api.el ends here
