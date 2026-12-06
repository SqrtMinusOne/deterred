;;; deterred-messengers-indicators.el --- Messenger indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Direction uses the importers' shared user UUID.  Unknown direction is
;; retained when it is not configured.  Conversation duration uses stored
;; inferred chains and omits category/direction filters.  Loading this file
;; only registers indicator definitions and does not recompute chains.

;;; Code:

(require 'deterred-indicator-data)
(require 'deterred-messengers)

(defconst deterred-messengers-indicators--direction
  "CASE WHEN :my-id IS NULL OR nullif(mm.sender_id, '') IS NULL THEN 'Unknown'
        WHEN mm.sender_id = :my-id THEN 'Sent' ELSE 'Received' END"
  "SQL expression classifying the sender using the shared user UUID.")

(defun deterred-messengers-indicators--query
    (select start end services chats types categories &optional direction group)
  "Select message rows for SELECT, START, END and filter selections.
SERVICES contains messenger names, CHATS contains chat IDs, TYPES
contains chat types and CATEGORIES contains message categories.
DIRECTION is nil, \"Sent\" or \"Received\".  GROUP is an optional SQL
grouping expression.  Return a list of SQL rows."
  (deterred-indicator-data--range start end nil)
  (deterred-db-select-template
   (deterred-db--init)
   (concat "SELECT " select " FROM messenger_message mm
            JOIN messenger_chat mc ON mc.id = mm.chat_id
            WHERE 1 = 1 [[AND mm.timestamp >= :start]] [[AND mm.timestamp <= :end]]
            [[AND mm.messenger IN :services]] [[AND mc.id IN :chats]]
            [[AND mc.type IN :types]]
            [[AND coalesce(nullif(mm.category, ''), 'Uncategorized') IN :categories]]"
           (when direction
             (concat " AND (" deterred-messengers-indicators--direction ") = :direction"))
           (when group (concat " GROUP BY " group)))
   `((:start . ,start) (:end . ,end) (:services . ,services) (:chats . ,chats)
     (:types . ,types) (:categories . ,categories) (:direction . ,direction)
     (:my-id . ,(unless (equal deterred-messengers-my-id "") deterred-messengers-my-id)))))

(defun deterred-messengers-indicators--query-chains (select start end services chats types)
  "Select from stored chain spans clipped to START and END as lower and upper.
SERVICES, CHATS and TYPES restrict chains.  Use EXISTS for service
membership so a chain with several matching messages contributes once."
  (deterred-indicator-data--range start end nil)
  (deterred-db-select-template
   (deterred-db--init)
   (concat "WITH spans AS (
     SELECT max(c.timestamp_start, coalesce(:start, c.timestamp_start)) AS lower,
            min(c.timestamp_end, coalesce(:upper, c.timestamp_end)) AS upper
     FROM messenger_message_chain c JOIN messenger_chat mc ON mc.id = c.chat_id
     WHERE c.timestamp_end > c.timestamp_start
       [[AND c.timestamp_end > :start]] [[AND c.timestamp_start < :upper]]
       [[AND mc.id IN :chats]] [[AND mc.type IN :types]]
       [[AND EXISTS (SELECT 1 FROM messenger_message mm
                     WHERE mm.chain_id = c.id AND mm.messenger IN :services)]])
    SELECT " select " FROM spans")
   `((:start . ,start) (:upper . ,(when end (1+ end)))
     (:services . ,services) (:chats . ,chats) (:types . ,types))))

(defun deterred-messengers-indicators--hours (start end services chats types)
  "Return summed hours for stored chains matching the date and chat filters."
  (deterred-indicator-data--bar
   (caar (deterred-messengers-indicators--query-chains
          "coalesce(sum(upper - lower), 0) / 3600.0" start end services chats types))))

(defun deterred-messengers-indicators--daily-hours (start end services chats types)
  "Sum inferred conversation hours split at local midnight."
  (deterred-indicator-data--daily-span-hours
   (deterred-messengers-indicators--query-chains
    "lower, upper" start end services chats types)))

(defun deterred-messengers-indicators--daily-count
    (start end services chats types categories &optional direction)
  "Count filtered messages by local date and optional DIRECTION."
  (if (and direction (or (null deterred-messengers-my-id) (equal deterred-messengers-my-id "")))
      (deterred-indicator-data--daily-rows nil nil "messages")
    (deterred-indicator-data--daily-rows
     (deterred-messengers-indicators--query
      "date(mm.timestamp, 'unixepoch', 'localtime'), count(*)"
      start end services chats types categories direction "1")
     0 "messages")))

(defun deterred-messengers-indicators--daily-sent (start end services chats types categories)
  "Return the selected chats' daily outgoing message counts."
  (deterred-messengers-indicators--daily-count start end services chats types categories "Sent"))

(defun deterred-messengers-indicators--daily-received (start end services chats types categories)
  "Return the selected chats' daily incoming message counts."
  (deterred-messengers-indicators--daily-count start end services chats types categories "Received"))

(defun deterred-messengers-indicators--result
    (kind start end services chats types categories &optional top)
  "Return messenger result KIND for dates and filter selections.
START, END, SERVICES, CHATS, TYPES and CATEGORIES follow
`deterred-messengers-indicators--query'.  TOP limits breakdowns.
Return a result plist containing message counts or a sent-message
timeline.  Missing own-user identity gives an unknown scalar result
for sent/received counts and the sent timeline, not a false zero.
For `daily-sent', divide sent messages by all selected or inferred
calendar dates, including dates without messages."
  (deterred-indicator-data--range start end nil)
  (let* ((direction (pcase kind ((or 'sent 'profile 'daily-sent) "Sent") ('received "Received")))
         (dimension (pcase kind
                      ('direction deterred-messengers-indicators--direction)
                      ('category "coalesce(nullif(mm.category, ''), 'Uncategorized')")
                      ('messenger "coalesce(nullif(mm.messenger, ''), 'Unknown')"))))
    (if (and direction (or (null deterred-messengers-my-id)
                           (equal deterred-messengers-my-id "")))
        (deterred-indicator-data--bar nil)
      (let ((rows (deterred-messengers-indicators--query
                   (cond (dimension (concat dimension ", count(*)"))
                         ((eq kind 'profile) "mm.timestamp")
                         ((eq kind 'daily-sent) "count(*), min(mm.timestamp), max(mm.timestamp)")
                         (t "count(*)"))
                   start end services chats types categories direction dimension)))
        (cond (dimension (deterred-indicator-data--stack rows top))
              ((eq kind 'profile)
               (deterred-indicator-data--event-timeline (mapcar #'car rows) start end))
              ((eq kind 'daily-sent)
               (deterred-indicator-data--average (caar rows) start end (delq nil (cdar rows))))
              (t (deterred-indicator-data--bar (caar rows))))))))

(defmacro deterred-messengers-indicators--define (name title kind &optional stacked)
  "Define messenger indicator NAME with TITLE and result KIND.
With STACKED, expose the Top N parameter.  KIND `hours' omits the
category parameter because stored chains combine message directions
and cannot allocate duration to individual message categories."
  `(deterred-indicator-define ,name
     :title ,title :group "Messengers"
     ,@(pcase kind
         ('count '(:daily deterred-messengers-indicators--daily-count))
         ('sent '(:daily deterred-messengers-indicators--daily-sent))
         ('received '(:daily deterred-messengers-indicators--daily-received))
         ('hours '(:daily deterred-messengers-indicators--daily-hours)))
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key messengers-services :name "Messengers"
       :options (eval deterred-messengers-messenger-list))
      (deterred-indicator-param-completing-read-multiple
       :key messengers-chats :name "Chats"
       :options (eval (deterred-indicator-data--options
                       "SELECT coalesce(name, 'Unnamed chat') || ' (' || id || ')', id FROM messenger_chat ORDER BY 1")))
      (deterred-indicator-param-completing-read-multiple
       :key messengers-types :name "Chat types"
       :options (eval (deterred-indicator-data--options
                       "SELECT DISTINCT type FROM messenger_chat ORDER BY type")))
      ,@(unless (eq kind 'hours)
          '((deterred-indicator-param-completing-read-multiple
             :key messengers-categories :name "Categories"
             :options (eval (deterred-indicator-data--options
                             "SELECT DISTINCT coalesce(nullif(category, ''), 'Uncategorized') FROM messenger_message ORDER BY 1")))))
      ,@(when stacked
          '((deterred-indicator-param-number :key messengers-top :name "Top N"))))
     :body ,(if (eq kind 'hours)
                '(deterred-messengers-indicators--hours
                  start-date end-date messengers-services messengers-chats messengers-types)
              `(deterred-messengers-indicators--result
                ',kind start-date end-date messengers-services messengers-chats messengers-types
                messengers-categories ,(when stacked 'messengers-top)))))

(deterred-messengers-indicators--define messengers-count "Messages" count)
(deterred-messengers-indicators--define messengers-sent "Sent messages" sent)
(deterred-messengers-indicators--define messengers-daily-sent "Average daily sent messages" daily-sent)
(deterred-messengers-indicators--define messengers-received "Received messages" received)
(deterred-messengers-indicators--define messengers-directions "Messages by direction" direction t)
(deterred-messengers-indicators--define messengers-categories "Messages by category" category t)
(deterred-messengers-indicators--define messengers-services "Messages by messenger" messenger t)
(deterred-messengers-indicators--define messengers-hours "Estimated conversation time (hours)" hours)
(deterred-messengers-indicators--define messengers-profile "Sent messages per interval" profile)

(provide 'deterred-messengers-indicators)
;;; deterred-messengers-indicators.el ends here
