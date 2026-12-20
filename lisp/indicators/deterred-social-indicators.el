;;; deterred-social-indicators.el --- Social media indicators -*- lexical-binding: t -*-

;; Copyright (C) 2026 Korytov Pavel
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Reuse the dashboard's authored-event definitions, including its exclusion
;; of Mastodon replies and exact Discord chat allowlist.  Subreddit and chat
;; selections affect only their respective platforms.  Loading this file
;; only registers indicator definitions.

;;; Code:

(require 'deterred-indicator-data)
(require 'deterred-dashboard-social-media)

(defun deterred-social-indicators--events
    (start end platforms types subreddits chats)
  "Return authored social events selected by dates and filters.
START, END and PLATFORMS follow the Social Media dashboard.
TYPES contains activity type keys.  SUBREDDITS and CHATS restrict
Reddit and Discord respectively, leaving other platforms unchanged.
Return the event alists from
`deterred-dashboard-social-media--fetch-events'."
  (deterred-indicator-data--range start end nil)
  (seq-filter
   (lambda (event)
     (and (or (null types) (member (alist-get 'activity_type event) types))
          (or (null subreddits) (not (equal (alist-get 'platform event) "reddit"))
              (member (alist-get 'context event) subreddits))
          (or (null chats) (not (equal (alist-get 'platform event) "discord"))
              (member (alist-get 'context event) chats))))
   (deterred-dashboard-social-media--fetch-events
    (deterred-db--init)
    `((:start-date . ,start) (:end-date . ,end) (:platform . ,platforms)))))

(defun deterred-social-indicators--result
    (kind start end platforms types subreddits chats &optional top)
  "Return social result KIND for START, END and source filters.
PLATFORMS, TYPES, SUBREDDITS and CHATS follow
`deterred-social-indicators--events'.  TOP limits breakdowns.
Return a count bar, a platform/type count stack, or an event timeline
as an indicator result plist."
  (let ((events (deterred-social-indicators--events
                 start end platforms types subreddits chats)))
    (pcase kind
      ('profile
       (deterred-indicator-data--event-timeline
        (mapcar (lambda (event) (alist-get 'timestamp event)) events) start end))
      ('types
       (let ((labels (mapcar (lambda (metadata)
                              (cons (alist-get 'activity_type metadata)
                                    (alist-get 'label metadata)))
                            deterred-dashboard-social-media--activity-types)))
         (deterred-indicator-data--stack
          (mapcar (lambda (event)
                    (list (or (cdr (assoc (alist-get 'activity_type event) labels))
                              (alist-get 'activity_type event))
                          1))
                  events)
          top)))
      (_ (deterred-indicator-data--bar (length events))))))

(defun deterred-social-indicators--daily-activity (start end platforms types subreddits chats)
  "Count filtered authored events by their local date."
  (let ((counts (make-hash-table :test #'equal)) days)
    (dolist (event (deterred-social-indicators--events start end platforms types subreddits chats))
      (cl-incf (gethash (deterred-indicator-data--date (alist-get 'timestamp event)) counts 0)))
    (maphash (lambda (date count) (push (list date count) days)) counts)
    (deterred-indicator-data--daily-rows days 0 "events")))

(defmacro deterred-social-indicators--define (name title description kind &optional stacked)
  "Define social indicator NAME with TITLE, DESCRIPTION and result KIND.
With STACKED, expose the Top N parameter."
  `(deterred-indicator-define ,name
     :title ,title :description ,description :group "Social Media"
     ,@(when (eq kind 'count) '(:daily deterred-social-indicators--daily-activity))
     :params
     ((deterred-indicator-param-date-range :key start-date :name "Start date" :kind from)
      (deterred-indicator-param-date-range :key end-date :name "End date" :kind to)
      (deterred-indicator-param-completing-read-multiple
       :key social-platforms :name "Platforms"
       :options (eval deterred-dashboard-social-media--platforms))
      (deterred-indicator-param-completing-read-multiple
       :key social-types :name "Activity types"
       :options (eval (mapcar (lambda (metadata)
                               (cons (alist-get 'label metadata)
                                     (alist-get 'activity_type metadata)))
                             deterred-dashboard-social-media--activity-types)))
      (deterred-indicator-param-completing-read-multiple
       :key social-subreddits :name "Subreddits"
       :options (eval (deterred-indicator-data--options
                       "SELECT subreddit FROM reddit_post UNION SELECT subreddit FROM reddit_comment ORDER BY 1")))
      (deterred-indicator-param-completing-read-multiple
       :key social-chats :name "Discord chats"
       :options (eval deterred-messengers-discord-non-work))
      ,@(when stacked
          '((deterred-indicator-param-number :key social-top :name "Top N"))))
     :body (deterred-social-indicators--result
            ',kind start-date end-date social-platforms social-types social-subreddits
            social-chats ,(when stacked 'social-top))))

(deterred-social-indicators--define social-activity "Authored activity"
  "Counts Reddit posts and comments, Mastodon posts excluding replies,
Twitter and VK posts, and your Discord messages in allowlisted chats.
Daily groups events by local date and gives zero for inactive days."
  count)
(deterred-social-indicators--define social-types "Activity by platform and type"
  "Counts authored events by platform and activity type, separating Reddit
posts from comments. Excludes Mastodon replies and includes only your
own Discord messages in allowlisted chats. Types below the top N are
grouped as Other."
  types t)
(deterred-social-indicators--define social-profile "Activity per interval"
  "Totals authored events by local time of day across selected dates on
Reddit, Mastodon, Twitter, VK and Discord. Excludes Mastodon replies
and includes only your own Discord messages in allowlisted chats."
  profile)

(provide 'deterred-social-indicators)
;;; deterred-social-indicators.el ends here
