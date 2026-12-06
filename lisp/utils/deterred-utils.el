;;; deterred-utils.el --- Different utility functions for DETERRED -*- lexical-binding: t -*-

;; Copyright (C) 2025 Korytov Pavel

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

;; Different utility functions for DETERRED.

;;; Code:
(require 'pcsv)
(require 'seq)
(require 'validate)
(require 'backtrace)
(require 'request)
(require 'uuidgen)
(require 'org)

(require 'deterred-format)

(declare-function evil-define-key* "evil-core")

(defun deterred-utils-ensure-string (value)
  "Convert VALUE to a string.

If VALUE is a symbol, return its name.  If VALUE is a number,
return its printed representation.  Otherwise return VALUE as-is."
  (cond ((symbolp value) (symbol-name value))
        ((numberp value) (number-to-string value))
        (t value)))

(defun deterred-utils-csv-to-alist (file)
  "Read a CSV FILE into alist with `pcsv'."
  (let* ((data (pcsv-parse-file file))
         (header (mapcar #'intern (car data))))
    (cl-loop for row in (cdr data)
             collect (cl-loop for key in header
                              for value in row
                              collect (cons key value)))))

(defun deterred-utils-read-csv-with-python (file &optional delimiter array-type)
  "Read a CSV FILE into alist with python.

DELIMITER defaults to comma, can be set to semicolon or other.  This
works better than `pcsv' for Reddit dump."
  (json-parse-string
   (shell-command-to-string
    (format "cat %s | python -c 'import csv, json, sys; print(json.dumps([dict(r) for r in csv.DictReader(sys.stdin, delimiter=\"%s\")]))'"
            (shell-quote-argument (expand-file-name file))
            (or delimiter ",")))
   :object-type 'alist
   :array-type (or array-type 'array)))

(defun deterred-utils-read-csv-string-with-python (csv-content &optional delimiter)
  "Read CSV-CONTENT into alist with python.

CSV-CONTENT should be a string containing CSV data.  DELIMITER
defaults to comma, can be set to semicolon or other."
  (json-parse-string
   (with-temp-buffer
     (insert csv-content)
     (shell-command-on-region
      (point-min)
      (point-max)
      (format "python -c 'import csv, json, sys; print(json.dumps([dict(r) for r in csv.DictReader(sys.stdin, delimiter=\"%s\")]))'"
              (or delimiter ","))
      t t)
     (buffer-string))
   :object-type 'alist))

(defun deterred-utils-ts-to-day-start (&optional timestamp)
  "Return local midnight on TIMESTAMP's date, as Unix seconds."
  (let ((date (decode-time timestamp)))
    (time-convert (encode-time 0 0 0 (decoded-time-day date)
                               (decoded-time-month date) (decoded-time-year date))
                  'integer)))

(defun deterred-utils-ts-to-day-end (&optional timestamp)
  "Return the last second of TIMESTAMP's local calendar date."
  (let ((date (decode-time timestamp)))
    (1- (time-convert (encode-time 0 0 0 (1+ (decoded-time-day date))
                                   (decoded-time-month date) (decoded-time-year date))
                      'integer))))

(defun deterred-utils-get-this-day (start &optional today)
  "Get TODAY on all years since START.

E.g., this day one year ago, two years ago, etc.  START and TODAY are
time-values.

Return a list of cons cells, where the car is a human-readable value
and the cdr is the timestamp."
  (let ((time (decode-time today))
        (i 0)
        res)
    (setf (decoded-time-second time) 0
          (decoded-time-minute time) 0
          (decoded-time-hour time) 0)
    (while (time-less-p start (encode-time time))
      (setf (decoded-time-year time) (1- (decoded-time-year time)))
      (setq i (1+ i))
      (push (cons (format (if (= i 1) "%s year ago" "%s years ago") i)
                  (time-convert (encode-time time) 'integer))
            res))
    (nreverse res)))

(defun deterred-utils-read-date (val &optional kind)
  "Parse VAL into a timestamp, containing only date.

VAL accepts everything `org-read-date' does, e.g. YYYY-MM-DD, -D,
etc.

KIND can be 'from (then cast the date to day start), 'to (then cast
the date to day end), or nil."
  (if (string-empty-p val)
      nil
    (when-let* ((def (current-time))
                (def-decode (decode-time def))
                (date (ignore-errors
                        (org-read-date-analyze val def def-decode)))
                (timestamp (time-convert (encode-time date) 'integer)))
      (pcase kind
        ('from (deterred-utils-ts-to-day-start timestamp))
        ('to (deterred-utils-ts-to-day-end timestamp))
        (_ timestamp)))))

(defun deterred-utils-parse-iso8601-dateonly (date-string)
  "Convert YYYY-MM-DD DATE-STRING into UNIX timestamp."
  (save-match-data
    (when (string-match
           (rx bos (group (= 4 num)) "-" (group (= 2 num)) "-" (group (= 2 num)))
           date-string)
      (time-convert
       (encode-time
        (list
         0
         0
         0
         (string-to-number (match-string 3 date-string))
         (string-to-number (match-string 2 date-string))
         (string-to-number (match-string 1 date-string))))
       'integer))))

(defvar deterred-utils-report-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") (lambda ()
                                (interactive)
                                (quit-window t)))
    (when (fboundp #'evil-define-key*)
      (evil-define-key* '(normal motion) map
        "q" (lambda ()
              (interactive)
              (quit-window t))))
    map)
  "A keymap for `deterred-utils-report-mode'.")

(define-derived-mode deterred-utils-report-mode special-mode "DETERRED Report"
  :group 'deterred
  (setq-local buffer-read-only t)
  (outline-minor-mode 1))

(defun deterred-utils-validate (value schema &optional comment)
  "Validate VALUE against SCHEMA.

Pop an error in a new buffer if there's an error, otherwise return
VALUE.  Display COMMENT if passed."
  (let ((report (validate--check value schema)))
    (if report
        (let ((buf (generate-new-buffer "*deterred-error-report*")))
          (with-current-buffer buf
            (insert
             (deterred-format
              (f-h1 "Schema validation error")
              "\n\n"
              (f-h2 "Report")
              "\n" report
              "\n\n"
              (when comment
                (f (f-h2 "Comment")
                   "\n" comment "\n\n"))
              (f-h2 "Backtrace")
              "\n" (backtrace-to-string)))
            (goto-char (point-min))
            (deterred-utils-report-mode))
          (display-buffer buf)
          (user-error "Schema validation error"))
      value)))

(cl-defun deterred-utils-on-request-error (&key response &allow-other-keys)
  "Display error RESPONSE in a buffer."
  (let ((data (request-response-data response))
        (error-thrown (request-response-error-thrown response))
        (status-code (request-response-status-code response))
        (symbol-status (request-response-symbol-status response))
        (url (request-response-url response))
        (settings (request-response-settings response))
        (raw-headers (request-response--raw-header response))
        (raw-body (when (buffer-live-p (request-response--buffer response))
                    (with-current-buffer (request-response--buffer response)
                      (buffer-string)))))
    (if error-thrown
        (let ((buf (generate-new-buffer "*deterred-error-report*")))
          (with-current-buffer buf
            (insert
             (deterred-format
              (f-h1 "Request error") "\n"
              "Request has returned status " (f-ace (f-num (or status-code -1)) 'error)
              " " (prin1-to-string error-thrown) "\n"
              "URL: " (f-ace url 'link) "\n\n"
              (f-h2 "Response Body") "\n"
              (or raw-body (prin1-to-string data) "(no body available)")
              "\n\n"
              (f-h2 "Raw Headers") "\n"
              (or raw-headers "(not available)")
              "\n\n"
              (f-h2 "Request Headers") "\n"
              (mapconcat (lambda (h) (format "%s: %s" (car h) (cdr h)))
                         (plist-get settings :headers) "\n")
              "\n\n"
              (f-h2 "Params") "\n"
              (prin1-to-string (plist-get settings :params))))
            (goto-char (point-min))
            (deterred-utils-report-mode))
          (display-buffer buf)))))

(defmacro deterred-utils-assert-var-set (var-name)
  "Signal error is VAR-NAME is nil."
  `(unless ,var-name
     (user-error ,(format "%s not set!" var-name))))

(defmacro deterred-utils-make-alist (&rest vars)
  "Make an alist from VARS.

VARS is a list of symbols."
  `(list
    ,@(mapcar
       (lambda (var)
         `(cons ',var ,var))
       vars)))

(defun deterred-utils-add-fraction (data total &optional key)
  "Add a fraction column to DATA.

DATA is a list of alists, which has to contain the KEY column, which
is \"hours\" by default.  TOTAL is the sum of all values."
  (mapcar (lambda (datum)
            (append
             datum
             (list
              (cons 'fraction
                    (format "%.2f%%"
                            (* 100.0 (/ (float (alist-get (or key 'hours) datum))
                                        total)))))))
          data))

(defun deterred-utils-merge-hashes (target source)
  "Merge hash table SOURCE into TARGET.

TARGET and SOURCE are hash tables.  All key-value pairs from SOURCE
are added to TARGET, overwriting existing keys if present."
  (maphash (lambda (k v)
             (puthash k v target))
           source))

(defun deterred-utils-pick-list (list keys)
  "Leave only elements with `car' in KEYS in a LIST of alists."
  (mapcar
   (lambda (item)
     (seq-filter
      (lambda (elem)
        (member (car elem) keys))
      item))
   list))

(defun deterred-utils-rate-limit (value fn callback)
  "Ensure that CALLBACK is called no later than after VALUE seconds.

FN has to be an async function that accepts the callback function as
its sole argument.  Using this is equivalent to:
\(funcall fn callback)

Except that CALLBACK is guaranteed to be called after VALUE seconds."
  (let ((start (float-time)))
    (funcall
     fn
     (lambda (&rest results)
       (let ((delta (- (float-time) start)))
         (if (> delta value)
             (apply callback results)
           (run-with-timer (- value delta)
                           nil (lambda () (apply callback results)))))))))

(defun deterred-utils--id (ns items-list)
  "Make an UUIdv3 based on NS and ITEMS-LIST.

ITEMS-LIST is an arbitrary list of objects."
  (uuidgen-3
   ns
   (string-join
    (mapcar #'prin1-to-string (seq-filter #'identity items-list))
    "--")))

(defun deterred-utils-cells-to-alists (series car-name series-name &optional
                                              process-values-fn)
  "Convert SERIES to a list of alists.

SERIES are lists of cons cells.  Return a list of alists, where the
first element is car of cons cells, and the remaining elements are
cdrs.

CAR-NAME is the key for the car element, SERIES-NAME is a list of keys
for SERIES.

If PROCESS-VALUES-FN is non-nil, call it for each value."
  (let ((res (make-hash-table :test #'equal)))
    (cl-loop for i from 0
             for one-series in series
             do (dolist (item one-series)
                  (unless (gethash (car item) res)
                    (puthash (car item) (make-vector (seq-length series) nil) res))
                  (aset (gethash (car item) res) i (cdr item))))
    (cl-loop for key being the hash-keys of res
             using (hash-values val)
             collect (apply
                      #'list
                      (cons car-name key)
                      (cl-loop for i from 0
                               for v across val
                               collect
                               (cons (nth i series-name)
                                     (if process-values-fn
                                         (funcall process-values-fn v)
                                       v)))))))

(defun deterred-utils-round-to (value n)
  "Round VALUE to N decimal digits."
  (/ (fround (* (float value) (expt 10 n)))
     (expt 10 n)))

(defun deterred-utils-merge-alists (alists &optional test-fn)
  "Create a new alist from ALISTS.

TEST-FN is used to deduplicate keys, the default is the same as in
`alist-get'."
  (let (res)
    (dolist (alist alists)
      (dolist (item alist)
        (setf (alist-get (car item) res nil nil test-fn)
              (cdr item))))
    (nreverse res)))

(provide 'deterred-utils)
;;; deterred-utils.el ends here
