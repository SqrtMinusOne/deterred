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

;; TODO

;;; Code:
(require 'eieio)
(require 'deterred-utils)
(require 'deterred-dashboard)

(defvar deterred-indicators nil
  "A list of DETERRED indicators.

An element of the list is a list of four values:
- indicator's unique key;
- indicator function's name;
- indicator's title;
- indicator's param expression.

See `deterred-indicator-define' for details.")

(defvar-local deterred-indicator-params nil
  "Current parameters for DETERRED indicators.")

(defvar-local deterred-indicators-enabled nil
  "Currently enabled indicators.")

(defun deterred-indicator-param-date-range (&key key name kind)
  "A date parameter function for DETERRED indicators.

For KEY, NAME and KIND see `deterred-dashboard-widget-date'."
  (deterred-dashboard-widget-date
   :key key :name name :kind kind
   :place deterred-indicator-params))

(cl-defun deterred-indicator-param-number (&key key name)
  "A number parameter function for DETERRED indicators.

For KEY, NAME see `deterred-dashboard-widget-number'."
  (deterred-dashboard-widget-number
   :key key :name name :size 20
   :place deterred-indicator-params))

(cl-defmacro deterred-indicator-define
    (name &key
          (params '((deterred-indicator-param-date-range
                     :key start-date :name "Start date" :kind from)
                    (deterred-indicator-param-date-range
                     :key end-date :name "End date" :kind to)))
          title body)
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

The default value for PARAMS is a date range.

TITLE is an optional human-readable indicator name.

BODY is an expression that returns the requisite value.  It is
executed with parameter values fom PARAMS bound to their variables.

BODY might return one of the following values:
- nil
- a numeric value
- a string
- an alist, where the key is a human-readable string, and the value is a number."
  (declare (indent defun))
  (deterred-dashboard--require-arguments name params body)
  (unless title (setq title (prin1-to-string name)))
  (let ((keys (mapcar (lambda (k) (plist-get (cdr k) :key)) params))
        (fn-name (intern (format "deterred-indicator--%s-eval" name))))
    `(progn
       (defun ,fn-name (,@keys)
         ,@body)

       (setf (alist-get ',name deterred-indicators)
             (list ',fn-name ,title ',params)))))

(deterred-indicator-define random
  :params
  ((deterred-indicator-param-number
    :name (eval format "Min %d" (random 10)) :key min)
   (deterred-indicator-param-number
    :name "Max" :key max))
  :title "Random number"
  :body (+ min (random (- max min))))

(deterred-indicator-define random-2
  :params
  ((deterred-indicator-param-number
    :name (eval format "Min %d" (random 10)) :key min-2)
   (deterred-indicator-param-number
    :name "Max" :key max))
  :title "Random number"
  :body (+ min (random (- max min-2))))

(defvar deterred-indicator-query-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") (lambda ()
                                (interactive)
                                (quit-window t)))
    (define-key map (kbd "<tab>") #'outline-toggle-children)
    (when (fboundp #'evil-define-key*)
      (evil-define-key* '(normal motion) map
        "q" (lambda ()
              (interactive)
              (quit-window t))
        (kbd "<tab>") #'outline-toggle-children))
    map)
  "A keymap for `deterred-indicator-query-mode'.")

(define-derived-mode deterred-indicator-query-mode fundamental-mode
  "DETERRED Indicators"
  :group 'deterred
  (outline-minor-mode 1))

(defun deterred-indicator-query--render-main-controls ()
  "Render the main controls for the indicator query interface."
  (insert (deterred-format (f-h1 "Controls") "\n")
          "Indicators\n")
  (apply #'widget-create 'checklist
         :notify (lambda (widget &rest _)
                   (setq-local deterred-indicators-enabled (widget-value widget))
                   (deterred-indicator-query--refresh-params)
                   (widget-setup))
         :value deterred-indicators-enabled
         (mapcar (lambda (ind)
                   `(item :tag ,(nth 2 ind) ,(nth 0 ind)))
                 deterred-indicators)))

(defun deterred-indicator--resolve-params (indicators)
  "Resolve a uninified parameters list for INDICATORS.

Return a list of unique parameters encountered across INDICATORS with
eval expressions resolved."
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
                                           (eval (cdr value) t) value))))))))))
    params))

(defun deterred-indicator-query--render-params-1 ()
  "Render currently enabled indicator parameters."
  (let ((start (point-marker))
        (params (deterred-indicator--resolve-params
                 deterred-indicators-enabled)))
    (dolist (param params)
      (let* ((key (car param))
             (fn (cadr param))
             (render-params (cddr param)))
        (apply fn render-params)
        (insert "\n")))
    (setq-local deterred-indicator-query--params-range
                (cons start (point-marker)))))

(defvar-local deterred-indicator-query--params-range nil)

(defun deterred-indicator-query--render-params ()
  "Render the params section for the first time."
  (insert (deterred-format (f-h1 "Params") "\n"))
  (deterred-indicator-query--render-params-1))

(defun deterred-indicator-query--refresh-params ()
  "Refresh the params section."
  (save-excursion
    (let ((inhibit-read-only t))
      (mapc #'widget-delete (copy-sequence widget-field-list))
      (goto-char (car deterred-indicator-query--params-range))
      (delete-region (car deterred-indicator-query--params-range)
                     (cdr deterred-indicator-query--params-range))
      (deterred-indicator-query--render-params-1))))

(defun deterred-indicator-query--render-actions ()
  "Render the params section for the first time."
  (insert (deterred-format (f-h1 "Actions") "\n"))
  (insert "TODO"))

(defun deterred-indicator-query ()
  "Open DETERRED indicator query interface."
  (interactive)
  (let ((buffer (generate-new-buffer "*DETERRED Indicators*"))
        (inhibit-read-only t))
    (with-current-buffer buffer
      (deterred-indicator-query-mode)
      (deterred-indicator-query--render-main-controls)
      (deterred-indicator-query--render-params)
      (deterred-indicator-query--render-actions)
      (widget-setup)
      (goto-char (point-min)))
    (pop-to-buffer buffer)))

(provide 'deterred-indicator)
;;; deterred-indicator.el ends here
