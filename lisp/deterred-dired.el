;;; deterred-dired.el --- DETERRED & Dired integration. -*- lexical-binding: t -*-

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

;; TODO

;;; Code:
(require 'eieio)
(require 'org-duration)
(require 'dired)

(require 'deterred-db)

;;;###autoload
(defclass deterred-dired-source ()
  (name :initarg :name :type string)
  "Abstract class for DETERRED dired integrations."
  :abstract t)

(cl-defgeneric deterred-dired-source-index-init (source &optional db)
  "Initialise index for Dired integration.

SOURCE is an instance of `deterred-dired-source', DB is the SQLite
connection object.

This should return the result of `deterred-dired--index-build'.")

(cl-defgeneric deterred-dired-source-index-project (source id index &optional db)
  "Update index for a particular project ID.

INDEX is the index value as returned by `deterred-dired--index-build'.
This is mean to add per-file values to index wherever possible.  This
method will be called only once for each project.

SOURCE is an instance of `deterred-dired-source', DB is the SQLite
connection object.")

(cl-defmethod deterred-dired-source-index-project
  ((_source deterred-dired-source) _id _index &optional _db)
  "Do nothing."
  nil)

(defun deterred-dired ())

(provide 'deterred-dired)
;;; deterred-dired.el ends here
