;;; detached-consult.el --- Detached interface using Consult multi sources -*- lexical-binding: t -*-

;; Copyright (C) 2021-2025  Free Software Foundation, Inc.

;; URL: https://sr.ht/~niklaseklund/detached.el/
;; Version: 1.0.0
;; Package-Requires: ((emacs "30.1"))

;; This file is part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This package integrates `detached' with `consult'[1].  The package
;; provides a command `detached-consult-process' which provides multiple process sources.
;;
;; [1] https://github.com/minad/consult

;;; Code:

;;;; Requirements

(require 'detached)
(require 'detached-ui)
(declare-function consult--multi "consult")

;;;; Variables
(defcustom detached-consult-hidden-predicates nil
  "Predicates for processes that should be hidden."
  :type '(repeat function)
  :group 'detached)

(defcustom detached-consult-sources
  '(detached-consult--source-process
     detached-consult--source-running-process
     detached-consult--source-terminated-process
     detached-consult--source-failed-process
     detached-consult--source-succeeded-process
     detached-consult--source-remote-process)
  "Sources used by `detached-consult-process'.
See `consult-multi' for a description of the source values."
  :type '(repeat symbol)
  :group 'detached)

;;;; Helper functions
(defun detached-consult--make-source (name narrow hidden filter-fn process-table)
  "Create a consult source for detached processes.
NAME is the source name, NARROW is the narrow key configuration,
HIDDEN determines if source is hidden by default, FILTER-FN
filters the processes, and PROCESS-TABLE is the shared hash table."
  (let* ((processes (detached-get-processes))
          (sorted (seq-sort-by #'detached-process-start-time #'> processes))
          (filtered (if filter-fn (funcall filter-fn sorted) sorted))
          (candidates (seq-map
                        (lambda (process)
                          (let* ((command (detached-process-identifier process))
                                  (process-id (plist-get process :id))
                                  (candidate (format "%s %s" command
                                               (propertize (format "[%s]" process-id)
                                                 'face 'detached-ui-identifier-face))))
                            (puthash candidate process process-table)
                            candidate))
                        filtered)))
    `(:name ,name
       :narrow ,narrow
       :hidden ,hidden
       :category detached
       :annotate ,(lambda (cands) (detached-ui--affixation-function cands process-table))
       :items ,candidates)))

(defun detached-consult--create-sources (process-table)
  "Create all consult sources using shared PROCESS-TABLE."
  (list
    (detached-consult--make-source
      "All"
      nil
      nil
      (lambda (processes)
        (seq-remove
          (lambda (process)
            (seq-find (lambda (predicate) (funcall predicate process))
              detached-consult-hidden-predicates))
          processes))
      process-table)

    (detached-consult--make-source
      "Running"
      '(?r . "Running")
      t
      (lambda (processes) (seq-filter #'detached-process-running-p processes))
      process-table)

    (detached-consult--make-source
      "Terminated"
      '(?t . "Terminated")
      t
      (lambda (processes) (seq-remove #'detached-process-running-p processes))
      process-table)

    (detached-consult--make-source
      "Failed"
      '(?f . "Failed")
      t
      (lambda (processes) (seq-filter #'detached-process-failed-p processes))
      process-table)

    (detached-consult--make-source
      "Succeeded"
      '(?s . "Succeeded")
      t
      (lambda (processes) (seq-filter #'detached-process-succeeded-p processes))
      process-table)

    (detached-consult--make-source
      "Remote"
      '(?e . "External Host")
      t
      (lambda (processes) (seq-filter #'detached-process-remote-p processes))
      process-table)))

;;;; Commands
;;;###autoload
(defun detached-consult-process ()
  "Enhanced `detached-view-process' command."
  (interactive)
  (unless (require 'consult nil 'noerror)
    (error "Install Consult to use detached-consult"))
  (when-let* ((process-table (make-hash-table :test #'equal))
               (sources (detached-consult--create-sources process-table))
               (selected (consult--multi sources
                           :prompt "Select process: "
                           :require-match t
                           :sort nil)))
    (detached-view-process (gethash (car selected) process-table))))

(provide 'detached-consult)

;;; detached-consult.el ends here
