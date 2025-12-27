;;; detached-ui.el --- The user interface for detached processes -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Free Software Foundation, Inc.

;; URL: https://sr.ht/~niklaseklund/detached.el/
;; Version: 1.0.0
;; Package-Requires: ((emacs "29.1"))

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

;; This packages implements the user interfaces for detached.

;;; Code:

;;;; Requirements

;;;; Forward declarations

(declare-function detached-get-processes "detached")
(declare-function detached-process-start-time "detached")
(declare-function detached-process-exit-code "detached")
(declare-function detached-process-status "detached")
(declare-function detached-process-identifier "detached")
(declare-function detached-process-duration "detached")

;;;; Variables

(defcustom detached-ui-annotation-format
  '((:width 3 :padding 2 :function detached-ui-status-str :face detached-ui-failure-face)
     (:width 40 :padding 4 :function detached-ui-note-title-str :face detached-ui-note-face)
     (:width 40 :padding 4 :function detached-process-working-directory :face detached-ui-working-dir-face)
     (:width 10 :padding 4 :function detached-ui-duration-str :face detached-ui-duration-face)
     (:width 12 :padding 4 :function detached-ui-creation-str :face detached-ui-creation-face))
  "The format of the annotations."
  :type '(repeat symbol)
  :group 'detached)

;;;;; Faces

(defface detached-ui-failure-face
  '((t :inherit error))
  "Face used to highlight failure in `detached'.")

(defface detached-ui-note-face
  '((t :inherit font-lock-comment-face))
  "Face used to highlight note title in `detached'.")

(defface detached-ui-duration-face
  '((t :inherit font-lock-builtin-face))
  "Face used to highlight duration in `detached'.")

(defface detached-ui-creation-face
  '((t :inherit font-lock-comment-face))
  "Face used to highlight date in `detached'.")

(defface detached-ui-working-dir-face
  '((t :inherit font-lock-variable-name-face))
  "Face used to highlight working directory in `detached'.")

(defface detached-ui-identifier-face
  '((t :inherit font-lock-comment-face))
  "Face used to highlight identifier in `detached'.")

;;;; Functions

(defun detached-ui-select-process (&optional predicate)
  "Select a process through `completing-read'.

Optionally provide a PREDICATE to filter the candidates with."
  (let* ((processes (detached-get-processes))
          (sorted-processes (seq-sort-by #'detached-process-start-time #'> processes))
          (filtered-processes (if predicate
                                (seq-filter predicate sorted-processes)
                                sorted-processes))
          (process-table (make-hash-table :test #'equal :size (length filtered-processes)))
          (candidates (seq-map
                        (lambda (process)
                          (let* ((command (detached-process-identifier process))
                                  (process-id (plist-get process :id))
                                  (candidate (format "%s %s" command
                                               (propertize (format "[%s]" process-id)
                                                 'face 'detached-ui-identifier-face))))
                            (puthash candidate process process-table)
                            candidate))
                        filtered-processes))
          (metadata `(metadata
                       (category . detached)
                       (cycle-sort-function . identity)
                       (display-sort-function . identity)
                       (affixation-function . ,(lambda (cands)
                                                 (detached-ui--affixation-function cands process-table)))))
          (collection (lambda (string predicate action)
                        (if (eq action 'metadata)
                          metadata
                          (complete-with-action action candidates string predicate))))
          (cand (completing-read "Select process: " collection nil t)))
    (gethash cand process-table)))

;;;;; Strings

(defun detached-ui-note-title-str (process)
  "Return string for the PROCESS note title."
  (or (plist-get process :note-title) ""))

(defun detached-ui-status-str (process)
  "Return string if PROCESS has failed."
  (pcase (detached-process-status process)
    ("terminated" (if (= (detached-process-exit-code process) 0) "" "!"))
    ("running" "*")
    (_ "")))

(defun detached-ui-creation-str (process)
  "Return PROCESS's creation time."
  (format-time-string "%b %d %H:%M" (detached-process-start-time process)))

(defun detached-ui-duration-str (process)
  "Return PROCESS's duration time."
  (let* ((duration (round (detached-process-duration process)))
          (hours (/ duration 3600))
          (minutes (/ (mod duration 3600) 60))
          (seconds (mod duration 60)))
    (cond ((> duration 3600) (format "%sh %sm %ss" hours minutes seconds))
      ((> duration 60) (format "%sm %ss" minutes seconds))
      (t (format "%ss" seconds)))))

;;;; Support functions

(defun detached-ui--create-candidates (processes)
  "Create candidate strings from PROCESSES and populate PROCESS-TABLE.
Returns a cons of (candidates . process-table)."
  (let ((process-table (make-hash-table :test #'equal :size (length processes))))
    (cons
      (seq-map
        (lambda (process)
          (let* ((command (detached-process-identifier process))
                  (process-id (plist-get process :id))
                  (candidate (format "%s %s" command
                               (propertize (format "[%s]" process-id)
                                 'face 'detached-ui-identifier-face))))
            (puthash candidate process process-table)
            candidate))
        processes)
      process-table)))

(defun detached-ui--affixation-function (candidates process-table)
  "Return affixations for CANDIDATES using PROCESS-TABLE for lookup.
Each candidate is transformed to (candidate prefix suffix) format."
  (let* ((processes (seq-map (lambda (cand) (gethash cand process-table))
                      candidates))
          (max-length (if candidates
                        (seq-max (seq-map #'length candidates))
                        0))
          (widths (detached-ui--compute-annotation-widths processes)))
    (seq-map-indexed
      (lambda (candidate idx)
        (let* ((process (nth idx processes))
                (padding (make-string (- max-length (length candidate)) ?\s))
                (suffix (concat padding "  " (detached-ui--format-annotation process widths))))
          (list candidate "" suffix)))
      candidates)))

(defun detached-ui--compute-annotation-widths (processes)
  "Compute optimal widths for annotations based on PROCESSES."
  (seq-map
    (lambda (annotation)
      (let ((fun (plist-get annotation :function))
             (max-width (plist-get annotation :width)))
        (cons fun
          (if processes
            (min max-width (seq-max (seq-map (lambda (p) (length (funcall fun p))) processes)))
            0))))
    detached-ui-annotation-format))

(defun detached-ui--format-annotation (process widths)
  "Format annotation for PROCESS using WIDTHS."
  (mapconcat
    (lambda (annotation)
      (let* ((fun (plist-get annotation :function))
              (width (alist-get fun widths))
              (str (funcall fun process))
              (face (plist-get annotation :face))
              (padding (plist-get annotation :padding)))
        (when (> width 0)
          (concat
            (truncate-string-to-width (propertize str 'face face) width 0 ?\s)
            (make-string padding ?\s)))))
    detached-ui-annotation-format
    ""))

(provide 'detached-ui)

;;; detached-ui.el ends here
