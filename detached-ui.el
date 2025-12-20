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

(defcustom detached-ui-command-format
  '(:width 70 :padding 4 :function detached-ui-command-str)
  "The format for displaying the command."
  :type 'integer
  :group 'detached)

;;;;; Private

(defvar detached-ui--annotation-widths nil
  "An alist of widths to use for annotation.")

(defvar detached-ui--process-candidates nil
  "An alist of process candidates.")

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
  '((t :inherit font-lock-variable-name-face))
  "Face used to highlight identifier in `detached'.")

;;;; Functions

(defun detached-ui-select-process (&optional predicate)
  "Select a process through `completing-read'.

Optionally provide a PREDICATE to filter the candidates with."
  (let* ((processes (detached-get-processes))
          (sorted-processes (seq-sort-by #'detached-process-start-time #'> processes))
          (candidates (detached-ui--process-candidates sorted-processes))
          (filtered-candidates (if predicate (seq-filter predicate candidates) candidates))
          (metadata `(metadata
                       (category . detached)
                       (cycle-sort-function . identity)
                       (display-sort-function . identity)
                       (annotation-function . detached-ui--process-annotation-info)
                       (affixation-function .
                         ,(lambda (cands)
                            (seq-map (lambda (s)
                                       `(,s nil ,(detached-ui--process-annotation-info s)))
                              cands)))))
          (collection (lambda (string predicate action)
                        (if (eq action 'metadata)
                          metadata
                          (complete-with-action action filtered-candidates string predicate))))
          (cand (completing-read "Select process: " collection nil t)))
    (detached-ui--decode-process cand)))

;;;;; Strings

(defun detached-ui-note-title-str (process)
  "Return string for the PROCESS note title.
Removes leading '*' or '#' characters followed by spaces."
  (or (plist-get process :note-title) ""))

(defun detached-ui-status-str (process)
  "Return string if PROCESS has failed."
  (pcase (detached-process-status process)
    ("terminated" (if (= (detached-process-exit-code process) 0)
                    ""
                    "!"))
    ("running" "*")
    (_ "")))

(defun detached-ui-creation-str (process)
  "Return PROCESS's creation time."
  (format-time-string
    "%b %d %H:%M"
    (detached-process-start-time process)))

(defun detached-ui-duration-str (process)
  "Return PROCESS's duration time."
  (let* ((duration (round (detached-process-duration process)))
          (hours (/ duration 3600))
          (minutes (/ (mod duration 3600) 60))
          (seconds (mod duration 60)))
    (cond ((> duration (* 60 60)) (format "%sh %sm %ss" hours minutes seconds))
      ((> duration 60) (format "%sm %ss" minutes seconds))
      (t (format "%ss" seconds)))))

(defun detached-ui-command-str (process max-length)
  "Return PROCESS's command as a string restrict it to MAX-LENGTH."
  (let ((command (detached-process-identifier process)))
    (if (<= (length command) max-length)
      (truncate-string-to-width
        command
        max-length
        0 ?\s)
      (concat (substring (detached-process-identifier process) 0 (- max-length 3)) "..."))))

;;;; Support functions

(defun detached-ui--process-candidates (processes)
  "Return an alist of PROCESSES candidates."
  (when processes
    (setq detached-ui--annotation-widths
      (detached-ui--annotation-widths processes detached-ui-annotation-format))
    (let ((command-length
            (thread-last processes
              (seq-map #'detached-process-identifier)
              (seq-map #'length)
              (seq-max)
              (min (plist-get detached-ui-command-format :width)))))
      (let ((command-fun (plist-get detached-ui-command-format :function)))
        (setq detached-ui--process-candidates
          (thread-last processes
            (seq-map (lambda (it)
                       `(,(apply command-fun `(,it ,command-length))
                          . ,it)))
            (detached-ui--process-deduplicate)
            (seq-map (lambda (it)
                       `(,(concat (car it)
                            (make-string (plist-get detached-ui-command-format :padding) ?\s))
                          . ,(cdr it))))))))))

(defun detached-ui--process-annotation-info (item)
  "Associate ITEM to a process and return ts annotation."
  (let ((process (cdr (assoc item detached-ui--process-candidates))))
    (string-join
      (cl-loop for annotation in detached-ui-annotation-format
        collect (let ((str (funcall (plist-get annotation :function) process))
                       (width (alist-get (plist-get annotation :function) detached-ui--annotation-widths)))
                  (when (> width 0)
                    (concat
                      (truncate-string-to-width
                        (propertize str 'face (plist-get annotation :face))
                        width
                        0 ?\s)
                      (make-string (plist-get annotation :padding) ?\s)))))
      "")))

(defun detached-ui--decode-process (item)
  "Return the process associated with ITEM."
  (cdr (assoc item detached-ui--process-candidates)))

(defun detached-ui--process-deduplicate (processes)
  "Make car of PROCESSES unique by adding an identifier to it."
  (let* ((ht (make-hash-table :test #'equal :size (length processes)))
          (occurences
            (thread-last processes
              (seq-group-by #'car)
              (seq-map (lambda (it) (seq-length (cdr it))))
              (seq-max)))
          (identifier-width (if (> occurences 1)
                              (+ (length (number-to-string occurences)) 3)
                              0))
          (reverse-processes (seq-reverse processes)))
    (dolist (process reverse-processes)
      (if-let (count (gethash (car process) ht))
        (setcar process (format "%s%s" (car process)
                          (truncate-string-to-width
                            (propertize (format " (%s)" (puthash (car process) (1+ count) ht))
                              'face 'detached-ui-identifier-face)
                            identifier-width 0 ?\s)))
        (puthash (car process) 0 ht)
        (setcar process (format "%s%s" (car process) (make-string identifier-width ?\s)))))
    (seq-reverse reverse-processes)))

(defun detached-ui--annotation-widths (processes annotation-format)
  "Return widths for ANNOTATION-FORMAT based on PROCESSES."
  (seq-map (lambda (it) (detached-ui--annotation-width processes it)) annotation-format))

(defun detached-ui--annotation-width (processes annotation)
  "Determine width for ANNOTATION based on PROCESSES."
  (let ((annotation-fun (plist-get annotation :function))
         (width (plist-get annotation :width)))
    `(,annotation-fun .
       ,(thread-last processes
          (seq-map annotation-fun)
          (seq-map #'length)
          (seq-max)
          (min width)))))

(provide 'detached-ui)

;;; detached-ui.el ends here
