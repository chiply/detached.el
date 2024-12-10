;;; detached-consult.el --- Detached interface using Consult multi sources -*- lexical-binding: t -*-

;; Copyright (C) 2021-2024  Free Software Foundation, Inc.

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

(declare-function consult--multi "consult")

;;;; Variables

(defcustom detached-consult-hidden-predicates nil
  "Predicates for processs that should be hidden."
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

(defvar detached-consult--source-process
  `(:category detached
			  :annotate detached--process-annotation-info
			  :action (lambda (x) (detached-view-process (detached--decode-process x)))
			  :items
			  ,(lambda ()
				 (mapcar #'car
						 (seq-remove
						  (lambda (x)
							(seq-find (lambda (predicate)
										(apply predicate `(,(cdr x))))
									  detached-consult-hidden-predicates))
                          (detached--process-candidates
                           (seq-sort-by #'detached-process-start-time #'> (detached--db-get-processes)))))))
  "All `detached' processs as a source for `consult'.")

(defvar detached-consult--source-running-process
  `(:narrow (?r . "Running")
            :hidden t
            :category detached
            :annotate detached--process-annotation-info
            :action (lambda (x) (detached-view-process (detached--decode-process x)))
            :items
            ,(lambda ()
               (mapcar #'car
                       (thread-last (detached--process-candidates
                                     (seq-sort-by #'detached-process-start-time #'> (detached--db-get-processes)))
                                    (seq-filter (lambda (it) (detached-process-running-p (cdr it))))))))
  "Running `detached' processs as a source for `consult'.")

(defvar detached-consult--source-terminated-process
  `(:narrow (?t . "Terminated")
            :hidden t
            :category detached
            :annotate detached--process-annotation-info
            :action (lambda (x) (detached-view-process (detached--decode-process x)))
            :items
            ,(lambda ()
               (mapcar #'car
                       (thread-last (detached--process-candidates
                                     (seq-sort-by #'detached-process-start-time #'> (detached--db-get-processes)))
                                    (seq-remove (lambda (it) (detached-process-running-p (cdr it))))))))
  "Terminated `detached' processs as a source for `consult'.")

(defvar detached-consult--source-failed-process
  `(:narrow (?f . "Failed")
            :hidden t
            :category detached
            :annotate detached--process-annotation-info
            :action (lambda (x) (detached-view-process (detached--decode-process x)))
            :items
            ,(lambda ()
               (mapcar #'car
                       (thread-last (detached--process-candidates
                                     (seq-sort-by #'detached-process-start-time #'> (detached--db-get-processes)))
                                    (seq-filter (lambda (it) (detached-process-failed-p (cdr it))))))))
  "Failed `detached' processs as a source for `consult'.")

(defvar detached-consult--source-succeeded-process
  `(:narrow (?s . "Succeeded")
            :hidden t
            :category detached
            :annotate detached--process-annotation-info
            :action (lambda (x) (detached-view-process (detached--decode-process x)))
            :items
            ,(lambda ()
               (mapcar #'car
                       (thread-last (detached--process-candidates
                                     (seq-sort-by #'detached-process-start-time #'> (detached--db-get-processes)))
                                    (seq-filter (lambda (it) (detached-process-succeeded-p (cdr it))))))))
  "Succeeded `detached' processs as a source for `consult'.")

(defvar detached-consult--source-remote-process
  `(:narrow (?e . "External Host")
            :hidden t
            :category detached
            :annotate detached--process-annotation-info
            :action (lambda (x) (detached-view-process (detached--decode-process x)))
            :items
            ,(lambda ()
               (mapcar #'car
                       (thread-last (detached--process-candidates
                                     (seq-sort-by #'detached-process-start-time #'> (detached--db-get-processes)))
                                    (seq-filter (lambda (it) (detached-process-remote-p (cdr it))))))))
  "Remote host `detached' sessions as a source for `consult'.")

;;;; Commands

;;;###autoload
(defun detached-consult-process ()
  "Enhanced `detached-view-process' command."
  (interactive)
  (unless (require 'consult nil 'noerror)
	(error "Install Consult to use detached-consult"))
  (consult--multi detached-consult-sources
				  :prompt "Select process: "
				  :require-match t
				  :sort nil))

(provide 'detached-consult)

;;; detached-consult.el ends here
