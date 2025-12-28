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

(defcustom detached-ui-completing-read-annotation-format
  '((:width 3 :padding 2 :function detached-ui-status-str :face detached-ui-failure-face)
     (:width 40 :padding 4 :function detached-ui-note-title-str :face detached-ui-note-face)
     (:width 40 :padding 4 :function detached-process-working-directory :face detached-ui-working-dir-face)
     (:width 10 :padding 4 :function detached-ui-duration-str :face detached-ui-duration-face)
     (:width 12 :padding 4 :function detached-ui-creation-str :face detached-ui-creation-face))
  "The format of the annotations for completing-read interface."
  :type '(repeat symbol)
  :group 'detached)

(defcustom detached-ui-process-list-format
  '((:name "Command" :width 50 :function detached-process-identifier :face nil)
     (:name "Status" :width 8 :function detached-ui-status-str :face detached-ui-failure-face)
     (:name "Note" :width 30 :function detached-ui-note-title-str :face detached-ui-note-face)
     (:name "Working Dir" :width 35 :function detached-process-working-directory :face detached-ui-working-dir-face)
     (:name "Duration" :width 12 :function detached-ui-duration-str :face detached-ui-duration-face)
     (:name "Created" :width 15 :function detached-ui-creation-str :face detached-ui-creation-face))
  "The format of the columns for the tabulated list interface."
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

;;;;; Private

(defvar-local detached-ui--items-fn nil)
(defvar-local detached-ui--id-fn nil)
(defvar-local detached-ui--list-format nil)

;;;; Functions

;;;;; Completing-Read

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

;;;;; Tabulated List Interface

(cl-defun detached-ui-list (&key (items-fn #'detached-db-get-processes)
                             (id-fn #'detached-process-id)
                             (list-format detached-ui-tabulated-list-format)
                             (buffer "*Detached Processes*")
                             (mode #'detached-ui-process-mode))
  "Display a tabulated list of items in BUFFER.
Configures the buffer to support refreshing (via 'g') by saving the 
provided arguments as buffer-local variables."
  (let ((buffer (get-buffer-create buffer)))
    (with-current-buffer buffer
      ;; 1. Initialize the mode (clears previous locals)
      (funcall mode)

      ;; 2. Save the configuration "ingredients" locally
      (setq-local detached-ui--items-fn items-fn
        detached-ui--id-fn id-fn
        detached-ui--list-format list-format)

      ;; 3. Hook into Emacs' standard revert mechanism (binds 'g')
      (setq-local revert-buffer-function #'detached-ui--revert-buffer)

      ;; 4. Populate the buffer for the first time
      (detached-ui--revert-buffer))

    (switch-to-buffer buffer)))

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

;;;; Commands

(defun detached-ui-list-processes ()
  "Display detached processes in a tabulated list."
  (interactive)
  (detached-ui-list))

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
    detached-ui-completing-read-annotation-format))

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
    detached-ui-completing-read-annotation-format
    ""))

;;;;; Tabulated list

(defun detached-ui--revert-buffer (&rest _args)
  "Refresh the buffer by re-fetching items and re-computing the layout.
_ARGS are ignored, but required for `revert-buffer-function' compatibility."
  (let ((items (funcall detached-ui--items-fn)))

    ;; 1. Re-compute column widths based on the new content
    ;;    (We must do this every time because new data might be wider)
    (setq tabulated-list-format
      (detached-ui--compute-tabulated-format items detached-ui--list-format))

    ;; 2. Re-initialize the header to reflect potentially new widths
    (tabulated-list-init-header)

    ;; 3. generate the entries
    (setq tabulated-list-entries
      (seq-map
        (lambda (item)
          (list (funcall detached-ui--id-fn item)
            (detached-ui--item-to-columns item detached-ui--list-format)))
        items))

    ;; 4. Print the table (t = attempt to preserve cursor position)
    (tabulated-list-print t)))

(defun detached-ui--compute-tabulated-format (items list-format)
  "Compute the `tabulated-list-format` vector based on ITEMS and LIST-FORMAT.
Calculates the width for each column by finding the maximum length of
the data in that column (or the header name), capped by the :width
property in LIST-FORMAT."
  (vconcat
    (seq-map
      (lambda (col-config)
        (let* ((name (plist-get col-config :name))
                (fun (plist-get col-config :function))
                (max-allowed (plist-get col-config :width))
                ;; 1. Measure the length of the column header
                (header-width (length name))
                ;; 2. Measure the max length of the content for this column
                (content-width (if items
                                 (seq-max (seq-map
                                            (lambda (item) (length (funcall fun item)))
                                            items))
                                 0))
                ;; 3. Determine optimal width:
                (calculated-width (max header-width content-width))
                (final-width (if max-allowed
                               (min calculated-width max-allowed)
                               calculated-width)))
          (list name final-width t))) ;; t enables sorting by this column
      list-format)))

(defun detached-ui--item-to-columns (item list-format)
  "Convert ITEM to a vector of column values based on LIST-FORMAT."
  (vconcat
    (seq-map
      (lambda (col)
        (let* ((fun (plist-get col :function))
                (str (funcall fun item))
                (face (plist-get col :face)))
          (if face
            (propertize str 'face face)
            str)))
      list-format)))

;;;; Major modes

(define-derived-mode detached-ui-process-mode tabulated-list-mode "Detached"
  "Major mode for browsing detached processes in a table."
  (setq tabulated-list-padding 2))

(provide 'detached-ui)

;;; detached-ui.el ends here
