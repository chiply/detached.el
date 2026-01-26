;;; detached-ui.el --- The user interface for detached processes -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Free Software Foundation, Inc.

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
(declare-function detached-delete-process "detached")
(declare-function detached-terminate-process "detached")
(declare-function detached-process-terminated-p "detached")
(declare-function detached-process-running-p "detached")

;;;; Variables

(defcustom detached-ui-completing-read-annotation-format
  '((:width 3 :padding 2 :function detached-ui-status-str :face detached-ui-failure-face)
     (:width 40 :padding 4 :function detached-ui-note-title-str :face detached-ui-note-face)
     (:width 40 :padding 4 :function detached-process-working-directory-str :face detached-ui-working-dir-face)
     (:width 10 :padding 4 :function detached-ui-duration-str :face detached-ui-duration-face)
     (:width 12 :padding 4 :function detached-ui-creation-str :face detached-ui-creation-face))
  "The format of the annotations for completing-read interface."
  :type '(repeat symbol)
  :group 'detached)

(defcustom detached-ui-process-list-format
  '((:name "Command" :width 50 :function detached-process-identifier :face nil)
     (:name "Status" :width 8 :function detached-ui-status-str :face detached-ui-failure-face)
     (:name "Note" :width 30 :function detached-ui-note-title-str :face detached-ui-note-face)
     (:name "Working Dir" :width 35 :function detached-process-working-directory-str :face detached-ui-working-dir-face)
     (:name "Duration" :width 12 :function detached-ui-duration-str :face detached-ui-duration-face)
     (:name "Created" :width 15 :function detached-ui-creation-str :face detached-ui-creation-face))
  "The format of the columns for the tabulated list interface."
  :type '(repeat symbol)
  :group 'detached)

(defcustom detached-ui-mark-character ?*
  "Character used to mark entries in the process list."
  :type 'character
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

(defface detached-ui-marked-face
  '((t :inherit warning))
  "Face used to highlight marked entries in `detached'.")

;;;;; Private

(defvar-local detached-ui--items-fn nil)
(defvar-local detached-ui--id-fn nil)
(defvar-local detached-ui--list-format nil)
(defvar-local detached-ui--marked-processes nil
  "Hash table of marked process IDs in the current buffer.")

;;;; Functions

;;;;; Completing-Read

(defun detached-ui-select-process (&optional predicate auto-select)
  "Select a process through `completing-read'.

Optionally provide a PREDICATE to filter the candidates with.
Optionally provide AUTO-SELECT to t if a single candidate should be
selected automatically."
  (let* ((processes (detached-get-processes))
          (sorted-processes (seq-sort-by #'detached-process-start-time #'> processes))
          (filtered-processes (if predicate
                                (seq-filter predicate sorted-processes)
                                sorted-processes)))
    (cond ((null filtered-processes) nil)
      ((and (= (length filtered-processes) 1) auto-select)
        (detached-process-id (car filtered-processes)))
      (t
        (let* ((process-table (make-hash-table :test #'equal :size (length filtered-processes)))
                (candidates (seq-map
                              (lambda (process)
                                (let* ((command (detached-process-identifier process))
                                        (process-id (plist-get process :id))
                                        (candidate (format "%s %s" command
                                                     (propertize (format "[%s]" process-id)
                                                       'display ""))))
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
          (detached-process-id (gethash cand process-table)))))))

;;;;; Tabulated List Interface

(cl-defun detached-ui-list (&key (items-fn #'detached-db-get-processes)
                             (id-fn #'detached-process-id)
                             (list-format detached-ui-process-list-format)
                             (buffer "*Detached Processes*")
                             (mode #'detached-ui-process-mode))
  "Display a tabulated list of items in BUFFER."
  (let ((buffer (get-buffer-create buffer)))
    (with-current-buffer buffer
      ;; 1. Initialize the mode
      (funcall mode)

      ;; 2. Save the configuration
      (setq-local detached-ui--items-fn items-fn
        detached-ui--id-fn id-fn
        detached-ui--list-format list-format)

      ;; 3. Initialize marked processes hash table
      (unless detached-ui--marked-processes
        (setq-local detached-ui--marked-processes (make-hash-table :test #'equal)))

      ;; 4. Configure revert
      (setq-local revert-buffer-function #'detached-ui--revert-buffer)

      ;; 5. Populate the buffer
      (detached-ui--revert-buffer))

    (switch-to-buffer buffer)))

;;;;; Strings

(defun detached-ui-note-title-str (process)
  "Return string for the PROCESS note title."
  (or (plist-get process :note-title) ""))

(defun detached-process-working-directory-str (process)
  "Return string for the PROCESS working-directory."
  (or (detached-process-working-directory process) ""))

(defun detached-ui-status-str (process)
  "Return string if PROCESS has failed."
  (cond ((detached-process-terminated-p process)
          (if (detached-process-failed-p process) "!" ""))
    ((detached-process-running-p process)
      (if (detached-process-monitored-p process) "*" "?"))
    (t "")))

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

;;;;; Mark/Unmark Commands

(defun detached-ui-mark ()
  "Mark the process at point and move to the next line."
  (interactive)
  (when-let ((process-id (tabulated-list-get-id)))
    (puthash process-id t detached-ui--marked-processes)
    (tabulated-list-put-tag (propertize (char-to-string detached-ui-mark-character)
                              'face 'detached-ui-marked-face))
    (forward-line 1)))

(defun detached-ui-unmark ()
  "Unmark the process at point and move to the next line."
  (interactive)
  (when-let ((process-id (tabulated-list-get-id)))
    (remhash process-id detached-ui--marked-processes)
    (tabulated-list-put-tag " ")
    (forward-line 1)))

(defun detached-ui-unmark-backward ()
  "Move up one line and unmark the process there."
  (interactive)
  (forward-line -1)
  (when-let ((process-id (tabulated-list-get-id)))
    (remhash process-id detached-ui--marked-processes)
    (tabulated-list-put-tag " ")))

(defun detached-ui-mark-all ()
  "Mark all processes in the list."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (when-let ((process-id (tabulated-list-get-id)))
        (puthash process-id t detached-ui--marked-processes)
        (tabulated-list-put-tag (propertize (char-to-string detached-ui-mark-character)
                                  'face 'detached-ui-marked-face)))
      (forward-line 1)))
  (message "All processes marked"))

(defun detached-ui-unmark-all ()
  "Unmark all processes in the list."
  (interactive)
  (clrhash detached-ui--marked-processes)
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (tabulated-list-put-tag " ")
      (forward-line 1)))
  (message "All processes unmarked"))

(defun detached-ui-toggle-marks ()
  "Toggle marks: mark unmarked processes and unmark marked ones."
  (interactive)
  (let ((new-marks (make-hash-table :test #'equal)))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let ((process-id (tabulated-list-get-id)))
          (if (gethash process-id detached-ui--marked-processes)
            (tabulated-list-put-tag " ")
            (puthash process-id t new-marks)
            (tabulated-list-put-tag (propertize (char-to-string detached-ui-mark-character)
                                      'face 'detached-ui-marked-face))))
        (forward-line 1)))
    (setq detached-ui--marked-processes new-marks))
  (message "Marks toggled"))

(defun detached-ui-mark-regexp (regexp)
  "Mark all processes whose command matches REGEXP."
  (interactive "sMark processes matching regexp: ")
  (let ((count 0))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((process-id (tabulated-list-get-id))
                     (entry (tabulated-list-get-entry))
                     (command (aref entry 0)))
          (when (string-match-p regexp command)
            (puthash process-id t detached-ui--marked-processes)
            (tabulated-list-put-tag (propertize (char-to-string detached-ui-mark-character)
                                      'face 'detached-ui-marked-face))
            (setq count (1+ count))))
        (forward-line 1)))
    (message "Marked %d process%s" count (if (= count 1) "" "es"))))

;;;;; Execution Commands

(defun detached-ui--get-marked-or-current ()
  "Return list of marked process IDs, or current process ID if none marked."
  (let ((marked (hash-table-keys detached-ui--marked-processes)))
    (if marked
      marked
      (when-let ((current (tabulated-list-get-id)))
        (list current)))))

(defun detached-ui-delete-marked ()
  "Delete all marked processes (or current process if none marked).
Prompts for confirmation before deletion.
Uses `detached-delete-process' which only works on terminated processes."
  (interactive)
  (let* ((process-ids (detached-ui--get-marked-or-current))
          ;; Filter to only terminated processes
          (terminated-ids (seq-filter #'detached-process-terminated-p process-ids))
          (skipped (- (length process-ids) (length terminated-ids))))
    (cond
      ((null process-ids)
        (message "No processes to delete"))
      ((null terminated-ids)
        (message "Cannot delete: all selected processes are still running"))
      (t
        (let ((count (length terminated-ids)))
          (when (yes-or-no-p (format "Delete %d terminated process%s%s? "
                               count
                               (if (= count 1) "" "es")
                               (if (> skipped 0)
                                 (format " (skipping %d running)" skipped)
                                 "")))
            (let ((deleted 0))
              (dolist (process-id terminated-ids)
                (condition-case err
                  (progn
                    (detached-delete-process process-id)
                    (remhash process-id detached-ui--marked-processes)
                    (setq deleted (1+ deleted)))
                  (error (message "Failed to delete process %s: %s"
                           process-id (error-message-string err)))))
              (revert-buffer)
              (message "Deleted %d process%s%s"
                deleted
                (if (= deleted 1) "" "es")
                (if (> skipped 0)
                  (format " (skipped %d running)" skipped)
                  "")))))))))

(defun detached-ui-terminate-marked ()
  "Terminate all marked running processes (or current process if none marked).
Prompts for confirmation before terminating.
Uses `detached-terminate-process' which only works on running processes."
  (interactive)
  (let* ((process-ids (detached-ui--get-marked-or-current))
          ;; Filter to only running processes
          (running-ids (seq-filter #'detached-process-running-p process-ids))
          (skipped (- (length process-ids) (length running-ids))))
    (cond
      ((null process-ids)
        (message "No processes to terminate"))
      ((null running-ids)
        (message "Cannot terminate: all selected processes are already terminated"))
      (t
        (let ((count (length running-ids)))
          (when (yes-or-no-p (format "Terminate %d running process%s%s? "
                               count
                               (if (= count 1) "" "es")
                               (if (> skipped 0)
                                 (format " (skipping %d terminated)" skipped)
                                 "")))
            (let ((terminated 0))
              (dolist (process-id running-ids)
                (condition-case err
                  (progn
                    (detached-terminate-process process-id)
                    (remhash process-id detached-ui--marked-processes)
                    (setq terminated (1+ terminated)))
                  (error (message "Failed to terminate process %s: %s"
                           process-id (error-message-string err)))))
              ;; Give processes time to terminate before refreshing
              (run-with-timer 1.0 nil #'revert-buffer)
              (message "Terminated %d process%s%s"
                terminated
                (if (= terminated 1) "" "es")
                (if (> skipped 0)
                  (format " (skipped %d terminated)" skipped)
                  "")))))))))

(defun detached-ui-execute-on-marked (function)
  "Execute FUNCTION on all marked processes (or current process if none marked).
FUNCTION should accept a process ID as its argument."
  (interactive "aFunction to execute: ")
  (let ((process-ids (detached-ui--get-marked-or-current)))
    (if (not process-ids)
      (message "No processes selected")
      (dolist (process-id process-ids)
        (condition-case err
          (funcall function process-id)
          (error (message "Failed to execute on process %s: %s"
                   process-id (error-message-string err)))))
      (revert-buffer)
      (message "Executed function on %d process%s"
        (length process-ids)
        (if (= (length process-ids) 1) "" "es")))))

;;;;; Information Commands

(defun detached-ui-show-marked-count ()
  "Display the number of marked processes."
  (interactive)
  (let ((count (hash-table-count detached-ui--marked-processes)))
    (message "%d process%s marked" count (if (= count 1) "" "es"))))

;;;; Support functions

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
  (let ((items (funcall detached-ui--items-fn))
         (current-id (tabulated-list-get-id)))

    ;; 1. Re-compute column widths based on the new content
    ;;    (We must do this every time because new data might be wider)
    (setq tabulated-list-format
      (detached-ui--compute-tabulated-format items detached-ui--list-format))

    ;; 2. Re-initialize the header to reflect potentially new widths
    (tabulated-list-init-header)

    ;; 3. Generate the entries
    (setq tabulated-list-entries
      (seq-map
        (lambda (item)
          (list (funcall detached-ui--id-fn item)
            (detached-ui--item-to-columns item detached-ui--list-format)))
        items))

    ;; 4. Print the table
    (tabulated-list-print t)

    ;; 5. Restore marks
    (detached-ui--restore-marks)

    ;; 6. Try to restore position
    (when current-id
      (goto-char (point-min))
      (let ((found nil))
        (while (and (not found) (not (eobp)))
          (when (equal (tabulated-list-get-id) current-id)
            (setq found t))
          (unless found
            (forward-line 1)))))))

(defun detached-ui--restore-marks ()
  "Restore mark indicators after buffer refresh."
  (when detached-ui--marked-processes
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let ((process-id (tabulated-list-get-id)))
          (when (gethash process-id detached-ui--marked-processes)
            (tabulated-list-put-tag (propertize (char-to-string detached-ui-mark-character)
                                      'face 'detached-ui-marked-face))))
        (forward-line 1)))))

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

(defvar detached-ui-process-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Standard navigation
    (define-key map (kbd "g") #'revert-buffer)

    ;; Mark/Unmark operations
    (define-key map (kbd "m") #'detached-ui-mark)
    (define-key map (kbd "u") #'detached-ui-unmark)
    (define-key map (kbd "DEL") #'detached-ui-unmark-backward)
    (define-key map (kbd "U") #'detached-ui-unmark-all)
    (define-key map (kbd "M") #'detached-ui-mark-all)
    (define-key map (kbd "t") #'detached-ui-toggle-marks)
    (define-key map (kbd "% m") #'detached-ui-mark-regexp)

    ;; Bulk execution operations (uppercase for bulk, matching detached conventions)
    (define-key map (kbd "X d") #'detached-ui-delete-marked)
    (define-key map (kbd "X k") #'detached-ui-terminate-marked)
    (define-key map (kbd "X !") #'detached-ui-execute-on-marked)

    ;; Information
    (define-key map (kbd "?") #'detached-ui-show-marked-count)

    map)
  "Keymap for `detached-ui-process-mode'.")

(define-derived-mode detached-ui-process-mode tabulated-list-mode "Detached"
  "Major mode for browsing detached processes in a table.

This mode supports marking entries and performing bulk operations.
It inherits from `detached-action-map' which provides single-process commands.

Key bindings:
\\{detached-ui-process-mode-map}

Marking commands:
  m     - Mark current process
  u     - Unmark current process
  DEL   - Unmark process on previous line
  M     - Mark all processes
  U     - Unmark all processes
  t     - Toggle marks
  % m   - Mark processes matching regexp

Bulk execution commands (X prefix):
  X d   - Delete marked terminated processes (or current if none marked)
  X k   - Terminate marked running processes (or current if none marked)
  X !   - Execute function on marked processes (or current if none marked)

Single process commands (from detached-action-map):
  a     - Attach to process
  c     - Compile process (view with compilation mode)
  D     - Delete process (terminated only)
  K     - Terminate process (running only)
  l     - List processes
  n     - Edit process note
  t     - Tail process
  v     - View process output
  w     - Copy process output
  .     - Describe process

Other commands:
  g     - Refresh the list
  ?     - Show count of marked processes"
  (setq tabulated-list-padding 2)
  (set-keymap-parent detached-ui-process-mode-map detached-action-map)
  ;; Initialize marked processes hash table
  (unless detached-ui--marked-processes
    (setq-local detached-ui--marked-processes (make-hash-table :test #'equal))))

(provide 'detached-ui)

;;; detached-ui.el ends here
