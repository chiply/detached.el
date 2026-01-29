;;; detached-org.el --- Integration with org -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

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

;; This packages implements integration with org.

;;; Code:

;;;; Requirements

(require 'detached-ui)

;;;;; Forward declartions

(declare-function org-babel-comint--prompt-filter "ob-comint")

(declare-function org-babel-get-src-block-info "ob-core")
(declare-function org-babel-result-end "ob-core")
(declare-function org-babel-insert-result "ob-core")
(declare-function org-babel-where-is-src-block-result "ob-core")
(declare-function org-babel-previous-src-block "ob-core")

(declare-function org-current-level "org")

(declare-function org-element-at-point "org-element")
(declare-function org-element-begin "org-element")
(declare-function org-element-property "org-element-ast")
(declare-function org-element-type "org-element-ast")

(declare-function org-trim "org-macs")

(declare-function org-table-align "org-table")

(defvar org-babel-src-block-regexp)

;;;; Variables

(defcustom detached-org-header-args
  '((shell . (:results output :session "default" :async t :detached t :detached-tail 20)))
  "Alist of language-specific header arguments for detached org babel blocks.
Each entry is (LANGUAGE . PLIST) where PLIST contains the header arguments."
  :type '(alist :key-type symbol
           :value-type plist)
  :group 'detached-org)

(defcustom detached-org-origin-lang
  '((ob-python . python)
     (default . shell))
  "Alist mapping Org Babel source block origins to programming
languages for detached execution.  Each element is of the form
(ORIGIN. LANGUAGE). The default key is a special entry used as a
fallback language when no specific mapping is found."
  :type '(alist :key-type symbol
           :value-type symbol)
  :group 'detached-org)

;;;; Functions

(defun detached-org-uuid (input-id)
  "Generate an org-uuid for INPUT-ID."
  (let ((input-uuid (detached-input-uuid input-id)))
    (format "detached-process:%s" input-uuid)))

(defun detached-org-extract-uuid (str)
  "Extract the org uuid from STR if present."
  (when (string-match (detached-org--uuid-regexp) str)
    (substring str (match-beginning 0) (match-end 0))))

(defun detached-org-uuid-to-input-uuid (org-uuid)
  "Convert ORG-UUID to input-uuid."
  (string-remove-prefix "detached-process:" org-uuid))

(defun detached-org-process-id (org-uuid)
  "Get the PROCESS-ID from the ORG-UUID."
  (detached-process-id
    (detached-input-uuid-to-process org-uuid)))

(defun detached-org-input-id (org-uuid)
  (detached-input-id
    (detached-input-uuid-to-input org-uuid)))

(defun detached-org-output (org-uuid)
  "Return the output for the ORG-UUID."
  (when-let* ((input-uuid (detached-org-uuid-to-input-uuid org-uuid))
               (process (detached-input-uuid-to-process input-uuid))
               (process-uuid (detached-process-uuid process))
               (process-id (detached-db-get-process-id process-uuid))
               (input (detached-input-uuid-to-input input-uuid))
               (input-id (detached-db-get-input-id
                           process-id
                           (detached-input-number input))))
    (detached-input-output input-id)))

(defun detached-org-metadata (org-uuid)
  "Return the metadata for the ORG-UUID."
  (when-let* ((input (detached-input-uuid-to-input org-uuid))
               (metadata (detached-input-metadatas input)))
    (detached-org--metadata-table metadata)))

(defun detached-org-result-p ()
  "Return t if point is on a results block, otherwise nil."
  (when (eq major-mode 'org-mode)
    (let* ((element (org-element-at-point))
            (type (org-element-type element)))
      (memq type '(example-block fixed-width)))))

(defun detached-org-buffer (org-uuid)
  "Return buffer with ORG-UUID."
  (let ((buffers
          (thread-last (buffer-list)
            ;; Org-mode buffers
            (seq-filter
              (lambda (it)
                (with-current-buffer it
                  (eq 'org-mode major-mode))))
            (seq-filter
              (lambda (it)
                (with-current-buffer it
                  (save-excursion
                    (detached-org-goto-src-block org-uuid))))))))
    ;; TODO: Should verify that there is a single buffer here
    (seq-first buffers)))

(defun detached-org-goto-src-block (org-uuid)
  "Goto babel src block associated with ORG-UUID."
  (goto-char (point-min))
  (catch 'found
    (while (search-forward org-uuid nil t)
      (when (detached-org-result-p)
        (org-babel-previous-src-block)
        (throw 'found t)))
    nil))

(defun detached-org-get-babel-result ()
  "Get the result content of the org babel block at point.
Works when called from either a source code block or a result block.
Returns the result content as a string, or nil if no result exists."
  (save-excursion
    (let* ((element (org-element-at-point))
            (type (org-element-type element)))

      ;; If on source block, move to its result
      (when (eq type 'src-block)
        (goto-char (org-element-begin element))
        (when-let ((result-pos (org-babel-where-is-src-block-result)))
          (goto-char result-pos)
          (forward-line 1)
          (setq element (org-element-at-point)
            type (org-element-type element))))

      ;; Extract content
      (when (memq type '(example-block fixed-width src-block))
        (string-trim (org-element-property :value element))))))

(defun detached-org-uuid-at-point ()
  "Return the detached UUID at point, if found."
  (when-let* ((result (detached-org-get-babel-result)))
    (detached-org-extract-uuid result)))

(defun detached-org-babel-remove-result (fn &rest args)
  "Remove results by calling FN with ARGS but keep the uuid."
  (pcase-let ((`(,_info ,_keep-keyword) args))
    (if-let* ((results (detached-org-get-babel-result))
               (uuid (detached-org-extract-uuid results)))
      (progn
        (apply fn args)
        (org-babel-insert-result uuid))
      (apply fn args))))

(defun detached-org--filter-result (result header-args)
  "Filter RESULT based on HEADER-ARGS parameters.

Supports three mutually exclusive filtering modes:

1. KEEP/REMOVE MODE (highest priority):
   - :detached-keep REGEXP - Keep only lines matching REGEXP
   - :detached-remove REGEXP - Remove lines matching REGEXP
   These are mutually exclusive; if both are specified, :detached-keep
   takes precedence.

2. START/END MODE (medium priority):
   - :detached-start N - Start from line N (1-indexed)
   - :detached-end N - End at line N (1-indexed, inclusive)
   Can be used together to specify a line range.

3. TAIL/HEAD MODE (lowest priority):
   - :detached-tail N - Show last N lines
   - :detached-head N - Show first N lines
   When both are specified, shows first N and last M lines with
   '...' separator in between (if there's a gap).

FILTER PRECEDENCE:
If multiple modes are specified, they are applied in this order:
1. Keep/Remove filters (if either :detached-keep or :detached-remove is present)
2. Start/End range (if either :detached-start or :detached-end is present)
3. Tail/Head (if either :detached-tail or :detached-head is present)

Only the first applicable mode is used; the others are ignored."
  (let* ((keep-regexp (cdr (assq :detached-keep header-args)))
          (remove-regexp (cdr (assq :detached-remove header-args)))
          (start-line (cdr (assq :detached-start header-args)))
          (end-line (cdr (assq :detached-end header-args)))
          (tail-lines (cdr (assq :detached-tail header-args)))
          (head-lines (cdr (assq :detached-head header-args)))
          ;; Use split-string with OMIT-NULLS to get actual lines
          (lines (split-string result "\n" t)))

    (cond
      ;; Priority 1: Keep/Remove mode
      ((or keep-regexp remove-regexp)
        (let ((filtered-lines
                (cond
                  ;; :detached-keep takes precedence over :detached-remove
                  (keep-regexp
                    (seq-filter (lambda (line)
                                  (string-match-p keep-regexp line))
                      lines))
                  (remove-regexp
                    (seq-filter (lambda (line)
                                  (not (string-match-p remove-regexp line)))
                      lines)))))
          (if filtered-lines
            (string-join filtered-lines "\n")
            "")))

      ;; Priority 2: Start/End mode
      ((or start-line end-line)
        (let* ((total-lines (length lines))
                (start-idx (if start-line (1- start-line) 0))
                (end-idx (if end-line (min end-line total-lines) total-lines))
                (selected-lines
                  (if (> start-idx (1- total-lines))
                    '()
                    (seq-subseq lines start-idx end-idx))))
          (if selected-lines
            (string-join selected-lines "\n")
            "")))

      ;; Priority 3: Tail/Head mode
      ((or tail-lines head-lines)
        (cond
          ;; Both head and tail specified - show both with separator
          ((and head-lines tail-lines)
            (let* ((total-lines (length lines))
                    (head-part (seq-take lines head-lines))
                    (tail-part (last lines tail-lines))
                    (head-count (length head-part))
                    (tail-count (length tail-part)))
              ;; Only show separator if head and tail don't cover all lines
              (if (>= (+ head-count tail-count) total-lines)
                ;; Head and tail overlap or cover everything - no separator
                (string-join lines "\n")
                ;; There's a gap - show head, separator, and tail
                (concat
                  (string-join head-part "\n")
                  "\n...\n"
                  (string-join tail-part "\n")))))

          ;; Only tail specified
          (tail-lines
            (string-join (last lines tail-lines) "\n"))

          ;; Only head specified
          (head-lines
            (string-join (seq-take lines head-lines) "\n"))))

      ;; No filtering parameters - return original result
      (t result))))

(defun detached-org-babel-insert-result (fn &rest args)
  "Limit the output that was generated from FN with ARGS."
  (pcase-let* ((`(,result ,result-params ,info ,hash ,lang ,exec-time) args)
                ;; TODO: Not sure why result is nil, but we can't handle it later in the code
                ;; Should be looked into sometime
                (result (or result ""))
                (header-args (nth 2 info)))
    (if (not (equal "t" (cdr (assq :detached header-args))))
      (apply fn args)
      (let* ((only-detached-uuid-regexp (rx "detached-process:"
                                          (group (regexp "[0-9a-fA-F-]+"))
                                          ":"
                                          (group (regexp "[0-9]+"))
                                          ":"
                                          (group (regexp "[0-9]+"))
                                          ":"
                                          (group (regexp "[0-9]+"))
                                          string-end))
              (original-results (detached-org-get-babel-result))
              (modified-result
                ;; TODO: The ansi-color apply shouldn't be here
                (ansi-color-apply
                  (detached-org--filter-result result header-args))))
        (if (string-match only-detached-uuid-regexp result)
          (apply fn args)
          (if-let ((uuid (detached-org-extract-uuid original-results)))
            ;; keep the uuid of the original content
            (setq modified-result
              (format "%s\n%s" uuid modified-result))
            ;; no previous uuid
            (setq modified-result result))
          (apply fn (list modified-result result-params info hash lang exec-time)))))))

(defun detached-org-setup ()
  "Setup integration with `org'."
  (advice-add 'org-babel-insert-result :around #'detached-org-babel-insert-result)
  (advice-add 'org-babel-remove-result :around #'detached-org-babel-remove-result))

(defun detached-org-show-process (process-id &optional session-name)
  "Show PROCESS-ID's outputs as org source blocks in a new buffer.
Displays as a heading with PROCESS-ID and properties in a new
buffer.

With double prefix argument, prompt for SESSION-NAME to use in the org
  babel blocks."
  (interactive (list (detached-select-process-dwim)
                 (when (equal current-prefix-arg '(16))
                   (read-string "Session name: ")))
    org-mode)
  (let* ((buffer (get-buffer-create (detached--get-buffer-name 'org-results))))
    (detached-parse-process-output process-id)
    (with-current-buffer buffer
      (erase-buffer)
      (org-mode)
      (insert (detached-org--generate-babel-blocks process-id session-name 1))
      (goto-char (point-min))
      (select-window
        (display-buffer buffer detached-display-buffer-action)))))

(defun detached-org-insert-process (process-id &optional session-name)
  "Insert PROCESS-ID's outputs as org source blocks into current
buffer.  Inserts as a subheading at point with PROCESS-ID heading and
properties.

With double prefix argument, prompt for SESSION-NAME to use in the org
  babel blocks."
  (interactive (list (detached-select-process-dwim)
                 (when (equal current-prefix-arg '(16))
                   (read-string "Session name: ")))
    org-mode)
  (let* ((level (1+ (or (org-current-level) 0))))
    (insert (detached-org--generate-babel-blocks process-id session-name level))))

(defun detached-org-view-result ()
  "View the result at point."
  (interactive nil org-mode)
  (when-let* ((org-uuid (detached-org-uuid-at-point))
               (output (detached-org-output org-uuid))
               (buffer (get-buffer-create (detached--get-buffer-name 'org-results))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (cd (detached-process-working-directory
              (detached-org-process-id org-uuid)))
        (org-mode)
        (insert output))
      (goto-char (point-min))
      (view-mode)
      (pop-to-buffer (current-buffer)))))

(defun detached-org-insert-metadata ()
  "Insert the metadata for the org-uuid at point."
  (interactive nil org-mode)
  (when-let* ((org-uuid (detached-org-uuid-at-point))
               (metadata-table (detached-org-metadata org-uuid)))
    (save-excursion
      (detached-org-goto-src-block org-uuid)
      (forward-line -1)
      (insert (format "\n%s" metadata-table)))))

(defun detached-org-update-babel-result (&optional all)
  "Update the result of the org babel block at point.
With prefix argument ALL, update all babel blocks with detached
process outputs in the buffer."
  (interactive "P" org-mode)
  (save-excursion
    (if all
      ;; Update all babel results in buffer
      (let ((regexp (detached-org--uuid-regexp)))
        (goto-char (point-min))
        (while (re-search-forward regexp nil t)
          (when-let* ((org-uuid (detached-org-uuid-at-point)))
            (detached-org--insert-result org-uuid)
            (goto-char (org-babel-result-end)))))
      ;; Update only at point
      (when-let* ((org-uuid (detached-org-uuid-at-point)))
        (detached-org--insert-result org-uuid)))))

;;;; Support functions

(defun detached-org--metadata-table (metadata)
  "Return the METADATA as an org table."
  (with-temp-buffer
    (insert "| Key | Value |\n")
    (insert "|------+------|\n")
    (dolist (entry metadata)
      (when-let ((name (plist-get entry :key))
                  (value (or (plist-get entry :value) "nil"))
                  (is-displayable (plist-get entry :is-displayable)))
        (insert (format "| %s | %s |\n" name value))))
    (org-mode)
    (org-table-align)
    (buffer-string)))

(defun detached-org--metadata-src-block (org-uuid metadata-key &optional lang)
  "Return metadata for ORG-UUID with METADATA-KEY wrapped in a src block.
The metadata value is wrapped in a #+begin_src/#+end_src block with
language LANG. If LANG is not provided, defaults to \"text\".
Returns nil if metadata is not found."
  (when-let* ((input-id (detached-org-input-id org-uuid))
               (metadata (detached-input-metadata input-id metadata-key))
               (value (detached-metadata-value metadata)))
    (let ((language (or lang "text")))
      (format "#+begin_src %s\n%s\n#+end_src" language value))))

(defun detached-org--insert-result (org-uuid)
  "Insert ORG-UUIDs result in the current buffer."
  (save-excursion
    (when (detached-org-goto-src-block org-uuid)
      (let* ((input (detached-input-uuid-to-input org-uuid))
              (input-id (detached-input-id input))
              (output (detached-input-output input-id))
              (modified-output
                (if (detached-input-terminated-p input-id)
                  output
                  (format "%s\n👷" output)))
              (info (org-babel-get-src-block-info))
              (params (nth 2 info))
              (result-params
                (cdr (assq :result-params params)))
              (default-directory (detached-input-working-directory input-id)))
        (org-babel-insert-result
          modified-output result-params info)))))

(defun detached-org--generate-babel-blocks (process-id session-name level)
  "Generate babel blocks for PROCESS-ID with SESSION-NAME at heading LEVEL.
Returns the generated content as a string."
  (let ((inputs (detached-process-inputs process-id))
         (language (or (alist-get (detached-process-origin process-id)
                         detached-org-origin-lang)
                     (alist-get 'default detached-org-origin-lang)))
         (process-note (detached-process-note process-id)))
    (with-temp-buffer
      (org-mode)

      ;; Insert heading with properties
      (insert (make-string level ?*))
      (if-let* ((note-title (detached-note-title process-note)))
        (insert (format " %s\n" note-title))
        (insert (format " Process ID %d\n" process-id)))
      (insert ":PROPERTIES:\n")

      ;; Insert header-args for the determined language if it exists in detached-org-header-args
      (when-let* ((lang-config (alist-get language detached-org-header-args))
                   (args-plist (copy-sequence lang-config))
                   ;; Override session if provided
                   (args-plist (if session-name
                                 (plist-put args-plist :session session-name)
                                 args-plist))
                   (args-string (detached-org--plist-to-header-args args-plist)))
        (insert (format ":header-args:%s: %s\n" language args-string)))

      (insert ":END:\n\n")

      (when-let* ((note-content (detached-note-content process-note))
                   (not-empty (not (string-empty-p note-content))))
        (insert (format "%s\n\n" note-content)))

      ;; Iterate through inputs
      (dolist (input inputs)
        (let* ((command (plist-get input :command))
                (input-id (plist-get input :id))
                (working-dir (plist-get input :working-directory)))

          ;; Insert source block
          (insert (format "#+begin_src %s :dir %s\n" language (or working-dir "~")))
          (insert (string-trim command))
          (insert "\n#+end_src\n")

          ;; Use org-babel-insert-result to insert the output
          (save-excursion
            (forward-line -1)  ; Move back to the #+end_src line
            (org-babel-insert-result
              (detached-org-uuid input-id)))

          ;; Move to end of buffer for next block
          (goto-char (point-max))
          (insert "\n")))

      ;; Update the content of the blocks
      (detached-org-update-babel-result 'all)

      ;; Return buffer contents as string
      (buffer-string))))

(defun detached-org--uuid-regexp ()
  "Return the regexp for a UUID."
  (rx "detached-process:"
    (group (regexp ".*"))))

(defun detached-org--plist-to-header-args (plist)
  "Convert PLIST to header-args string."
  (mapconcat
    (lambda (pair)
      (let ((key (car pair))
             (value (cadr pair)))
        (format "%s %s"
          (symbol-name key)
          (format "%s" value))))
    (seq-partition plist 2)
    " "))

;;;; Minor modes

(defvar detached-org-mode-map
  (let ((map (make-sparse-keymap)))
    map)
  "Keymap for `detached-org-mode'.")

;;;###autoload
(define-minor-mode detached-org-mode
  "Minor mode for detached in org-mode."
  :lighter " Detached-Org"
  :keymap (let ((map (make-sparse-keymap)))
            map))

(provide 'detached-org)

;;; detached-org.el ends here
