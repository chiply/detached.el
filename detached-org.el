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
  '((shell . (:results output :session "default" :async t :detached t :detached-context 20)))
  "Alist of language-specific header arguments for detached org babel blocks.
Each entry is (LANGUAGE . PLIST) where PLIST contains the header arguments."
  :type '(alist :key-type symbol
           :value-type plist)
  :group 'detached-org)

(defcustom detached-org-origin-lang
  '((ob-python . python)
     (default . shell))
  "Alist mapping Org Babel source block origins to programming languages for detached execution.
Each element is of the form (ORIGIN . LANGUAGE), where ORIGIN is a symbol representing the
block execution origin, and LANGUAGE is the language symbol used by detached. The 'default key
is a special entry used as a fallback language when no specific mapping is found."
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

(defun detached-org-process-id (org-uuid)
  "Get the PROCESS-ID from the ORG-UUID."
  (pcase-let* ((`(,process-id ,_input-id)
                 (detached-org--parse-uuid org-uuid)))
    process-id))

(defun detached-org-input-id (org-uuid)
  (pcase-let* ((`(,_process-id ,input-id)
                 (detached-org--parse-uuid org-uuid)))
    input-id))

(defun detached-org-output (org-uuid)
  "Return the output for the ORG-UUID."
  (pcase-let* ((`(,_process-id ,input-id)
                 (detached-org--parse-uuid org-uuid)))
    (detached-input-output input-id)))

(defun detached-org-metadata (org-uuid)
  "Return the metadata for the ORG-UUID."
  (pcase-let* ((`(,_process-id ,input-id)
                 (detached-org--parse-uuid org-uuid)))
    (when-let* ((metadata (detached-input-metadatas input-id)))
      (detached-org--metadata-table metadata))))

(defun detached-org-result-p ()
  "Return t if point is on a results block, otherwise nil."
  (when (eq major-mode 'org-mode)
    (let* ((element (org-element-at-point))
            (type (org-element-type element)))
      (memq type '(example-block fixed-width)))))

(defun detached-org-add-output (org-uuid output)
  "Add OUTPUT to the ORG-UUID if it hasn't already been done."
  (pcase-let* ((`(,_process-id ,input-id)
                 (detached-org--parse-uuid org-uuid)))
    (when-let ((input-completed (detached-input-completed-p input-id))
                (no-previous-output (not (detached-input-output input-id))))
      (detached-add-output
        :output output
        :input-id input-id))))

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

(defun detached-org-babel-insert-result (fn &rest args)
  "Limit the output that was generated from FN with ARGS."
  (pcase-let* ((`(,result ,result-params ,info ,hash ,lang ,exec-time) args)
                ;; TODO: Not sure why result is nil, but we can't handle it later in the code
                ;; Should be looked into sometime
                (result (or result ""))
                (header-args (nth 2 info)))
    (if (not (equal "t" (cdr (assq :detached header-args))))
      (apply fn args)
      (let* ((num-lines (cdr (assq :detached-context header-args)))
              (only-detached-uuid-regexp (rx "detached-process:"
                                           (group (regexp ".*?"))
                                           ":"
                                           (group (regexp "[0-9a-fA-F-]+"))
                                           string-end))
              (original-results (detached-org-get-babel-result))
              (modified-result
                (if num-lines
                  ;; TODO: The ansi-color apply shouldn't be here
                  (ansi-color-apply
                    (string-join (last (split-string result "\n" t) num-lines) "\n"))
                  result)))
        (if (string-match only-detached-uuid-regexp result)
          (apply fn args)
          (if-let ((uuid (detached-org-extract-uuid original-results)))
            ;; keep the uuid of the original content
            (progn
              (detached-org-add-output uuid result)
              (setq modified-result
                (format "%s\n%s" uuid modified-result)))
            (setq modified-result result))
          (apply fn `(,modified-result ,result-params ,info ,hash ,lang ,exec-time)))))))

(defun detached-org-setup ()
  "Setup integration with `org'."
  (advice-add 'org-babel-insert-result :around #'detached-org-babel-insert-result)
  (advice-add 'org-babel-remove-result :around #'detached-org-babel-remove-result))

;;;; Commands

(defun detached-org-view-process (process-id &optional session-name)
  "Generate an org-mode buffer with source blocks from PROCESS-ID's inputs/outputs.
Opens a new buffer with a Process ID heading and properties.

With prefix argument, prompt for SESSION-NAME to use in the org babel blocks."
  (interactive (list (if (eq major-mode 'detached-ui-process-mode)
                       (tabulated-list-get-id)
                       (detached-ui-select-process))
                 (when current-prefix-arg
                   (read-string "Session name: "))))
  (let* ((buffer (get-buffer-create
                   (detached--get-buffer-name process-id 'org))))
    (detached-parse-process-output process-id)
    (with-current-buffer buffer
      (erase-buffer)
      (org-mode)
      (insert (detached-org--generate-babel-blocks process-id session-name 1))
      (goto-char (point-min))
      (select-window
        (display-buffer buffer detached-display-buffer-action)))))

(defun detached-org-insert-process (process-id &optional session-name)
  "Insert PROCESS-ID's outputs as org source blocks into current buffer.
Inserts as a subheading at point with PROCESS-ID heading and properties.

With prefix argument, prompt for SESSION-NAME to use in the org babel blocks."
  (interactive (list (if (eq major-mode 'detached-ui-process-mode)
                       (tabulated-list-get-id)
                       (detached-ui-select-process))
                 (when current-prefix-arg
                   (read-string "Session name: ")))
    org-mode)
  (let* ((level (1+ (or (org-current-level) 0))))
    (insert (detached-org--generate-babel-blocks process-id session-name level))))

(defun detached-org-view-result ()
  "View the result at point."
  (interactive nil org-mode)
  (when-let* ((org-uuid (detached-org-uuid-at-point))
               (output (detached-org-output org-uuid))
               (buffer (get-buffer-create (format "*%s*" org-uuid))))
    (with-current-buffer buffer
      (erase-buffer)
      (org-mode)
      (insert output)
      (goto-char (point-min))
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

(defun detached-org-show-process-metadata (process-id)
  "Show the process with PROCESS-ID's metadata."
  (interactive (list
                 (if (eq major-mode 'detached-ui-process-mode)
                   (tabulated-list-get-id)
                   (detached-ui-select-process))))
  (when process-id
    ;; TODO: This does not work anymore
    (let* ((detached--process-config `(:process-mode metadata))
            (detached-process-id process-id)
            (metadata nil)
            ;; (metadata (detached-process-metadata detached-process-id))
            (buffer (get-buffer-create
                      (detached--get-buffer-name detached-process-id 'metadata))))
      (with-current-buffer buffer
        (erase-buffer)
        (insert "| Name | Value |\n")
        (insert "|------+-------|\n")
        (dolist (entry metadata)
          (when-let ((name (plist-get entry :key))
                      (value (plist-get entry :value))
                      (is-displayable (plist-get entry :is-displayable)))
            (insert (format "| %s | %s |\n" name value))))
        (goto-char (point-min))
        (org-mode)
        (org-table-align)
        (detached--enable-in-buffer)
        (select-window
          (display-buffer buffer detached-display-buffer-action))))))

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
    (pcase-let* ((`(,_process-id ,input-id)
                   (detached-org--parse-uuid org-uuid)))
      (when (detached-org-goto-src-block org-uuid)
        (let* ((input (detached-input input-id))
                (output (detached-input-output input-id))
                (info (org-babel-get-src-block-info))
                (params (nth 2 info))
                (result-params
                  (cdr (assq :result-params params)))
                (default-directory (plist-get input :working-directory)))
	      (org-babel-insert-result
            output result-params info))))))

(defun detached-org--get-results (&optional insert info hash)
  "Get results from the current src code block."
  (save-excursion
    (goto-char (org-babel-where-is-src-block-result insert info hash))
    (org-element-property :value (org-element-at-point))))

(defun detached-org--generate-babel-blocks (process-id session-name level)
  "Generate babel blocks for PROCESS-ID with SESSION-NAME at heading LEVEL.
Returns the generated content as a string."
  (let ((inputs
          (if (detached-process-session-p process-id)
            (seq-rest (detached-process-inputs process-id))
            (detached-process-inputs process-id)))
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

      ;; TODO: Debug why this breaks
      ;; (when-let ((note-content (detached-note-content process-note)))
      ;;   (insert "\n\n%s\n\n" note-content))
      
      ;; Iterate through inputs
      (dolist (input inputs)
        (let* ((command (plist-get input :command))
                (input-id (plist-get input :id))
                (working-dir (plist-get input :working-directory)))
          
          ;; Insert source block
          (insert (format "#+begin_src %s :dir %s\n" language (or working-dir "~")))
          (insert command)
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

(defun detached-org--parse-uuid (org-uuid)
  "Get the process-id and input-id from an ORG-UUID."
  (when-let* ((is-a-match (string-match (detached-org--uuid-regexp) org-uuid))
               (input-uuid (match-string 1 org-uuid))
               (process-id (detached-input-uuid-to-process-id input-uuid))
               (input-id (detached-input-uuid-to-input-id input-uuid)))
    `(,process-id ,input-id)))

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

(defun detached-org-output-parser (process-id prompt-regexp)
  "Parse the output of the process with the PROCESS-ID and update its inputs."
  (when-let* ((inputs (seq-rest (detached-db-get-process-input process-id)))
               (process-output (detached-process-output process-id))
               (parsed-results (detached-org--parse-output inputs prompt-regexp)))

    ;; Update each input with its output and prompt (unless it has already been done)
    (dolist (result parsed-results)
      (let ((input-id (plist-get result :input-id))
             (completed (plist-get result :completed))
             (prompt (plist-get result :prompt))
             (output (plist-get result :output)))

        (when-let ((input-completed completed)
                    (no-previous-output (not (detached-db-get-input-output input-id))))

          ;; Add the output for this input
          (detached-add-output
            :output output
            :input-id input-id)

          ;; Update status to completed unless it already is
          (unless (detached-input-completed-p input-id)
            (detached-input-set input-id :completed t))

          ;; Update the input with the extracted prompt
          (detached-input-set input-id :prompt prompt))))))

(defun detached-org--parse-output (inputs prompt-regexp)
  "Parse output and associate with INPUTS in order.
Returns a list of plists with :input-id, :prompt, :incomplete and :output."
  (seq-map
    (lambda (input)
      (detached-org--extract-output
        (detached-org-uuid (detached-input-id input))
        prompt-regexp))
    inputs))

(defun detached-org--extract-output (org-uuid &optional prompt-regexp)
  "Extract the output related to ORG-UUID from the process."
  (when-let* ((process-id (detached-org-process-id org-uuid))
               (input-id (detached-org-input-id org-uuid)))
    (let ((begin nil)
           (end nil)
           (result nil)
           (completed t))
      (with-temp-buffer
        (insert (detached-process-output process-id))
        (goto-char (point-min))
        ;; Find the start of the identifier
        (when (re-search-forward (concat "start_" org-uuid "\n") nil t)
          (setq begin (match-end 0))
          ;; Find the end of the identifier
          (if (re-search-forward (concat ".*" "end_" org-uuid) nil t)
            ;; Extract the text in between
            (progn
              (setq end (match-beginning 0))
              (setq result (buffer-substring begin end)))
            ;; Process terminated and didn't output the end message to the log
            ;; Extract to end of log
            (setq completed nil)
            (setq end (point-max))
            (setq result (buffer-substring begin end)))))
      (when (and result prompt-regexp)
        (setq result
          (org-trim
            (string-join
              (mapcar #'org-trim (org-babel-comint--prompt-filter result prompt-regexp))
              "\n")
            "\n")))
      `(:input-id ,input-id
         :completed ,completed
         :prompt ">" ;; TODO: Add real prompt
         :output ,result))))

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
