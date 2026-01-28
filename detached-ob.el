;;; detached-ob.el --- Integration with Org-Babel -*- lexical-binding: t; -*-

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

;; This packages implements integration with org-babel.

;;; Code:

;;;; Requirements

(require 'detached)
(require 'ob-comint)
(require 'ob-core)
(require 'org-macs)
(require 'ob-python)
(require 'ob-shell)

;;;;; Forward declarations

(defvar detached-org-babel-execute:python-enabled)
(defvar detached-org-babel-execute:shell-enabled)

;;;; Functions

(defun detached-ob-setup ()
  "Setup interation with org babel."
  (detached-ob-setup-ob-python)
  (detached-ob-setup-ob-sh))

(defun detached-ob-setup-ob-python ()
  "Setup integration with `ob-python'."
  (eval-when-compile
    (define-detached-function org-babel-execute:python
      :origin 'ob-python
      :log-type 'terminal
      :process-type 'session
      :dtach-type 'command
      :name (format "ob python file: %s, session: %s"
              (file-name-base (or (buffer-file-name) (buffer-name)))
              (pcase-let* ((`(,_body ,params) adviced-args))
                (cdr (assq :session params))))
      :command-transformer #'detached-command-list-transformer
      :condition (pcase-let* ((`(,_body ,params) adviced-args))
                   (equal "t" (cdr (assq :detached params)))))

    (define-detached-attach-function ob-python
      :body (pcase-let* ((info (org-babel-get-src-block-info))
                          (`(,_lang ,_body ,params) info)
                          (python-shell-buffer-name (cdr (assq :session params))))
              ;; Update current org file
              (detached-org-update-babel-result 'all)

              ;; Start or setup a python buffer
              (run-python)

              ;; Initialize python session
              (org-babel-python-initiate-session python-shell-buffer-name))))

  ;; Functions
  (add-to-list 'detached-output-parser-functions
    '(ob-python . detached-ob-python-output-parser))
  (add-to-list 'detached-input-output-parser-functions
    '(ob-python .  detached-ob-python-extract-fenced-output))

  ;; Hooks
  (add-hook 'inferior-python-mode-hook #'detached-ob-python-configure-buffer)

  ;; Advices
  (advice-add 'org-babel-python-async-evaluate-session :around #'detached-ob--id-uuid))

(defun detached-ob-setup-ob-sh ()
  "Setup integration with `org-babel'."

  (eval-when-compile
    (define-detached-function org-babel-execute:shell
      :origin 'ob-shell
      :log-type 'text
      :process-type 'session
      :dtach-type 'session
      :name (format "ob shell file: %s, session: %s"
              (file-name-base (or (buffer-file-name) (buffer-name)))
              (pcase-let* ((`(,_body ,params) adviced-args))
                (cdr (assq :session params))))
      :command-transformer #'detached-command-list-transformer
      :condition (pcase-let* ((`(,_body ,params) adviced-args))
                   (equal "t" (cdr (assq :detached params)))))

    (define-detached-attach-function ob-shell
      :body (pcase-let* ((info (org-babel-get-src-block-info))
                          (`(,_lang ,_body ,params) info)
                          (session (cdr (assq :session params))))
              ;; Update current org file
              (detached-org-update-babel-result 'all)

              ;; Launch a new session
              (when (and (not (string= session "none"))
                      (not (org-babel-comint-buffer-livep session)))
                (save-window-excursion
                  (shell session))))
      :overrides (((symbol-function #'org-babel-comint-wait-for-output) #'ignore))))

  ;; Functions
  (add-to-list 'detached-output-parser-functions
    '(ob-shell . detached-ob-shell-output-parser))
  (add-to-list 'detached-input-output-parser-functions
    '(ob-shell .  detached-ob-shell-extract-fenced-output))

  ;; Hooks
  (add-hook 'shell-mode-hook #'detached-ob-shell-configure-buffer)

  ;; Advices
  (advice-add 'org-babel-sh-evaluate :around #'detached-ob--id-uuid))

;;;;; Shell

(defun detached-ob-shell-start-fence-parser (output &optional inputs)
  "Parse start fence from OUTPUT.
If INPUTS is provided, parse sequentially for each detached-input object.
Otherwise, find all occurrences matching the generic pattern."
  (detached-comint-start-fence-parser
    output
    "org_babel_sh_prompt>[^\n]*ob_comint_async[^\n]*start_detached-process:%s"
    "org_babel_sh_prompt>[^\n]*ob_comint_async[^\n]*start_detached-process:\\([^:\n]+:[^:\n]+:[^:\n]+:[^:\n]+\\)"
    inputs))

(defun detached-ob-shell-end-fence-parser (output &optional inputs)
  "Parse end fence from OUTPUT.
If INPUTS is provided, parse sequentially for each detached-input object.
Otherwise, find all occurrences matching the generic pattern."
  (let ((results
          (detached-comint-end-fence-parser
            output
            "org_babel_sh_prompt>[^\n]*ob_comint_async[^\n]*end_detached-process:%s"
            "org_babel_sh_prompt>[^\n]*ob_comint_async[^\n]*end_detached-process:\\([^:\n]+:[^:\n]+:[^:\n]+:[^:\n]+\\)"
            inputs)))

    ;; Process results to handle incomplete outputs
    (detached-ob--handle-incomplete-results
      results
      #'detached-ob-shell-start-fence-parser
      #'detached-ob-shell-extract-fenced-output)

    results))

(defun detached-ob-shell-extract-fenced-output (output inputs)
  "TBD"
  (let* ((ob-shell-prompt "^org_babel_sh_prompt>  *")
          (prompt-re (concat "\\(?:" ob-shell-prompt "\\)?"))
          (results
            (detached-comint-extract-fenced-output
              output
              inputs
              "org_babel_sh_prompt>[^\n]*ob_comint_async[^\n]*start_detached-process:%s"
              "org_babel_sh_prompt>[^\n]*ob_comint_async[^\n]*end_detached-process:%s")))
    ;; Additional parsing
    (seq-map
      (lambda (result)
        (let ((cleaned-output (replace-regexp-in-string
                                prompt-re
                                ""
                                (plist-get result :output))))
          (plist-put (copy-sequence result) :output cleaned-output)))
      results)))

(defun detached-ob-shell-output-parser (process-id)
  "Parse the output of the process with PROCESS-ID."
  (detached-comint-output-parser process-id
    #'detached-ob-shell-start-fence-parser
    #'detached-ob-shell-end-fence-parser
    #'detached-ob-shell-extract-fenced-output))

(defun detached-ob-shell-preoutput-filter (output)
  "Filter to extract data from OUTPUT and also modify it."
  (when (eq 'ob-shell (detached-process-origin (detached-buffer-process-id)))
    (detached-detect-running-inputs output #'detached-ob-shell-start-fence-parser)
    (detached-detect-terminated-inputs output #'detached-ob-shell-end-fence-parser))
  output)

(defun detached-ob-shell-configure-buffer ()
  "Function to configure the buffer with `inferior-python-mode'."
  (when-let* ((process-id detached-process-id)
               (valid-process (detached-valid-process-p process-id))
               (is-session (detached-process-session-p process-id)))
    (add-hook 'comint-preoutput-filter-functions #'detached-ob-shell-preoutput-filter t t))
  (detached--enable-in-buffer))

;;;;; Python

(defun detached-ob-python-start-fence-parser (output &optional inputs)
  "Parse start fence from OUTPUT.
If INPUTS is provided, parse sequentially for each detached-input object.
Otherwise, find all occurrences matching the generic pattern."
  (detached-comint-start-fence-parser
    output
    "ob_comint_async[^\n]*start_detached-process:%s"
    "ob_comint_async[^\n]*start_detached-process:\\([^:\n]+:[^:\n]+:[^:\n]+:[^:\n]+\\)"
    inputs))

(defun detached-ob-python-end-fence-parser (output &optional inputs)
  "Parse end fence from OUTPUT.
If INPUTS is provided, parse sequentially for each detached-input object.
Otherwise, find all occurrences matching the generic pattern."
  (let ((results
          (detached-comint-end-fence-parser
            output
            "ob_comint_async[^\n]*end_detached-process:%s"
            "ob_comint_async[^\n]*end_detached-process:\\([^:\n]+:[^:\n]+:[^:\n]+:[^:\n]+\\)"
            inputs)))

    ;; Process results to handle incomplete outputs
    (detached-ob--handle-incomplete-results
      results
      #'detached-ob-python-start-fence-parser
      #'detached-ob-python-extract-fenced-output)

    results))

(defun detached-ob-python-extract-fenced-output (output inputs)
  "TBD"
  (detached-comint-extract-fenced-output
    output
    inputs
    "ob_comint_async[^\n]*start_detached-process:%s\n"
    "ob_comint_async[^\n]*end_detached-process:%s"))

(defun detached-ob-python-output-parser (process-id)
  "Parse the output of the process with PROCESS-ID."
  (detached-comint-output-parser process-id
    #'detached-ob-python-start-fence-parser
    #'detached-ob-python-end-fence-parser
    #'detached-ob-python-extract-fenced-output))

(defun detached-ob-python-preoutput-filter (output)
  "Filter to extract data from OUTPUT and also modify it."
  (when-let* ((process-id (detached-buffer-process-id))
               (is-ob-python (eq 'ob-python (detached-process-origin process-id))))
    (detached-detect-running-inputs output #'detached-ob-python-start-fence-parser)
    (detached-detect-terminated-inputs output #'detached-ob-python-end-fence-parser))
  output)

(defun detached-ob-python-configure-buffer ()
  "Function to configure the buffer with `inferior-python-mode'."
  (when-let* ((process-id detached-process-id)
               (valid-process (detached-valid-process-p process-id))
               (is-session (detached-process-session-p process-id)))
    (add-hook 'comint-preoutput-filter-functions #'detached-ob-python-preoutput-filter t t))
  (detached--enable-in-buffer))

;;;; Support functions

(defun detached-ob--id-uuid (fn &rest args)
  "Advice to alter the uuid to use before calling FN with ARGS."
  (pcase-let* ((`(,session ,body ,_params ,_stdin ,_cdmline) args))
    (if-let ((process-id
               (and session
                 (with-current-buffer session
                   (detached-buffer-process-id))))
              (working-directory
                (and session
                  (with-current-buffer session
                    default-directory))))
      (cl-letf* ((input-id
                   (detached-add-input
                     :command body
                     :process-id process-id
                     :working-directory working-directory))
                  (_ (with-current-buffer session
                       (detached-collect-metadata input-id)))
                  ((symbol-function #'org-id-uuid)
                    (lambda () (detached-org-uuid input-id))))
        (apply fn args))
      (apply fn args))))

(defun detached-ob--handle-incomplete-results (results start-fence-parser-fn
                                                input-output-parser-fn)
  "Handle incomplete RESULTS by checking if start fence exists in buffer.
START-FENCE-PARSER is a function to check for the start fence.
OUTPUT-EXTRACTOR is a function to extract the fenced output.
For each result, if start fence is not found in the buffer, extract output
and update org buffer."
  (seq-do
    (lambda (result)
      (detached-debug-message 'debug "ob-incomplete-output" "investigate result: %s" result)
      (when-let* ((input-uuid (plist-get result :uuid))
                   (input (detached-input-uuid-to-input input-uuid))
                   (process (detached-input-uuid-to-process input-uuid))
                   (buffer (detached-process-buffer process 'attach)))
        (with-current-buffer buffer
          (detached-debug-message 'debug "ob-incomplete-output" "investigate input: %s" input-uuid)
          ;; Check if start fence exists in buffer
          (let ((buffer-output (buffer-substring-no-properties (point-min) (point-max))))
            (unless (funcall start-fence-parser-fn buffer-output (list result))
              (detached-debug-message 'debug "ob-incomplete-output" "start fence not found for input: %s" input-uuid)
              ;; Start fence not found - handle output ourselves by accessing full process output
              (when-let* ((extracted-outputs
                            (funcall input-output-parser-fn (detached-process-output process) (list input)))
                           (extracted-output (car extracted-outputs))
                           (org-buffer (detached-org-buffer input-uuid)))
                (detached-debug-message 'debug "ob-incomplete-output" "org buffer updated by detached for: %s" input-uuid)
                ;; Update org buffer
                (with-current-buffer org-buffer
                  (save-excursion
                    (when (detached-org-goto-src-block input-uuid)
                      (detached-org-update-babel-result))))))))))
    results))

(provide 'detached-ob)

;;; detached-ob.el ends here
