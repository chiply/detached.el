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

(defvar org-babel-sh-prompt)
(declare-function detached-org--parse-uuid "detached-org" (uuid))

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
                          (python-shell-buffer-name (cdr (assq :session params)))
                          (buffer (format "*%s*" python-shell-buffer-name)))
              ;; Update current org file
              (detached-org-update-babel-result 'all)

              ;; Start or setup a python buffer
              (run-python)

              ;; Make sure to have incomplete output coverted and that initialization has been done
              (with-current-buffer buffer
                (setq-local org-babel-python--initialized t)
                (add-hook 'comint-output-filter-functions #'detached-ob--babel-comint-async-filter nil t))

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
                  (shell session)))

              ;; Configure session buffer
              (when-let* ((buffer (detached-process-buffer process-id)))
                (with-current-buffer buffer
                  (add-hook 'comint-output-filter-functions #'detached-ob--babel-comint-async-filter nil t)
                  (setq-local
                    org-babel-comint-prompt-regexp-old comint-prompt-regexp
                    comint-prompt-regexp
                    (concat "^" (regexp-quote org-babel-sh-prompt)
                      " *")))))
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

;;;; Support functions

(defun detached-ob--babel-ended-uuids (output)
  "Return all the ended uuids in OUTPUT."
  (let* ((regexp (rx "end_detached-process:" (group (regexp ".*?")) ":" (regexp ".*")))
          (uuids nil))
    (with-temp-buffer
      (insert output)
      (goto-char (point-min))
      (while (re-search-forward regexp nil t)
        (push (string-remove-prefix "end_" (match-string 0)) uuids)))
    uuids))

(defun detached-ob--babel-incomplete-uuids (uuids)
  "From the list of UUIDS return the ones that has incomplete output."
  (thread-last uuids
    (seq-remove
      (lambda (uuid)
        (when-let* ((process-id (detached-org-process-id uuid))
                     (buffer (detached-process-buffer process-id)))
          (with-current-buffer buffer
            ;; Here we first make sure that
            ;; org-babel-comint-async-filter has
            ;; been setup, otherwise we need to
            ;; handle all ended uuids. If its
            ;; there we only need to bother with
            ;; the ones that have a missing start
            ;; header in the comint buffer
            (when (member 'org-babel-comint-async-filter comint-output-filter-functions)
              (save-excursion
                (goto-char (point-min))
                (search-forward (concat "start_" uuid) nil t))
              uuids)))))))

(defun detached-ob--babel-comint-async-filter (output)
  "Search through OUTPUT and act on ended commands."
  ;; TODO: Re-use code here
  (when-let* ((uuids (detached-ob--babel-ended-uuids output))
               (incomplete-uuids (detached-ob--babel-incomplete-uuids uuids)))
    (seq-do (lambda (uuid)
              (when-let ((parsing-succesful (detached-ob--parse-result uuid))
                          (buffer (detached-org-buffer uuid)))
                (with-current-buffer buffer
                  (save-excursion
                    (when (detached-org-goto-src-block uuid)
                      (detached-org-update-babel-result))))))
      incomplete-uuids)))

(defun detached-ob--parse-result (org-uuid)
  "Return t if parsing of the output of ORG-UUID is successful."
  ;; TODO: Deprecate function
  (if-let ((output (detached-org-output org-uuid)))
    output
    ;; Parsing of process output to get the output for the org-uuid
    (when-let* ((process-id (detached-org-process-id org-uuid))
                 (parsed-result
                   (detached-org--extract-output
                     org-uuid
                     (pcase (detached-process-origin process-id)
                       ('ob-shell (progn (require 'ob-shell) org-babel-sh-prompt))
                       ('ob-python "^>>> ")
                       (_ nil)))))
      (pcase-let* ((`(,_ ,input-id)
                     (detached-org--parse-uuid org-uuid)))
        ;; Only add output to database if completed is true
        (when (plist-get parsed-result :completed)
          (detached-add-output
            :output (plist-get parsed-result :output)
            :input-id input-id))))))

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

;;;;; WIP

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
  (detached-comint-end-fence-parser
    output
    "org_babel_sh_prompt>[^\n]*ob_comint_async[^\n]*end_detached-process:%s"
    "org_babel_sh_prompt>[^\n]*ob_comint_async[^\n]*end_detached-process:\\([^:\n]+:[^:\n]+:[^:\n]+:[^:\n]+\\)"
    inputs))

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
  (when-let ((is-babel org-babel-comint-async-indicator))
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
  (detached-comint-end-fence-parser
    output
    "ob_comint_async[^\n]*end_detached-process:%s"
    "ob_comint_async[^\n]*end_detached-process:\\([^:\n]+:[^:\n]+:[^:\n]+:[^:\n]+\\)"
    inputs))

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
  (when-let ((is-babel org-babel-comint-async-indicator))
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

(provide 'detached-ob)

;;; detached-ob.el ends here
