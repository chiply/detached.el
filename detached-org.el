;;; detached-org.el --- Integration with org -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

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

;; This packages implements integration with org.

;;; Code:

;;;; Requirements

;;;; Functions

(defun detached-org-uuid (process-id input-id)
  "Generate an org-uuid for INPUT-ID from PROCESS-ID."
  (let ((input-number (detached-db-get-input-number input-id)))
    (format "detached-process:%s:%s" uuid input-number)))

(defun detached-org-process (org-uuid)
  "Get the process with the ORG-UUID."
  (pcase-let* ((`(,process-uuid ,_input-number)
                 (detached-org--parse-uuid uuid)))
    (detached-db-get-process-by-uuid process-uuid)))

(defun detached-org-input (org-uuid)
  "Get the input with the ORG-UUID."
  (pcase-let* ((`(,_process-uuid ,input-number)
                 (detached-org--parse-uuid uuid)))
    ;; TODO: Map input-number to input-id
    ))

;;;; Commands

;;;; Support functions

(defun detached-org--parse-uuid (org-uuid)
  "Get the process-uuid and input-number from ORG-UUID."
  (when-let* ((regexp (rx "detached-process:" (group (regexp ".*?")) ":" (group (regexp ".*"))))
               (is-a-match (string-match regexp org-uuid))
               (process-uuid (match-string 1 org-uuid))
               (input-number (match-string 2 org-uuid)))
    `(,process-uuid ,input-number)))

(provide 'detached-org)

;;; detached-org.el ends here
