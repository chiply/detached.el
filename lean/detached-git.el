;;; detached-git.el --- Detached functions interacting with git -*- lexical-binding: t -*-

;; Copyright (C) 2025  Free Software Foundation, Inc.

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

;;; Code:

;;;; Requirements

(require 'detached)
(require 'files)
(require 'vc)
(require 'vc-git)

;;;; Functions

(defun detached-git-commit ()
  "Return the git commit."
  (let ((detached--process-config nil))
    (when-let* ((is-git-directory (vc-git-root default-directory)))
      (with-temp-buffer
        (vc-git-command (current-buffer) 0 nil "rev-parse" "HEAD")
        (string-trim (buffer-string))))))

(defun detached-git-diff ()
  "Return the git diff."
  (let ((detached--process-config nil))
    (when-let* ((is-git-directory (vc-git-root default-directory))
                (diff (with-temp-buffer
                        (vc-git-command (current-buffer) 0 nil "diff")
                        (buffer-string))))
      (unless (string-empty-p diff)
        diff))))

;;;; Commands

(defun detached-git-view-unstaged-changes (process)
  "Open a buffer with the unstaged changes of PROCESS."
  (interactive (list (detached-select-process #'detached-git-metadata-p)))
  (when process
    (let ((detached-process-id (detached-process-id process))
          (buffer (get-buffer-create (format "*detached-git-unstaged-changes:%s" (detached-process-id process))))
          (diff (alist-get "git-diff" (plist-get process :metadata) nil nil #'string=)))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert diff)
          (diff-mode)
          (read-only-mode)
          (detached--enable-in-buffer)
          (display-buffer (current-buffer) detached-display-buffer-action))))))

(defun detached-git-view-log (process)
  "View the git log of PROCESS."
  (interactive (list (detached-select-process #'detached-git-metadata-p)))
  (when-let* ((detached-process-id (detached-process-id process))
              (commit (detached-process-get-metadata-value process "git-commit"))
              (default-directory (detached-process-working-directory process)))
    (vc-print-log-internal 'Git `(,default-directory) commit t)
    (detached--enable-in-buffer)))

(defun detached-git-restore-state (process)
  "Restore the git state of PROCESS."
  (interactive (list (detached-select-process #'detached-git-metadata-p)))
  (when-let* ((default-directory (detached-process-working-directory process)))
    (if (detached-git-diff)
        (message "There are uncommitted changes, cannot restore git state.")
      (detached-git--checkout-commit process)
      (detached-git--apply-diff process))))

(defun detached-git-switch-to-log ()
  "Switch to git log of process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
            (process-id (plist-get detached-buffer-process :id))
            (process (detached-get-process process-id)))
      (detached-git-view-log process)
    (message "No detached process in current context")))

(defun detached-git-switch-to-unstaged ()
  "Switch to unstaged changes of process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
            (process-id (plist-get detached-buffer-process :id))
            (process (detached-get-process process-id)))
      (detached-git-view-unstaged-changes process)
    (message "No detached process in current context")))

;;;; Support functions

(defun detached-git-metadata-p (candidate)
  "Return t if CANDIDATE has git metadata."
  (when-let* ((process (cdr candidate))
              (commit (detached-process-get-metadata-value process "git-commit"))
              (diff (detached-process-get-metadata-value process "git-diff")))
    (and (stringp commit)
         (stringp diff))))

(defun detached-git--apply-diff (process)
  "Apply a git patch from a detached PROCESS."
  (let ((diff (detached-process-get-metadata-value process "git-diff"))
        (patch-file (make-temp-file "git-patch-" nil ".patch")))
    (with-temp-file patch-file
      (insert diff))
    (vc-git-command nil 0 nil "apply" patch-file)
    (delete-file patch-file)))

(defun detached-git--checkout-commit (process)
  "Checkout the commit of a detached PROCESS."
  (let ((commit (detached-process-get-metadata-value process "git-commit")))
    (vc-git-command nil 0 nil "checkout" commit)))

(provide 'detached-git)

;;; detached-git.el ends here
