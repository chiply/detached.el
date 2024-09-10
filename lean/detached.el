;;; detached --- A package which implements support for detached processes -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'filenotify)

;;;; Variables

(defcustom detached-process-directory (expand-file-name "detached" temporary-file-directory)
  "The directory where detached processes are stored."
  :type 'directory
  :group 'detached)

(defvar detached--watched-directories nil
  "The file notification handle for detached process directories.")

;;;; Functions

(defun detached-watch-directory (directory)
  "Watch the DIRECTORY where a detached processes socket is stored."
  (let ((is-watched (alist-get directory
                               detached--watched-directories
                               nil nil #'string=)))
    (unless is-watched
      (push
       `(,directory . ,(file-notify-add-watch directory
                                              '(change)
                                              #'detached--watch-handler))
       detached--watched-directories))))

;;;; Support functions

(defun detached--watch-handler (event)
  "Act on EVENT in a detached process directory."
  (pcase-let* ((`(,_ ,action ,file) event))
    (when (and (eq action 'deleted)
               (string= "socket" (file-name-extension file)))
      (message "Process is deleted"))

    (when (eq action 'created)
      ;; TODO: In order to work properly we should monitor for the
      ;; existence of a .log file, that indicates that the session was
      ;; correctly launched
      (message "Process is created"))))

(provide 'detached)

;;; detached.el ends here
