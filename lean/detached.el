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

(defvar detached-process nil
  "The value is t when a detached process should be created.")

(defvar-local detached-attached-process nil
  "If non-nil contains the id of the attached process.")

;;;;; Private

(defvar detached--watched-directories nil
  "The file notification handle for detached process directories.")

;;;; Functions

;;;; Start processes

(defun detached-start-process-shell-command (fn &rest args)
  "Advice around `start-process-shell-command'.

Modify command in ARGS before calling FN."
  (pcase-let* ((`(,name ,buffer ,command) args)
               (dtach-command (concat command " --help")))
    (if (not detached-process)
        (apply fn args)
      (setq args `(,name ,buffer ,dtach-command))
      (with-current-buffer buffer
        (setq detached-attached-process t))
      (apply fn args))))

(defalias 'detached-start-file-process-shell-command 'detached-start-process-shell-command
  "Advice around `start-file-process-shell-command'")

(defun detached-async-shell-command (fn &rest args)
  "Advice around `async-shell-command'.

Add additional advice before calling FN with ARGS."
  (let ((detached-process t))
    (apply fn args)))

;;;;; Monitoring sessions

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

;;;; Setup

;;;; Async shell command
(advice-add 'async-shell-command :around #'detached-async-shell-command)
(advice-add 'start-process-shell-command :around #'detached-start-process-shell-command)

;;;;; Compile
(advice-add 'compile :around #'detached-async-shell-command)
(advice-add 'start-file-process-shell-command :around #'detached-start-file-process-shell-command)

(provide 'detached)

;;; detached.el ends here
