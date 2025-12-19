;;; detached-monitor.el --- The monitor of detached processes -*- lexical-binding: t; -*-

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

;; This packages implements the monitoring of the detached processes.

;;; Code:

;;;; Requirements

;;;; Forward declarations

(declare-function detached-get-processes "detached")

(defvar comint-exec-hook)
(defvar comint-input-ring-file-name)

(defvar detached-auto-monitor-interval)
(defvar detached-dtach-socket-creation-delay)
(defvar detached-debug)

(defvar tramp-histfile-override)

;;;; Variables

;;;;; Private

(defvar detached--monitored-directories nil
  "The file notification handle for monitored detached process directories.")

(defvar detached--auto-monitor-timer nil
  "The idle timer for automatically establishing directory monitors.")

;;;; Functions

;;;; Support functions

(defun detached--monitor-handler (event)
  "Act on EVENT in a detached process directory."
  (when detached-debug (message "`detached' [monitor] entered with event: %s" event))
  (pcase-let* ((`(,_descriptor ,action ,file) event)
                (extension (file-name-extension file))
                (process-directory (file-name-directory file))
                (process-id (detached--file-process-id file)))
    (pcase action
      ;; The watch is `stopped' which happens when the TRAMP connection dies
      ('stopped
        (when detached-debug
          (message "`detached' [monitor] stopped event occured: %s" event))
        (detached--tramp-connection-closed file))

      ;; Process is terminated or deleted
      ('deleted
        (when detached-debug
          (message "`detached' [monitor] deletion event occured: %s" event))
        (pcase extension
          ;; Socket deleted - process is terminated
          ("socket"
            (when detached-debug
              (message "`detached' [monitor] socket deleted for process: %s" process-id))
            (if-let ((process (detached-get-process process-id)))
              (progn
                (when detached-debug
                  (message "`detached' [monitor] process terminated: %s" process-id))
                (detached--terminate-process process))
              (when detached-debug
                (message "`detached' [monitor] process existence in database: %s"
                  (detached-db-process-exist-p process-id)))))

          ;; Detached file deleted - (that is us don't act on it)
          ("detached"
            (when detached-debug (message "`detached' [monitor] process log deleted: %s" process-id)))

          ;; Unknown deletion - sync directory
          (_
            (when detached-debug
              (message "`detached' [monitor] unknown file deleted: %s (extension: %s)" file extension))
            (detached--sync-existing-directory process-directory))))

      ('created
        (pcase extension
          ;; Process is started
          ("detached"
            (when detached-debug
              (message "`detached' [monitor] process running: %s" process-id))
            (detached-db-update-process `(:status "running") process-id))
          ("socket"
            (when detached-debug
              (message "`detached' [monitor] process socket created: %s" process-id)))
          (_
            (when detached-debug
              (message "`detached' [monitor] unknown file created: %s (extension %s)" file extension))))))))

(defun detached--sync-directory (directory)
  "Sync all processes in DIRECTORY with the database."
  (message "`detached' [sync] directory: %s" directory)
  (detached--async-path-exists-p directory
    (lambda (exists)
      (if exists
        (detached--sync-existing-directory directory)
        (detached--sync-missing-directory directory)))))

(defun detached--sync-existing-directory (directory)
  "Sync processes in existing DIRECTORY."
  (when detached-debug
    (message "`detached' [sync] all processes in directory: %s" directory))
  (detached--async-list-files directory
    (lambda (files)
      (seq-do (lambda (process)
                (detached--sync-single-process process files))
        (detached--get-processes-in-process-directory directory)))))

(defun detached--sync-missing-directory (directory)
  "Sync missing DIRECTORY by deleting all its processes."
  (when detached-debug (message "`detached' [sync] missing directory: %s" directory))
  (seq-do (lambda (process)
            (detached-db-delete-process (detached-process-id process)))
    (detached--get-processes-in-process-directory directory)))

(defun detached--tramp-connection-closed (process-directory)
  "The TRAMP connection to PROCESS-DIRECTORY has been closed."
  (setq detached--monitored-directories
    (assoc-delete-all process-directory
      detached--monitored-directories #'string=)))

(defun detached--determine-process-status (process files)
  "Determine the status of PROCESS based on FILES in directory."
  (cond ((member (format "%s.socket" (detached-process-id process)) files)
          'running)
    ((member (format "%s.detached" (detached-process-id process)) files)
      'terminated)
    (t 'deleted)))

(defun detached--sync-single-process (process files)
  "Sync PROCESS with database based on FILES."
  (let ((status (detached--determine-process-status process files)))
    (pcase status
      ('deleted
        (when detached-debug
          (message "`detached' [sync] no files for process: %s" (detached-process-id process)))
        (detached-db-delete-process (detached-process-id process)))
      ('running
        (detached--update-to-running process))
      ('terminated
        (detached--terminate-process process)))))

(defun detached--update-to-running (process)
  "Update PROCESS status to running if not already."
  (unless (string= "running" (detached-process-status process))
    (when detached-debug (message "`detached' [update] to running: %s" (detached-process-id process)))
    (detached-db-update-process `(:status "running")
      (detached-process-id process))))

(defun detached--connect-to-host (host)
  "Try to connect to HOST and return status."
  (let ((tramp-histfile-override t)
         (status nil))
    (condition-case nil
      (progn
        ;; Attempt to establish TRAMP connection
        (find-file-noselect host)
        (setq status 'success))
      (error
        ;; Handle failure gracefully
        (setq status 'failure)))
    status))

(defun detached--try-monitor-directories ()
  "A function that tries to monitor the unmonitored directories."
  (let ((all-directories (detached-get-process-directories))
         (monitored-directories (seq-map #'car detached--monitored-directories)))
    (if (<= (length all-directories) (length monitored-directories))
      (when detached-debug (message "`detached' [monitor] all process directories monitored"))
      (let ((unmonitored-directories (seq-difference all-directories monitored-directories)))
        (when detached-debug
          (message "`detached' [monitor] try to monitor unmonitored directories: %s" unmonitored-directories)
          (seq-do (lambda (directory)
                    (if (string= "localhost" (detached--get-directory-host directory))
                      (detached--monitor-directory directory)
                      (if-let ((is-connected (file-remote-p directory nil 't)))
                        (detached--monitor-directory directory)
                        (when detached-debug
                          (message "`detached' [monitor] no connection to directory: %s" directory)))))
            unmonitored-directories))))))

(defun detached-enable-auto-monitor ()
  "Enable the idle timer for automatically establishing directory monitors.
The timer will call `detached--try-monitor-directories' every
`detached-auto-monitor-interval' seconds while Emacs is idle."
  (if detached--auto-monitor-timer
    (message "Detached auto-monitor is already enabled")
    (setq detached--auto-monitor-timer
      (run-with-idle-timer detached-auto-monitor-interval t
        #'detached--try-monitor-directories))
    (message "Detached auto-monitor enabled (interval: %s seconds)"
      detached-auto-monitor-interval)))

(defun detached-disable-auto-monitor ()
  "Disable the idle timer for automatically establishing directory monitors."
  (if detached--auto-monitor-timer
    (progn
      (cancel-timer detached--auto-monitor-timer)
      (setq detached--auto-monitor-timer nil)
      (message "Detached auto-monitor disabled"))
    (message "Detached auto-monitor is already disabled")))

(defun detached--monitor-host (host)
  "Monitor all known process directories on HOST."
  (when detached-debug (message "`detached' [monitor] host: %s" host))
  (seq-do
    (lambda (process-directory)
      (detached--async-path-exists-p process-directory
        (lambda (exists)
          (when exists
            (detached--monitor-directory process-directory)))))
    (detached--get-host-process-directories host)))

(defun detached--monitor-directory (directory)
  "Monitor the DIRECTORY where a detached processes socket is stored."
  (let ((is-monitored (alist-get directory
                        detached--monitored-directories
                        nil nil #'string=)))
    (if is-monitored
      (when detached-debug
        (message "`detached' [monitor] directory already monitored: %s" directory))
      (when detached-debug
        (message "`detached' [monitor ]start monitor in directory: %s" directory))
      (push
        `(,directory . ,(file-notify-add-watch directory
                          '(change)
                          #'detached--monitor-handler))
        detached--monitored-directories)
      (detached--sync-directory directory)
      (detached--cleanup-sockets))))

(defun detached-maybe-cleanup-socket (process-or-id)
  "Remove PROCESS's dtach socket if it is not possible to connect to."
  (cl-letf* ((detached-process-id (detached-process-id process-or-id))
              (default-directory (detached-process-directory detached-process-id))
              (buffer (get-buffer-create
                        (detached--get-buffer-name detached-process-id 'cleanup))))
    (with-detached-process :process-mode 'attach
      :body (cl-letf* (((getenv "HISTFILE") "")
                        (tramp-histfile-override t)
                        (comint-input-ring-file-name nil)
                        (termination-delay 1.0)
                        (comint-buffer (make-comint-in-buffer
                                         (format "detached-socket-cleanup:%s" detached-process-id)
                                         buffer
                                         "detached"))
                        (comint-exec-hook
                          `(,(lambda ()
                               (when detached-debug
                                 (message "`detached' [cleanup] dispatching buffer kill for process: %s" detached-process-id))
                               (run-with-timer termination-delay nil
                                 (lambda ()
                                   ;; Kill buffer
                                   (with-current-buffer buffer
                                     (let ((kill-buffer-query-functions nil))
                                       (kill-process (get-buffer-process comint-buffer))
                                       (kill-buffer)))))))))
              (set-process-sentinel (get-buffer-process comint-buffer)
                (lambda (_proc event)
                  (when (string-match-p "^exited abnormally.*" event)
                    ;; Delete socket
                    (let ((socket (detached-process-socket detached-process-id :relative-path nil)))
                      (message "Deleting danging socket: %s" socket)
                      (delete-file socket)))))))))

(defun detached--cleanup-sockets ()
  "Delete sockets which are not possible to connect to.

The reason that this function is needed is that some `detached'
processes can leave dangling sockets behind on system reboot, and
therefore incorrectly is considered running unless we test if it is
possible to attach to them or not."
  ;; TODO: Move this to the correct place
  ;; NOTE: Notice that we depend on detached--monitored-directories
  ;; here so we require that to be set before this function is called
  (thread-last (detached-get-processes)
    (seq-filter #'detached-process-running-p)
    ;; Group processes by their process directory
    (seq-group-by #'detached-process-directory)
    ;; Keep groups with connected process directories
    (seq-filter (lambda (process-group)
                  (member (car process-group)
                    (thread-last detached--monitored-directories (seq-map #'car)))))
    ;; Remove group identifier
    (seq-mapcat #'cdr)
    ;; Cleanup sockets if necessary
    (seq-do #'detached-maybe-cleanup-socket)))

(defun detached--get-processes-in-process-directory (process-directory)
  "Return all the processes in PROCESS-DIRECTORY."
  (detached-db-get-running-processes-in-directory process-directory))

(defun detached--get-host-process-directories (host)
  "Return process directories on HOST."
  (thread-last (detached-get-process-directories)
    (seq-filter (lambda (it) (string= (detached--get-directory-host it)
                               host)))))

(defun detached--create-process-validator (process)
  "Create a function to validate PROCESS.

It can take some time for a dtach socket to be created.  Therefore all
processes are created with status initialized.  This function creates a
function to verify that a process was started correctly.  If the
process is missing its deleted from the database."
  (run-with-timer detached-dtach-socket-creation-delay
    nil
    (lambda ()
      (let ((process-id (detached-process-id process)))
        (when detached-debug
          (message "`detached' [validator] running for process: %s" process-id))
        (if (detached-db-process-terminated-p process-id)
          (when detached-debug (message "`detached' [validator] process already terminated"))      
          (detached--async-path-exists-p (detached-process-log process)
            (lambda (log-exists)
              (if-let* ((log-missing-p (not log-exists)))
                (progn
                  (when detached-debug
                    (message "`detached' [validator] deleting process: %s" process-id))
                  (detached-db-delete-process process-id))
                (detached--async-path-exists-p (detached-process-socket process)
                  (lambda (socket-exists)
                    (when detached-debug
                      (message "`detached' [validator] checking if socket exist for process: %s" process-id))
                    (let ((has-socket socket-exists)
                           (is-initialized (detached-db-process-initialized-p process-id)))
                      (if (and has-socket is-initialized)
                        (progn
                          ;; HACK: We don't expect this to happen
                          ;; `file-notify-add-watch' should have caught
                          ;; the .socket creation but for some reason it
                          ;; doesn't sometimes, needs more
                          ;; investigation. This mitigates the issue
                          ;; somewhat.
                          (when detached-debug
                            (message "`detached' [validator] updated the status of the process"))
                          (detached-db-update-process `(:status "running") process-id))
                        (when detached-debug
                          (message "`detached' [validator] didn't update the status of the process: %s"
                            process-id))))))))))))))

(defun detached--get-directory-host (directory)
  "Return the host of the DIRECTORY."
  (or (file-remote-p directory) "localhost"))

(defun detached-get-process-directories ()
  "Return a list of all process directories."
  (detached-db-get-running-process-directories))

(provide 'detached-monitor)

;;; detached-monitor.el ends here
