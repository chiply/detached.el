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
(declare-function detached-debug-message "detached")

(defvar comint-exec-hook)
(defvar comint-input-ring-file-name)

(defvar detached-auto-monitor-interval)
(defvar detached-dtach-socket-creation-delay)

(defvar tramp-histfile-override)

;;;; Variables

;;;;; Private

(defvar detached-monitor--directories nil
  "The directories monitored and their file notification handlers.")

(defvar detached-monitor--update-timer nil
  "The idle timer for updating the monitors.")

;;;; Functions

(defun detached-monitor-setup ()
  "Enable an idle timer which triggers `detached-monitor-update'."
  (unless detached-monitor--update-timer
    (setq detached-monitor--update-timer
      (run-with-idle-timer detached-auto-monitor-interval t
        #'detached-monitor-update))
    (message "Detached auto-monitor enabled (interval: %s seconds)"
      detached-auto-monitor-interval)))

(defun detached-monitor-update ()
  "Start/stop monitoring directories with processes."
  (let ((all-directories (detached-monitor--get-directories-with-running-processes))
         (monitored-directories (seq-map #'car detached-monitor--directories)))
    (let* ((unmonitored-directories (seq-difference all-directories monitored-directories))
            (unnecessary-monitors (seq-difference monitored-directories all-directories)))

      ;; Stop monitoring unnecessary directories
      (when unnecessary-monitors
        (detached-debug-message "monitor-update" "unnecessary monitored directories to stop: %s" unnecessary-monitors)
        (seq-do (lambda (directory)
                  (detached-debug-message "monitor-update" "stopping monitoring of unnecessary directory: %s" directory)
                  (detached-monitor-stop directory))
          unnecessary-monitors))

      ;; Start monitoring unmonitored directories
      (when unmonitored-directories
        (detached-debug-message "monitor-update" "unmonitored directories to start: %s" unmonitored-directories)
        (seq-do (lambda (directory)
                  (if (string= "localhost" (detached-monitor--get-directory-host directory))
                    (detached-monitor-start directory)
                    (if-let ((is-connected (file-remote-p directory nil 't)))
                      (detached-monitor-start directory)
                      (detached-debug-message "monitor-update" "no connection to directory %s" directory))))
          unmonitored-directories))
      (unless (or unmonitored-directories unnecessary-monitors)
        (detached-debug-message "monitor-update" "nothing to do")))))

(defun detached-monitor-start (directory)
  "Start to monitor the DIRECTORY."
  (if (detached-monitor--directory-watched-p directory)
    (detached-debug-message "monitor" "directory already monitored: %s" directory)
    (detached-debug-message "monitor" "start monitor in directory: %s" directory)
    (detached-monitor--add-directory-watch directory)
    (detached-monitor--sync-directory directory)
    (detached-monitor--cleanup-sockets)))

(defun detached-monitor-stop (directory)
  "Stop to monitor DIRECTORY."
  (detached-monitor--stop-directory-watch directory))

(defun detached-monitor-maybe-cleanup-socket (process-or-id)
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
                               (detached-debug-message "monitor-cleanup" "dispatching buffer kill for process: %s" detached-process-id)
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
                      (detached-debug-message "monitor-cleanup" "deleting dangling socket: %s" socket)
                      (delete-file socket)))))))))

(defun detached-monitor-create-process-validator (process)
  "Create a function to validate PROCESS.

It can take some time for a dtach socket to be created.  Therefore all
processes are created with status initialized.  This function creates a
function to verify that a process was started correctly.  If the
process is missing its deleted from the database."
  (run-with-timer detached-dtach-socket-creation-delay
    nil
    (lambda ()
      (let ((process-id (detached-process-id process)))
        (detached-debug-message "validator" "running for process: %s" process-id)
        (if (not (detached-db-process-initialized-p process-id))
          (detached-debug-message "validator" "process already changed from initialized: %s" process-id)
          (detached--async-path-exists-p (detached-process-log process)
            (lambda (log-exists)
              (if-let* ((log-missing-p (not log-exists)))
                (progn
                  (detached-debug-message "validator" "deleting process: %s" process-id)
                  (detached-db-delete-process process-id))
                (detached--async-path-exists-p (detached-process-socket process)
                  (lambda (socket-exists)
                    (detached-debug-message "validator" "checking if socket exist for process: %s" process-id)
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
                          (detached-debug-message "validator" "updated the status to running for process: %s" process-id)
                          (detached-db-update-process `(:status "running") process-id))
                        (detached-debug-message "validator" "didn't update the status for process: %s" process-id)))))))))))))

;;;; Support functions

(defun detached-monitor--get-directory-watch (directory)
  "Get the watch of DIRECTORY."
  (alist-get directory
    detached-monitor--directories
    nil nil #'string=))

(defun detached-monitor--add-directory-watch (directory)
  "Add watch for DIRECTORY."
  (push
    `(,directory . ,(file-notify-add-watch directory
                      '(change)
                      #'detached-monitor--handler))
    detached-monitor--directories))

(defun detached-monitor--remove-directory-watch (directory)
  "Remove the watch for DIRECTORY."
  (detached-debug-message "[monitor-delete]" "remove watch of directory: %s" directory)
  (setq detached-monitor--directories
    (assoc-delete-all directory
      detached-monitor--directories #'string=)))

(defun detached-monitor--stop-directory-watch (directory)
  "Stop the watch for DIRECTORY."
  (if-let ((watch (detached-monitor--get-directory-watch directory)))
    (if (file-notify-valid-p watch)
      (progn
        (detached-debug-message "[monitor-stop]" "stop monitor directory: %s" directory)
        (file-notify-rm-watch watch))
      (detached-debug-message "[monitor-stop]" "monitor invalid in directory: %s" directory))
    (detached-debug-message "[monitor-stop]" "no monitor to stop in directory: %s" directory)))

(defun detached-monitor--directory-watched-p (directory)
  "Return t if DIRECTORY is watched by the monitor."
  (not (null (detached-monitor--get-directory-watch directory))))

(defun detached-monitor--handler (event)
  "Act on EVENT in a detached process directory."
  (pcase-let* ((`(,_descriptor ,action ,file) event)
                (extension (file-name-extension file))
                (process-directory (file-name-directory file))
                (process-id (detached--file-process-id file)))
    (pcase action
      ;; The watch is `stopped' which happens when the TRAMP connection dies
      ('stopped
        (detached-debug-message "monitor-handler" "stopped event occured: %s" event)
        (detached-monitor--remove-directory-watch (file-name-as-directory file)))

      ;; Process is terminated or deleted
      ('deleted
        (detached-debug-message "monitor-handler" "deletion event occured: %s" event)
        (pcase extension
          ;; Socket deleted - process is terminated
          ("socket"
            (detached-debug-message "monitor-handler" "socket deleted for process: %s" process-id)
            (if-let ((process (detached-get-process process-id)))
              (progn
                (detached-debug-message "monitor-handler" "terminated process: %s" process-id)
                (detached--terminate-process process))
              (detached-debug-message "monitor-handler" "process %s existence in the database: %s"
                process-id (detached-db-process-exist-p process-id))))

          ;; Detached file deleted - (that is us don't act on it)
          ("detached"
            (detached-debug-message "monitor-handler" "log deleted for process: %s" process-id))

          ;; Unknown deletion - sync directory
          (_
            (detached-debug-message "monitor-handler" "unknown file deleted: %s (extension: %s)" file extension)
            (detached-monitor--sync-existing-directory process-directory))))

      ('created
        (pcase extension
          ;; Process is started
          ("detached"
            (detached-debug-message "monitor-handler" "log created for process: %s" process-id)
            (detached-db-update-process `(:status "running") process-id))
          ("socket"
            (detached-debug-message "monitor-handler" "socket created for process: %s" process-id))
          (_
            (detached-debug-message "monitor-handler" "unknown file created: %s (extension %s)" file extension)))))))

(defun detached-monitor--sync-directory (directory)
  "Sync all processes in DIRECTORY with the database."
  (detached-debug-message "sync" "directory: %s" directory)
  (detached--async-path-exists-p directory
    (lambda (exists)
      (if exists
        (detached-monitor--sync-existing-directory directory)
        (detached-monitor--sync-missing-directory directory)))))

(defun detached-monitor--sync-existing-directory (directory)
  "Sync processes in existing DIRECTORY."
  (detached-debug-message "monitor-sync" "all processes in directory: %s" directory)
  (detached--async-list-files directory
    (lambda (files)
      (seq-do (lambda (process)
                (detached-monitor--sync-single-process process files))
        (detached-monitor--get-processes-in-process-directory directory)))))

(defun detached-monitor--sync-missing-directory (directory)
  "Sync missing DIRECTORY by deleting all its processes."
  (detached-debug-message "monitor-sync" "missing directory: %s" directory)
  (seq-do (lambda (process)
            (detached-db-delete-process (detached-process-id process)))
    (detached-monitor--get-processes-in-process-directory directory)))

(defun detached-monitor--determine-process-status (process files)
  "Determine the status of PROCESS based on FILES in directory."
  (cond ((member (file-name-nondirectory (detached-process-socket process)) files)
          'running)
    ((member (file-name-nondirectory (detached-process-log process)) files)
      'terminated)
    (t 'deleted)))

(defun detached-monitor--sync-single-process (process files)
  "Sync PROCESS with database based on FILES."
  (let ((status (detached-monitor--determine-process-status process files)))
    (pcase status
      ('deleted
        (let ((id (detached-process-id process)))
          (detached-debug-message "monitor-sync" "no files for process: %s" id)
          (detached-db-delete-process id)))
      ('running
        (detached-monitor--update-to-running process))
      ('terminated
        (detached--terminate-process process)))))

(defun detached-monitor--update-to-running (process)
  "Update PROCESS status to running if not already."
  (unless (string= "running" (detached-process-status process))
    (let ((id (detached-process-id process)))
      (detached-debug-message "monitor-update" "update process to running: %s" id)
      (detached-db-update-process `(:status "running") id))))

(defun detached-monitor--connect-to-host (host)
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

(defun detached-monitor--host (host)
  "Monitor all known process directories on HOST."
  (detached-debug-message "monitor-host" "host: %s" host)
  (seq-do
    (lambda (process-directory)
      (detached--async-path-exists-p process-directory
        (lambda (exists)
          (when exists
            (detached-monitor-start process-directory)))))
    (detached-monitor--get-host-process-directories host)))

(defun detached-monitor--cleanup-sockets ()
  "Delete sockets which are not possible to connect to.

The reason that this function is needed is that some `detached'
processes can leave dangling sockets behind on system reboot, and
therefore incorrectly is considered running unless we test if it is
possible to attach to them or not."
  ;; TODO: Move this to the correct place
  ;; NOTE: Notice that we depend on detached-monitor--directories
  ;; here so we require that to be set before this function is called
  (thread-last (detached-get-processes)
    (seq-filter #'detached-process-running-p)
    ;; Group processes by their process directory
    (seq-group-by #'detached-process-directory)
    ;; Keep groups with connected process directories
    (seq-filter (lambda (process-group)
                  (member (car process-group)
                    (thread-last detached-monitor--directories (seq-map #'car)))))
    ;; Remove group identifier
    (seq-mapcat #'cdr)
    ;; Cleanup sockets if necessary
    (seq-do #'detached-monitor-maybe-cleanup-socket)))

(defun detached-monitor--get-processes-in-process-directory (process-directory)
  "Return all the processes in PROCESS-DIRECTORY."
  (detached-db-get-running-processes-in-directory process-directory))

(defun detached-monitor--get-host-process-directories (host)
  "Return process directories on HOST."
  (thread-last (detached-monitor--get-directories-with-running-processes)
    (seq-filter (lambda (it) (string= (detached-monitor--get-directory-host it)
                               host)))))

(defun detached-monitor--get-directory-host (directory)
  "Return the host of the DIRECTORY."
  (or (file-remote-p directory) "localhost"))

(defun detached-monitor--get-directories-with-running-processes ()
  "Return a list of all process directories."
  (detached-db-get-running-process-directories))

(provide 'detached-monitor)

;;; detached-monitor.el ends here
