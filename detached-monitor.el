;;; detached-monitor.el --- The monitor of detached processes -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Free Software Foundation, Inc.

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

;; This packages implements the monitoring of the detached processes.

;;; Code:

;;;; Requirements

(require 'detached-db)
(require 'comint)
(require 'filenotify)
(require 'notifications)

;;;; Forward declarations

(declare-function detached-debug-message "detached")

(defvar detached-monitor-update-interval)
(defvar detached-dtach-socket-creation-delay)

(defvar shell-prompt-pattern)

(defvar tramp-histfile-override)

;;;; Variables

(defcustom detached-monitor-notification-function #'detached-monitor-process-terminated-notification
  "Variable to set which function to use to issue a notification."
  :type 'function
  :group 'detached)

(defcustom detached-monitor-notification-delay 0.2
  "The delay to issue the notification of process termination."
  :type 'float
  :group 'detached)

;;;;; Private

(defvar detached-monitor--directories nil
  "The directories monitored and their file notification handlers.")

(defvar detached-monitor--update-timer nil
  "The idle timer for updating the monitors.")

;;;; Functions

(defun detached-monitor-setup ()
  "Enable an idle timer which triggers monitor update."
  (unless detached-monitor--update-timer
    (detached-monitor--update)
    (setq detached-monitor--update-timer
      (run-with-idle-timer detached-monitor-update-interval t
        #'detached-monitor--update))
    (detached-debug-message 'info "monitor-setup" "monitor update (interval: %s seconds)"
      detached-monitor-update-interval)))

(defun detached-monitor-process (process-id)
  "Monitor the process with the PROCESS-ID."
  ;; Start monitor in process directory
  (let ((directory (detached-process-directory process-id)))
    (unless (file-exists-p directory)
      (make-directory directory t))
    (detached-monitor--start (expand-file-name directory)))

  ;; When the status is initialized trigger validation
  (when (detached-process-initialized-p process-id)
    (detached-monitor--validate-process process-id)))

(defun detached-monitor-cleanup-socket (process-or-id)
  "Delete socket of PROCESS-OR-ID if it is not possible to connect to it.
The reason that this function is needed is that some `detached'
processes can leave a dangling socket behind on system reboot, and
therefore incorrectly is considered running unless we test if it is
possible to attach to them or not."  
  (cl-letf* ((detached-process-id (detached-process-id process-or-id))
              (default-directory (detached-process-directory detached-process-id))
              (buffer (generate-new-buffer
                        (detached--get-buffer-name 'cleanup 'hidden))))
    (with-detached-process :process-mode 'attach
      :body (cl-letf* ((process-id detached-process-id)
                        ((getenv "HISTFILE") "")
                        (tramp-histfile-override t)
                        (comint-input-ring-file-name nil)
                        (termination-delay 1.0)
                        ;; Set comint-exec-hook BEFORE creating the comint buffer
                        (comint-exec-hook
                          `(,(lambda ()
                               (detached-debug-message 'debug "monitor-cleanup"
                                 "dispatching buffer kill for process: %s"
                                 detached-process-id)
                               (run-with-timer termination-delay nil
                                 (lambda ()
                                   (detached-monitor--cleanup-socket-kill-buffer buffer))))))
                        ;; Now create the comint buffer
                        (comint-buffer (make-comint-in-buffer
                                         (format "detached-socket-cleanup:%s" detached-process-id)
                                         buffer
                                         "detached")))
              (set-process-sentinel (get-buffer-process comint-buffer)
                (lambda (_proc event)
                  (detached-debug-message 'debug "monitor-cleanup"
                    "sentinell entered with event %s" event)
                  (when (string-match-p "^exited abnormally.*" event)
                    (detached-debug-message 'debug "monitor-cleanup"
                      "process: %s exited abnormally" process-id)
                    (detached-monitor--cleanup-socket-delete-socket process-id)
                    (detached-monitor--cleanup-socket-kill-buffer buffer))))))))

(defun detached-monitor--cleanup-socket-delete-socket (process-id)
  "Delete the socket for the PROCESS-ID."
  (let ((socket (detached-process-socket process-id :relative-path nil)))
    (detached-debug-message 'debug "monitor-cleanup" "deleting dangling socket: %s" socket)
    (delete-file socket)))

(defun detached-monitor--cleanup-socket-kill-buffer (buffer)
  "Kill the BUFFER and its process."
  (detached-debug-message 'debug "monitor-cleanup" "killing buffer: %s" buffer)
  (with-current-buffer buffer
    ;; Kill process if there is one
    (when-let ((process (get-buffer-process buffer)))
      (kill-process process))
    ;; Kill buffer
    (let ((kill-buffer-query-functions nil))
      (kill-buffer buffer))))

(defun detached-monitor-process-terminated-notification (process-id)
  "Issue a notification when process with PROCESS-ID is terminated.
This function uses the `notifications' library."
  (detached-debug-message 'debug "notfication" "termination of process : %s" process-id)
  (let ((status (if (= 0 (detached-process-exit-code process-id))
                  'success
                  'failure))
         (host (detached-process-host process-id)))
    (notifications-notify
      :title (pcase status
               ('success (format "Detached finished [%s]" host))
               ('failure (format "Detached failed [%s]" host)))
      :body (detached-process-identifier process-id)
      :urgency (pcase status
                 ('success 'normal)
                 ('failure 'critical)))))

;;;; Support functions

(defun detached-monitor--validate-process (process-id)
  "Dispatch a function to validate process with PROCESS-ID.

It can take some time for a dtach socket to be created.  Therefore all
processes are created with status initialized.  This function creates a
function to verify that a process was started correctly.  If the
process is missing its deleted from the database."
  (run-with-timer detached-dtach-socket-creation-delay
    nil
    (lambda ()
      (detached-debug-message 'info "validator" "running for process: %s" process-id)
      (if (not (detached-process-initialized-p process-id))
        (detached-debug-message 'debug "validator" "process already changed from initialized: %s" process-id)
        (detached-async-path-exists-p (detached-process-log process-id)
          (lambda (log-exists)
            (if-let* ((log-missing-p (not log-exists)))
              (progn
                (detached-debug-message 'debug "validator" "deleting process: %s" process-id)
                (detached-delete-process process-id))
              (detached-async-path-exists-p (detached-process-socket process-id)
                (lambda (socket-exists)
                  (detached-debug-message 'debug "validator" "checking if socket exist for process: %s" process-id)
                  (let ((has-socket socket-exists)
                         (is-initialized (detached-process-initialized-p process-id)))
                    (if (and has-socket is-initialized)
                      (progn
                        ;; HACK: We don't expect this to happen
                        ;; `file-notify-add-watch' should have caught
                        ;; the .socket creation but for some reason it
                        ;; doesn't sometimes, needs more
                        ;; investigation. This mitigates the issue
                        ;; somewhat.
                        (detached-debug-message 'debug "validator" "updated the status to running for process: %s" process-id)
                        (detached-input-set
                          :input-id (detached-process-first-input-id process-id)
                          :status "running"))
                      (detached-debug-message 'debug "validator" "didn't update the status for process: %s" process-id))))))))))))

(defun detached-monitor--start (directory)
  "Start to monitor the DIRECTORY."
  (if (detached-monitor--directory-watched-p directory)
    (detached-debug-message 'info "monitor" "directory already monitored: %s" directory)
    (detached-debug-message 'info "monitor" "start monitor in directory: %s" directory)
    (detached-monitor--add-directory-watch directory)
    (detached-monitor--sync-directory directory)
    (thread-last (detached-monitor--get-running-processes-in-directory directory)
      (seq-do #'detached-monitor-cleanup-socket))))

(defun detached-monitor--stop (directory)
  "Stop to monitor DIRECTORY."
  (detached-monitor--stop-directory-watch directory))

(defun detached-monitor--update ()
  "Start/stop monitoring directories with processes."
  (let ((all-directories (detached-monitor--get-running-process-directories))
         (monitored-directories (seq-map #'car detached-monitor--directories)))
    (let* ((unmonitored-directories (seq-difference all-directories monitored-directories))
            (unnecessary-monitors (seq-difference monitored-directories all-directories)))

      ;; Stop monitoring unnecessary directories
      (when unnecessary-monitors
        (detached-debug-message 'info "monitor-update" "unnecessary monitored directories to stop: %s" unnecessary-monitors)
        (seq-do (lambda (directory)
                  (detached-debug-message 'debug "monitor-update" "stopping monitoring of unnecessary directory: %s" directory)
                  (detached-monitor--stop directory))
          unnecessary-monitors))

      ;; Start monitoring unmonitored directories
      (when unmonitored-directories
        (detached-debug-message 'info "monitor-update" "unmonitored directories to start: %s" unmonitored-directories)
        (seq-do (lambda (directory)
                  (if (string= "localhost" (detached-monitor--get-directory-host directory))
                    (detached-monitor--start directory)
                    (if-let ((is-connected (file-remote-p directory nil 't)))
                      (detached-monitor--start directory)
                      (detached-debug-message 'debug "monitor-update" "no connection to directory %s" directory))))
          unmonitored-directories))
      (unless (or unmonitored-directories unnecessary-monitors)
        (detached-debug-message 'info "monitor-update" "nothing to do")))))

(defun detached-monitor--get-running-processes-in-directory (directory)
  "Return all the running processes in DIRECTORY."
  (detached-db-get "SELECT processes.*
                   FROM processes
                   WHERE processes.directory = ?
                   AND EXISTS (
                     SELECT 1 FROM inputs
                     WHERE inputs.process_id = processes.id
                     AND inputs.status = 'running'
                     ORDER BY inputs.id ASC
                     LIMIT 1
                   )"
    `(,directory)))

(defun detached-monitor--get-running-process-directories ()
  "Return all the process directories with running processes."
  (let ((results
          (detached-db-execute "SELECT DISTINCT processes.directory
                   FROM processes
                   WHERE EXISTS (
                     SELECT 1 FROM inputs
                     WHERE inputs.process_id = processes.id
                     AND inputs.status = 'running'
                     ORDER BY inputs.id ASC
                     LIMIT 1
                   )")))
    (when (listp results)
      (flatten-list results))))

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
                      #'detached-monitor--event-handler))
    detached-monitor--directories))

(defun detached-monitor--remove-directory-watch (directory)
  "Remove the watch for DIRECTORY."
  (detached-debug-message 'info "monitor-delete" "remove watch of directory: %s" directory)
  (setq detached-monitor--directories
    (assoc-delete-all directory
      detached-monitor--directories #'string=)))

(defun detached-monitor--stop-directory-watch (directory)
  "Stop the watch for DIRECTORY."
  (if-let ((watch (detached-monitor--get-directory-watch directory)))
    (if (file-notify-valid-p watch)
      (progn
        (detached-debug-message 'info "monitor-stop" "stop monitor directory: %s" directory)
        (file-notify-rm-watch watch))
      (detached-debug-message 'error "monitor-stop" "monitor invalid in directory: %s" directory))
    (detached-debug-message 'error "monitor-stop" "no monitor to stop in directory: %s" directory)))

(defun detached-monitor--directory-watched-p (directory)
  "Return t if DIRECTORY is watched by the monitor."
  (not (null (detached-monitor--get-directory-watch directory))))

(defun detached-monitor--event-handler (event)
  "Act on EVENT in a detached process directory."
  (pcase-let* ((`(,_descriptor ,action ,file) event)
                (extension (file-name-extension file))
                (process-directory (file-name-directory file))
                (process-id (detached--file-process-id file)))
    (pcase action
      ;; The watch is `stopped' which happens when the TRAMP connection dies
      ('stopped
        (detached-debug-message 'info "monitor-handler" "stopped event occured: %s" event)
        (detached-monitor--remove-directory-watch (file-name-as-directory file)))

      ;; Process is terminated or deleted
      ('deleted
        (detached-debug-message 'info "monitor-handler" "deletion event occured: %s" event)
        (pcase extension
          ;; Socket deleted - process is terminated
          ("socket"
            (detached-debug-message 'debug "monitor-handler" "socket deleted for process: %s" process-id)
            (if (detached-process-exist-p process-id)
              (progn
                (detached-debug-message 'debug "monitor-handler" "terminated process: %s" process-id)
                (detached-monitor--process-terminated process-id))
              (detached-debug-message 'error "monitor-handler" "process %s existence in the database: %s"
                process-id (detached-process-exist-p process-id))))

          ;; Detached file deleted - (that is us don't act on it)
          ("detached"
            (detached-debug-message 'debug "monitor-handler" "log deleted for process: %s" process-id))

          ;; Unknown deletion - sync directory
          (_
            (detached-debug-message 'info "monitor-handler" "unknown file deleted: %s (extension: %s)" file extension)
            (detached-monitor--sync-existing-directory process-directory))))

      ('created
        (pcase extension
          ;; Process is started
          ("detached"
            (detached-debug-message 'info "monitor-handler" "log created for process: %s" process-id)
            (unless (detached-process-running-p process-id)
              (detached-input-set
                :input-id (detached-process-first-input-id process-id)
                :status "running")))
          ("socket"
            (detached-debug-message 'info "monitor-handler" "socket created for process: %s" process-id)
            (unless (detached-process-running-p process-id)
              (detached-input-set
                :input-id (detached-process-first-input-id process-id)
                :status "running")))
          (_
            (detached-debug-message 'debug "monitor-handler" "unknown file created: %s (extension %s)" file extension)))))))

(defun detached-monitor--sync-directory (directory)
  "Sync all processes in DIRECTORY with the database."
  (detached-debug-message 'info "sync" "directory: %s" directory)
  (detached-async-path-exists-p directory
    (lambda (exists)
      (if exists
        (detached-monitor--sync-existing-directory directory)
        (detached-monitor--sync-missing-directory directory)))))

(defun detached-monitor--sync-existing-directory (directory)
  "Sync processes in existing DIRECTORY."
  (detached-debug-message 'debug
    "monitor-sync" "sync all running processes in directory: %s" directory)
  (detached-async-list-files directory
    (lambda (files)
      (seq-do (lambda (process)
                (detached-monitor--sync-single-process process files))
        (detached-monitor--get-running-processes-in-directory directory)))))

(defun detached-monitor--sync-missing-directory (directory)
  "Sync missing DIRECTORY by deleting all its processes."
  (detached-debug-message 'error
    "monitor-sync" "deleting all running processes in missing directory: %s" directory)
  (thread-last (detached-monitor--get-running-processes-in-directory directory)
    (seq-map #'detached-process-id)
    (seq-do #'detached-delete-process)))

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
          (detached-debug-message 'error "monitor-sync" "no files for process, delete it: %s" id)
          (detached-delete-process id)))
      ('running
        (detached-monitor--update-to-running process))
      ('terminated
        (detached-monitor--process-terminated process)))))

(defun detached-monitor--update-to-running (process)
  "Update PROCESS status to running if not already."
  (unless (detached-process-running-p process)
    (let ((id (detached-process-id process)))
      (detached-debug-message 'info "monitor-update" "update process to running: %s" id)
      (detached-input-set
        :input-id (detached-process-first-input-id id)
        :status "running"))))

(defun detached-monitor--connect-to-host (host)
  "Try to connect to HOST and return status."
  ;; TODO: Actually use this function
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

(defun detached-monitor--get-directory-host (directory)
  "Return the host of the DIRECTORY."
  (or (file-remote-p directory) "localhost"))

(defun detached-monitor--set-process-exit-code (output process-id)
  "Parse OUTPUT of the PROCESS-ID and set its exit code.

The default value is 0 if no exit code is found in the OUTPUT."
  (detached-debug-message 'info "set" "exit code for process %s" process-id)
  (let* ((regexp (rx "[COMMAND_EXIT_CODE=\"" (group (one-or-more digit)) "\"]"))
          (exit-code
            (with-temp-buffer
              (insert output)
              (goto-char (point-max))
              (forward-line -1)
              (beginning-of-line)
              (if (search-forward-regexp regexp nil t)
                (string-to-number (match-string 1))
                0))))
    (detached-input-set
      :input-id (detached-process-first-input-id process-id)
      :exit-code exit-code)))

(defun detached-monitor--set-process-end-time (process-id)
  "Set the process with PROCESS-ID's end-time and delete the file."
  (detached-async-file-modification-time
    (detached-process-log process-id)
    (lambda (end-time)
      (when end-time
        (detached-debug-message 'info "set" "end-time for process %s" process-id)
        (detached-input-set
          :input-id (detached-process-first-input-id process-id)
          :end-time end-time))
      (detached-async-delete-file
        (detached-process-log process-id)
        (lambda ()
          (detached-debug-message 'debug "set" "deleting log was successful for process %s" process-id))))))

(defun detached-monitor--set-output (output process-id)
  "Set the OUTPUT OF process with the PROCESS-ID."
  (detached-debug-message 'info "set" "output for process %s" process-id)
  (let ((filtered-output (detached--output-hide-script-output output)))
    (detached-add-output
      :output filtered-output
      :process-id process-id))
  (detached-parse-process-output process-id))

(defun detached-monitor--process-terminated (process)
  "PROCESS has been terminated."
  (let ((process-id (detached-process-id process)))
    (if (detached-process-terminated-p process-id)
      (detached-debug-message 'error "terminate" "process already terminated: %s" process-id)

      ;; Update the process
      (detached-input-set
        :input-id (detached-process-first-input-id process-id)
        :status "terminated")
      (detached-monitor--post-process-output process-id)

      ;; Write history
      (detached-monitor--write-comint-history process-id)

      ;; Shutdown tail processes
      (detached-monitor--terminate-tail-process process-id)

      ;; Disable in specific buffers
      (detached--disable-in-buffer process-id))))

(defun detached-monitor--post-process-output (process-id)
  "Post-process the output of the PROCESS-ID."
  (detached-async-get-file-content
    (detached-process-log process-id)
    (lambda (output)
      (if output
        (progn
          (detached-monitor--set-process-end-time process-id)
          (detached-monitor--set-process-exit-code output process-id)
          (detached-monitor--set-output output process-id)
          (funcall detached-monitor-notification-function process-id))
        (detached-debug-message 'warning "process-output" "output file missing for process: %s" process-id)
        (detached-add-output "Missing process output" :process-id process-id)
        (detached-input-set
          :input-id (detached-process-first-input-id process-id)
          :exit-code -1)))))

;;;;; Comint

(defun detached-monitor--write-comint-history (process-id)
  "Write process with PROCESS-ID's `comint' history to file."
  (when-let* ((is-session (detached-process-session-p process-id))
               (process-history (detached-process-commands process-id))
               (process-history-content (format "%s\n" (string-join process-history comint-input-ring-separator)))
               (persistent-history-file (detached-process-persistent-history-file process-id)))
    (detached-debug-message 'debug "write-history" "append history [%s] for process: %s" process-history process-id)
    (detached-async-append-to-file
      process-history-content
      persistent-history-file
      (lambda (success)
        (if (not success)
          (detached-debug-message 'warning "write-history" "failed to write persistent-history for process: %s" process-id)
          (detached-debug-message 'debug "write-history" "delete persistent-history for process: %s" process-id)
          (detached-db-execute "DELETE FROM persistent_history WHERE process_id = ?;" `(,process-id)))))))

(defun detached-monitor--terminate-tail-process (process-id)
  "Terminate any tail buffer of with PROCESS-ID."
  (when-let ((buffer (detached-process-buffer process-id 'tail)))
    (with-current-buffer
      (kill-process (get-buffer-process (current-buffer))))))

(provide 'detached-monitor)

;;; detached-monitor.el ends here
