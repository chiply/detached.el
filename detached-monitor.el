;;; detached-monitor.el --- The monitor of detached processes -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Free Software Foundation, Inc.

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
      (run-with-idle-timer detached-monitor-update-interval t
        #'detached-monitor-update))
    (detached-debug-message 'info "monitor-setup" "monitor update (interval: %s seconds)"
      detached-monitor-update-interval)))

(defun detached-monitor-update ()
  "Start/stop monitoring directories with processes."
  (let ((all-directories (detached-db-get-running-process-directories))
         (monitored-directories (seq-map #'car detached-monitor--directories)))
    (let* ((unmonitored-directories (seq-difference all-directories monitored-directories))
            (unnecessary-monitors (seq-difference monitored-directories all-directories)))

      ;; Stop monitoring unnecessary directories
      (when unnecessary-monitors
        (detached-debug-message 'info "monitor-update" "unnecessary monitored directories to stop: %s" unnecessary-monitors)
        (seq-do (lambda (directory)
                  (detached-debug-message 'debug "monitor-update" "stopping monitoring of unnecessary directory: %s" directory)
                  (detached-monitor-stop directory))
          unnecessary-monitors))

      ;; Start monitoring unmonitored directories
      (when unmonitored-directories
        (detached-debug-message 'info "monitor-update" "unmonitored directories to start: %s" unmonitored-directories)
        (seq-do (lambda (directory)
                  (if (string= "localhost" (detached-monitor--get-directory-host directory))
                    (detached-monitor-start directory)
                    (if-let ((is-connected (file-remote-p directory nil 't)))
                      (detached-monitor-start directory)
                      (detached-debug-message 'debug "monitor-update" "no connection to directory %s" directory))))
          unmonitored-directories))
      (unless (or unmonitored-directories unnecessary-monitors)
        (detached-debug-message 'info "monitor-update" "nothing to do")))))

(defun detached-monitor-start (directory)
  "Start to monitor the DIRECTORY."
  (if (detached-monitor--directory-watched-p directory)
    (detached-debug-message 'info "monitor" "directory already monitored: %s" directory)
    (detached-debug-message 'info "monitor" "start monitor in directory: %s" directory)
    (detached-monitor--add-directory-watch directory)
    (detached-monitor--sync-directory directory)
    (thread-last (detached-db-get-running-processes-in-directory directory)
      (seq-do #'detached-monitor-cleanup-socket))))

(defun detached-monitor-stop (directory)
  "Stop to monitor DIRECTORY."
  (detached-monitor--stop-directory-watch directory))

(defun detached-monitor-cleanup-socket (process-or-id)
  "Delete socket of PROCESS-OR-ID if it is not possible to connect to it.
The reason that this function is needed is that some `detached'
processes can leave a dangling socket behind on system reboot, and
therefore incorrectly is considered running unless we test if it is
possible to attach to them or not."  
  (cl-letf* ((detached-process-id (detached-process-id process-or-id))
              (default-directory (detached-process-directory detached-process-id))
              (buffer (get-buffer-create
                        (detached--get-buffer-name detached-process-id 'cleanup))))
    (with-detached-process :process-mode 'attach
      :body (cl-letf* (((getenv "HISTFILE") "")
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
                                   (detached-debug-message 'debug "monitor-cleanup"
                                     "killing buffer: %s" buffer)
                                   (with-current-buffer buffer
                                     ;; Kill process if there is one
                                     (when-let ((process (get-buffer-process buffer)))
                                       (kill-process process))
                                     ;; Kill buffer
                                     (let ((kill-buffer-query-functions nil))
                                       (kill-buffer))))))))
                        ;; Now create the comint buffer
                        (comint-buffer (make-comint-in-buffer
                                         (format "detached-socket-cleanup:%s" detached-process-id)
                                         buffer
                                         "detached")))
              (set-process-sentinel (get-buffer-process comint-buffer)
                (lambda (_proc event)
                  (when (string-match-p "^exited abnormally.*" event)
                    ;; Delete socket
                    (let ((socket (detached-process-socket (detached-process-id process-or-id) :relative-path nil)))
                      (detached-debug-message 'debug "monitor-cleanup"
                        "deleting dangling socket: %s" socket)
                      (delete-file socket)))))))))

(defun detached-monitor-validate-process (process)
  "Dispatch a function to validate PROCESS.

It can take some time for a dtach socket to be created.  Therefore all
processes are created with status initialized.  This function creates a
function to verify that a process was started correctly.  If the
process is missing its deleted from the database."
  (run-with-timer detached-dtach-socket-creation-delay
    nil
    (lambda ()
      (let ((process-id (detached-process-id process)))
        (detached-debug-message 'info "validator" "running for process: %s" process-id)
        (if (not (detached-db-process-initialized-p process-id))
          (detached-debug-message 'debug "validator" "process already changed from initialized: %s" process-id)
          (detached-monitor--async-path-exists-p (detached-process-log process)
            (lambda (log-exists)
              (if-let* ((log-missing-p (not log-exists)))
                (progn
                  (detached-debug-message 'debug "validator" "deleting process: %s" process-id)
                  (detached-db-delete-process process-id))
                (detached-monitor--async-path-exists-p (detached-process-socket process)
                  (lambda (socket-exists)
                    (detached-debug-message 'debug "validator" "checking if socket exist for process: %s" process-id)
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
                          (detached-debug-message 'debug "validator" "updated the status to running for process: %s" process-id)
                          (detached-db-update-process `(:status "running") process-id))
                        (detached-debug-message 'debug "validator" "didn't update the status for process: %s" process-id)))))))))))))

(defun detached-monitor-process-terminated-notification (process)
  "Issue a notification when PROCESS is terminated.
This function uses the `notifications' library."
  (let ((status (if (= 0 (detached-process-exit-code process))
                  'success
                  'failure))
         (host (detached-process-host process)))
    (notifications-notify
      :title (pcase status
               ('success (format "Detached finished [%s]" host))
               ('failure (format "Detached failed [%s]" host)))
      :body (detached-process-identifier process)
      :urgency (pcase status
                 ('success 'normal)
                 ('failure 'critical)))))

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
            (if-let ((process (detached-get-process process-id)))
              (progn
                (detached-debug-message 'debug "monitor-handler" "terminated process: %s" process-id)
                (detached-monitor--process-terminated process))
              (detached-debug-message 'error "monitor-handler" "process %s existence in the database: %s"
                process-id (detached-db-process-exist-p process-id))))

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
              (detached-db-update-process `(:status "running") process-id)))
          ("socket"
            (detached-debug-message 'info "monitor-handler" "socket created for process: %s" process-id)
            (unless (detached-process-running-p process-id)
              (detached-db-update-process `(:status "running") process-id)))
          (_
            (detached-debug-message 'debug "monitor-handler" "unknown file created: %s (extension %s)" file extension)))))))

(defun detached-monitor--sync-directory (directory)
  "Sync all processes in DIRECTORY with the database."
  (detached-debug-message 'info "sync" "directory: %s" directory)
  (detached-monitor--async-path-exists-p directory
    (lambda (exists)
      (if exists
        (detached-monitor--sync-existing-directory directory)
        (detached-monitor--sync-missing-directory directory)))))

(defun detached-monitor--sync-existing-directory (directory)
  "Sync processes in existing DIRECTORY."
  (detached-debug-message 'debug
    "monitor-sync" "sync all running processes in directory: %s" directory)
  (detached-monitor--async-list-files directory
    (lambda (files)
      (seq-do (lambda (process)
                (detached-monitor--sync-single-process process files))
        (detached-db-get-running-processes-in-directory directory)))))

(defun detached-monitor--sync-missing-directory (directory)
  "Sync missing DIRECTORY by deleting all its processes."
  (detached-debug-message 'error
    "monitor-sync" "deleting all running processes in missing directory: %s" directory)
  (thread-last (detached-db-get-running-processes-in-directory directory)
    (seq-map #'detached-process-id)
    (seq-do #'detached-db-delete-process)))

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
          (detached-db-delete-process id)))
      ('running
        (detached-monitor--update-to-running process))
      ('terminated
        (detached-monitor--process-terminated process)))))

(defun detached-monitor--update-to-running (process)
  "Update PROCESS status to running if not already."
  (unless (string= "running" (detached-process-status process))
    (let ((id (detached-process-id process)))
      (detached-debug-message 'info "monitor-update" "update process to running: %s" id)
      (detached-db-update-process `(:status "running") id))))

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


(defun detached-monitor--set-process-exit-code (process)
  "Parse PROCESS log and set its exit code.

The default value is 0 if no exit code is found in the log."
  (let ((id (detached-process-id process)))
    (detached-debug-message 'info "set" "exit code for process %s" id)
    (if (string= "text" (detached-process-log-type process))
      (detached-db-update-process `(:exit-code 0) id)
      (detached-monitor--async-get-file-content
        (detached-process-log process)
        (lambda (content)
          (let* ((regexp (rx "[COMMAND_EXIT_CODE=\"" (group (one-or-more digit)) "\"]"))
                  (exit-code
                    (with-temp-buffer
                      (insert content)
                      (goto-char (point-max))
                      (forward-line -1)
                      (beginning-of-line)
                      (if (search-forward-regexp regexp nil t)
                        (string-to-number (match-string 1))
                        0))))
            (detached-db-update-process `(:exit-code ,exit-code) id)))))))

(defun detached-monitor--set-process-end-time (process)
  "Set the PROCESS end-time."
  (let ((id (detached-process-id process)))
    (detached-monitor--async-file-modification-time
      (detached-process-log process)
      (lambda (end-time)
        (detached-debug-message 'info "set" "end-time for process %s" id)  
        (detached-db-update-process `(:end-time ,end-time) id)))))

(defun detached-monitor--set-process-output (process)
  "Set the output of PROCESS."
  (let ((id (detached-process-id process)))
    (detached-debug-message 'info "set" "output for process %s" id)
    (detached-monitor--async-get-file-content
      (detached-process-log process)
      (lambda (content)
        (detached-db-add-process-output `(:content ,content) id)
        ;; When the output is in the database we can delete the log
        (detached-monitor--async-delete-file
          (detached-process-log process)
          (lambda ()
            (detached-debug-message 'debug "set" "deleting log was successful for process %s" id)))))))

(defun detached-monitor--process-terminated (process)
  "PROCESS has been terminated."
  (if (detached-db-process-terminated-p (detached-process-id process))
    (detached-debug-message 'error "terminate" "process already terminated: %s"
      (detached-process-id process))

    ;; Update the process
    (detached-db-update-process `(:status "terminated") (detached-process-id process))
    (detached-monitor--set-process-exit-code process)
    (detached-monitor--set-process-end-time process)
    (detached-monitor--set-process-output process)

    ;; Write history
    (detached-monitor--write-comint-history process)
    (detached-monitor--comint-update-process-inputs (detached-process-id process))

    ;; Shutdown tail processes
    (detached-monitor--terminate-tail-process process)

    ;; Disable in specific buffers
    (detached--disable-in-buffer process)

    ;; Notification
    (funcall detached-monitor-notification-function process)))

;;;;; Comint

(defun detached-monitor--comint-update-process-inputs (process-id)
  "Parse the output of the process with PROCESS-ID and update its inputs."
  (when-let* ((process (detached-db-get-process process-id))
               (inputs (detached-db-get-process-input process-id))
               (process-output (detached-process-output process))
               (parsed-results (detached-monitor--comint-parse-output process-output inputs)))

    ;; Update each input with its output and prompt
    (dolist (result parsed-results)
      (let ((input-id (plist-get result :input-id))
             (prompt (plist-get result :prompt))
             (output (plist-get result :output)))

        ;; Add the output for this input
        (detached-db-add-input-output `(:content ,output) input-id)

        ;; Update the input with the extracted prompt
        (detached-db-update-input `(:prompt ,prompt) input-id)))))

(defun detached-monitor--comint-parse-output (output inputs &optional prompt-regexp)
  "Parse OUTPUT and associate with INPUTS in order.
PROMPT-REGEXP can be provided, otherwise uses shell defaults.
Returns a list of plists with :input-id, :prompt and :output."
  (with-temp-buffer
    (insert output)
    (goto-char (point-min))

    (let* ((prompt-regexp (or prompt-regexp
                            ;; TODO: How to configure prompt patterns
                            shell-prompt-pattern
                            "^[^@]*@[^:]*:[^$#%>]*[$#%>] "))
            (results nil))

      ;; Process inputs in order, maintaining buffer position
      (dolist (input inputs)
        (when-let* ((prompt-start (detached-monitor--comint-find-next-prompt 
                                    (plist-get input :command) prompt-regexp))
                     (prompt-text (detached-monitor--comint-extract-prompt 
                                    prompt-start prompt-regexp))
                     (output-end (detached-monitor--comint-find-output-end prompt-regexp))
                     (output-text (detached-monitor--comint-extract-output-text 
                                    prompt-start output-end)))
          (push (list :input-id (plist-get input :id)
                  :prompt prompt-text
                  :output output-text)
            results)))

      (nreverse results))))

(defun detached-monitor--comint-find-next-prompt (command prompt-regexp)
  "Find next prompt line containing COMMAND from current position.
Moves point to the start of the prompt line.
Returns the position of the prompt start, or nil if not found."
  (let ((command-regexp (regexp-quote command))
         found)
    (while (and (not found)
             (re-search-forward prompt-regexp nil t))
      (let ((line-start (match-beginning 0))
             (line-end (line-end-position)))
        (when (string-match-p command-regexp
                (buffer-substring-no-properties line-start line-end))
          (setq found line-start)
          (goto-char line-start))))
    found))

(defun detached-monitor--comint-extract-prompt (pos prompt-regexp)
  "Extract the prompt text at POS.
Does not move point."
  (save-excursion
    (goto-char pos)
    (when (re-search-forward prompt-regexp (line-end-position) t)
      (buffer-substring-no-properties (match-beginning 0) (match-end 0)))))

(defun detached-monitor--comint-find-output-end (prompt-regexp)
  "Find the end of output for current command.
Searches for the next prompt from current position.
Moves point to start of next prompt if found, otherwise to end of buffer.
Returns the position where output ends."
  ;; TODO: Remove unused start-pos
  (let ((_start-pos (point)))
    (end-of-line)
    (forward-char 1)
    (if (re-search-forward prompt-regexp nil t)
      (progn
        (goto-char (match-beginning 0))
        (match-beginning 0))
      (goto-char (point-max))
      (point-max))))

(defun detached-monitor--comint-extract-output-text (prompt-start output-end)
  "Extract output text between PROMPT-START line end and OUTPUT-END.
Does not move point."
  (save-excursion
    (goto-char prompt-start)
    (end-of-line)
    (let ((output-start (1+ (point))))
      (string-trim (buffer-substring-no-properties output-start output-end)))))

(defun detached-monitor--write-comint-history (process)
  "Write PROCESS `comint' history to file."
  (when-let* ((is-session (detached-process-session-p process))
               (history-is-set (detached-process-history process))
               (id (detached-process-id process))
               (history (detached-db-get-process-history id))
               (separator comint-input-ring-separator))
    (detached-debug-message 'debug "write-history" "append history [%s] for process: %s" history id)
    (detached-monitor--async-append-to-file
      (format "%s\n" (string-join history separator))
      (detached-process-history process)
      (lambda (success)
        (detached-debug-message 'debug "write-history" "history appended with success: %s" success)
        (delete-file (detached-process-hist process))))))

(defun detached-monitor--terminate-tail-process (process)
  "Terminate any tail buffer of PROCESS."
  (when-let ((buffer (detached-process-buffer process 'tail)))
    (with-current-buffer
      (kill-process (get-buffer-process (current-buffer))))))

(defun detached-monitor--async-path-exists-p (path callback)
  "Check if PATH exists asynchronously and call CALLBACK with result.
PATH should be a full path (local or remote).
For remote paths (e.g., /ssh:host:/path), the remote connection info
 is extracted.
For local paths, `default-directory' is used as-is.
CALLBACK is called with t if the path exists, nil otherwise."
  (detached-debug-message 'debug "async" "check if path exists for for: %s" path)
  (let* ((parsed-path (file-remote-p path 'localname 'never))
          (default-directory (if parsed-path
                               (file-remote-p path nil 'never)  ; Extract /ssh:host: part
                               default-directory))
          (local-path (or parsed-path path))  ; Use local part for remote, full path for local
          (process (start-file-process
                     "detached-monitor-path-exists-check"
                     nil
                     "test" "-e" local-path)))
    (set-process-sentinel
      process
      (lambda (proc _event)
        (when (memq (process-status proc) '(exit signal))
          (let ((exit-code (process-exit-status proc)))
            (funcall callback (zerop exit-code))))))
    process))

(defun detached-monitor--async-delete-file (file callback)
  "Delete FILE asynchronously and call CALLBACK if successful.
CALLBACK is called with no arguments only if the deletion
succeeds (exit code 0).
Works with local and TRAMP paths."
  (let* ((default-directory (file-name-directory file))
          (process (start-file-process
                     "detached-monitor-delete-file"
                     nil
                     "rm"
                     (if (file-remote-p file)
                       (file-remote-p file 'localname 'never)
                       file))))
    (set-process-sentinel
      process
      (lambda (proc _event)
        (when (memq (process-status proc) '(exit signal))
          (let ((exit-code (process-exit-status proc)))
            (when (zerop exit-code)
              (funcall callback))))))
    process))

(defun detached-monitor--async-get-file-content (file callback)
  "Get content of FILE into asynchronously and call CALLBACK.
CALLBACK is called with the content, or nil on error.
Works with local and TRAMP paths."
  (let* ((temp-buffer (generate-new-buffer " *detached-monitor-insert-file*"))
          (process (start-file-process
                     "detached-monitor-insert-file"
                     temp-buffer
                     "cat"
                     (if (file-remote-p file)
                       (file-remote-p file 'localname 'never)
                       file))))
    (set-process-sentinel
      process
      (lambda (proc _event)
        (when (memq (process-status proc) '(exit signal))
          (let ((exit-code (process-exit-status proc)))
            (if (zerop exit-code)
              (let ((content (with-current-buffer (process-buffer proc)
                               (buffer-string))))
                (funcall callback content))
              (funcall callback nil)))
          (kill-buffer (process-buffer proc)))))
    process))

(defun detached-monitor--async-append-to-file (content file callback)
  "Append CONTENT to FILE asynchronously and call CALLBACK when done.
CALLBACK is called with t on success, or nil on error.
Works with local and TRAMP paths."
  (let* ((temp-buffer (generate-new-buffer " *detached-monitor-append-file*"))
          (default-directory (file-name-directory file))
          (local-file (if (file-remote-p file)
                        (file-remote-p file 'localname)
                        file))
          ;; Use shell-quote-argument to properly escape all special chars
          (command (format "printf '%%s' %s >> %s"
                     (shell-quote-argument content)
                     (shell-quote-argument local-file)))
          (process (start-file-process-shell-command
                     "detached-monitor-append-file"
                     temp-buffer
                     command)))
    (set-process-sentinel
      process
      (lambda (proc _event)
        (when (memq (process-status proc) '(exit signal))
          (let ((exit-code (process-exit-status proc)))
            (funcall callback (zerop exit-code)))
          (kill-buffer (process-buffer proc)))))
    process))

(defun detached-monitor--async-list-files (directory callback &optional predicate)
  "List files in DIRECTORY asynchronously and call CALLBACK with results.
CALLBACK is called with a list of filenames (strings) in the directory.
PREDICATE is an optional function that takes a filename and returns non-nil
to include it in the results. If nil, all files are included.
Works with local and TRAMP paths."
  (let* ((default-directory (file-name-directory directory))
          (buffer (generate-new-buffer " *detached-monitor-list-files*"))
          (local-directory-name (if (file-remote-p directory)
                                  (file-remote-p directory 'localname 'never)
                                  directory))
          (process (start-file-process
                     "detached-monitor-list-files"
                     buffer
                     "ls"
                     "-1"  ; One file per line
                     local-directory-name)))
    (set-process-sentinel
      process
      (lambda (proc _event)
        (when (memq (process-status proc) '(exit signal))
          (let ((exit-code (process-exit-status proc)))
            (if (zerop exit-code)
              (with-current-buffer (process-buffer proc)
                (let* ((all-files (split-string (buffer-string) "\n" t))
                        (filtered-files (if predicate
                                          (seq-filter predicate all-files)
                                          all-files)))
                  (funcall callback filtered-files)))
              (funcall callback nil)))
          (kill-buffer (process-buffer proc)))))
    process))

(defun detached-monitor--async-file-modification-time (filename callback)
  "Get modification time of FILENAME asynchronously and call CALLBACK with result."
  (let* ((default-directory (file-name-directory filename))
          (buffer (generate-new-buffer " *detached-file-modification-time*"))
          ;; ls -n is more portable
          (process (start-file-process
                     "detached-monitor-file-modification-time"
                     buffer
                     "perl" "-e"
                     (format "print((stat('%s'))[9])"
                       (or (file-remote-p filename 'localname 'never)
                         filename)))))
    (set-process-sentinel
      process
      (lambda (proc _event)
        (when (memq (process-status proc) '(exit signal))
          (unwind-protect
            (if (zerop (process-exit-status proc))
              (with-current-buffer (process-buffer proc)
                (let ((timestamp-str (string-trim (buffer-string))))
                  (if (string-match-p "^[0-9]+$" timestamp-str)
                    (funcall callback (string-to-number timestamp-str))
                    (funcall callback nil))))
              (funcall callback nil))
            (when (buffer-live-p (process-buffer proc))
              (kill-buffer (process-buffer proc)))))))
    process))

(provide 'detached-monitor)

;;; detached-monitor.el ends here
