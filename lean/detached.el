;;; detached.el --- A package which implements support for detached processes -*- lexical-binding: t; -*-

;; Copyright (C) 2020-2024  Free Software Foundation, Inc.

;; Author: Niklas Eklund <niklas.eklund@posteo.net>
;; Maintainer: detached.el Development <~niklaseklund/detached.el@lists.sr.ht>
;; URL: https://sr.ht/~niklaseklund/detached.el/
;; Version: 1.0.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: convenience processes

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

;; The detached package allows users to run processes detached from
;; Emacs.

;;; Code:

;;;; Requirements

(require 'ansi-color)
(require 'filenotify)
(require 'notifications)
(require 'project)
(require 'subr-x)
(require 'sqlite)

;;;; Forward declarations

(declare-function comint-carriage-motion "comint")
(declare-function comint-clear-buffer "comint")
(declare-function comint-interrupt-subjob "comint")
(declare-function comint-send-eof "comint")
(declare-function comint-send-input "comint")
(declare-function comint-simple-send "comint")
(declare-function comint-write-input-ring "comint")

(declare-function compilation-read-command "compile")

(declare-function dired-get-filename "dired")
(declare-function dired-mark-if "dired")
(declare-function dired-revert "dired")
(declare-function dired-do-kill-lines "dired-aux")

(declare-function eshell-send-input "esh-mode")
(declare-function eshell-kill-input "esh-mode")
(declare-function eshell-add-to-history "em-hist")

(declare-function ring-ref "ring")
(declare-function ring-length "ring")

(declare-function tramp-file-name-host "tramp")
(declare-function tramp-file-name-method "tramp")
(declare-function tramp-file-name-user "tramp")

(defvar comint-exec-hook)
(defvar comint-input-ring)
(defvar comint-input-ring-file-name)
(defvar comint-input-ring-separator)
(defvar comint-input-sender)
(defvar comint-prompt-regexp)
(defvar comint-process-echoes)

(defvar dired-re-dot)
(defvar dired-marker-char)

(defvar eshell-last-output-end)
(defvar eshell-process-list)

(defvar shell-history-file-name)

(defvar tramp-histfile-override)

;;;; Variables

;;;;; Custom

(defcustom detached-dtach-program "dtach"
  "The program to use for detaching processes."
  :type 'string
  :group 'detached)

(defcustom detached-process-shell "bash"
  "The shell to use for detached processes."
  :type 'string
  :group 'detached)

(defcustom detached-tail-program "tail"
  "The program to use for tailing detached processes."
  :type 'string
  :group 'detached)

(defcustom detached-cat-program "cat"
  "The program to use for print output of detached processes."
  :type 'string
  :group 'detached)

(defcustom detached-process-directory (expand-file-name "detached" temporary-file-directory)
  "The directory where detached processes are stored."
  :type 'directory
  :group 'detached)

(defcustom detached-db-file (expand-file-name "detached.db" user-emacs-directory)
  "The file where the detached database is stored."
  :type 'file
  :group 'detached)

(defcustom detached-annotation-format
  '((:width 3 :padding 2 :function detached--status-str :face detached-failure-face)
     (:width 40 :padding 4 :function detached--note-title-str :face detached-note-face)
     (:width 40 :padding 4 :function detached-process-working-directory :face detached-working-dir-face)
     (:width 10 :padding 4 :function detached--duration-str :face detached-duration-face)
     (:width 12 :padding 4 :function detached--creation-str :face detached-creation-face))
  "The format of the annotations."
  :type '(repeat symbol)
  :group 'detached)

(defcustom detached-command-format
  '(:width 70 :padding 4 :function detached--command-str)
  "The format for displaying the command."
  :type 'integer
  :group 'detached)

(defcustom detached-dtach-socket-creation-delay 1.0
  "A maximum delay, in seconds, that is reasonable for dtach socket creation."
  :type 'float
  :group 'detached)

(defcustom detached-notification-function #'detached-process-terminated-notification
  "Variable to set which function to use to issue a notification."
  :type 'function
  :group 'detached)

(defcustom detached-identifier-command-length 20
  "The length of the command to use as identifier."
  :type 'integer
  :group 'detached)

(defcustom detached-display-buffer-action
  '(display-buffer-pop-up-window)
  "The action used to display a detached session."
  :group 'detached
  :type 'sexp)

(defcustom detached-shell-enabled nil
  "If t enabled if nil disabled."
  :type 'boolean
  :group 'detached)

(defcustom detached-tail-context-limit nil
  "Number of lines to limit context to when tailing.
If the value is nil use all of the context."
  :type 'integer
  :group 'detached)

(defcustom detached-metadata-annotators nil
  "An alist of functions to use for annotating metadata."
  :type '(alist :key-type (string :tag "Key (string)")
           :value-type (function :tag "Function"))
  :group 'detached)

(defcustom detached-process-ignored-names
  '("\\`gio\\'"
     "\\`detached-core")
  "List of regular expressions matching process names to ignore.

When the advices runs, process names matching
any of these patterns will not be detached.  This is useful for internal
processes that should not be intercepted by detached."
  :type '(repeat regexp)
  :group 'detached)

(defcustom detached-debug nil
  "Enable debug mode for detached.
When non-nil, additional debug information will be logged."
  :type 'boolean
  :group 'detached)

(defcustom detached-auto-monitor-interval 5
  "Interval in seconds for the idle timer to establish directory monitors.
This timer is used when `detached-toggle-auto-monitor' is enabled."
  :type 'number
  :group 'detached)

(defcustom detached-note-mode 'text-mode
  "Major mode to use for detached notes."
  :type 'symbol
  :group 'detached)

;;;;; Public

(defvar detached-process-id nil
  "The value is the id of the detached process.")

(defvar-local detached-buffer-process nil
  "If non-nil contains the id of the attached process.")

;;;;; Private

(defconst detached--db-schema
  '(("processes" . ("id TEXT PRIMARY KEY"
                     "origin TEXT"
                     "command TEXT"
                     "type TEXT"
                     "log_type TEXT"
                     "dtach_type TEXT"
                     "directory TEXT"
                     "working_directory TEXT"
                     "name TEXT"
                     "note_id INTEGER"
                     "attach TEXT"
                     "start_time REAL"
                     "end_time REAL"
                     "status TEXT"
                     "exit_code INTEGER"
                     "history TEXT"
                     "number_of_input INTEGER"
                     "metadata_id INTEGER"))
     ("metadatas" . ("id INTEGER PRIMARY KEY"
                      "content BLOB"))
     ("notes" . ("id INTEGER PRIMARY KEY"
                  "content TEXT"
                  "mode TEXT")))
  "The schema of the `detached' database as an alist.")

(defvar detached--db-connection nil
  "The connection to the detached database.")

(defvar detached--monitored-directories nil
  "The file notification handle for monitored detached process directories.")

(defvar detached--process-config nil
  "The configuration for the detached process.")

(defvar detached--annotation-widths nil
  "An alist of widths to use for annotation.")

(defvar detached--process-candidates nil
  "An alist of process candidates.")

(defvar-local detached--buffer-history-count 0
  "The history count in the current buffer.")

(defvar detached--host-sync-timers nil
  "Alist of (HOST . TIMER) for pending host synchronization timers.")

(defvar detached--auto-monitor-timer nil
  "The idle timer for automatically establishing directory monitors.")

;;;;; Faces

(defface detached-failure-face
  '((t :inherit error))
  "Face used to highlight failure in `detached'.")

(defface detached-note-face
  '((t :inherit font-lock-comment-face))
  "Face used to highlight note title in `detached'.")

(defface detached-duration-face
  '((t :inherit font-lock-builtin-face))
  "Face used to highlight duration in `detached'.")

(defface detached-creation-face
  '((t :inherit font-lock-comment-face))
  "Face used to highlight date in `detached'.")

(defface detached-working-dir-face
  '((t :inherit font-lock-variable-name-face))
  "Face used to highlight working directory in `detached'.")

(defface detached-identifier-face
  '((t :inherit font-lock-variable-name-face))
  "Face used to highlight identifier in `detached'.")

;;;; Macros

(defmacro with-detached-process (&rest args)
  "Execute body with detached process configuration ARGS.

Accepts the following ARGS:
  :origin - The origin of the process (symbol).
  :name - The name of the process (string).
  :process-mode - The mode of the process (create, attach or tail).
  :process-type - The type of the process (command or session).
  :log-type - The type of the log (terminal or file).
  :dtach-type - The type of the dtach (command or session).
  :note - The note about the process (string).
  :attach - The attach function of the process (symbol).
  :command-transformer - The command transformer function.
  :condition - The condition to evaluate the body (t or nil).
  :body - The body to evaluate."
  (let* ((origin (plist-get args :origin))
          (name (plist-get args :name))
          (process-mode (or (plist-get args :process-mode) (quote 'create)))
          (process-type (or (plist-get args :process-type) (quote 'command)))
          (log-type (or (plist-get args :log-type) (quote 'terminal)))
          (dtach-type (or (plist-get args :dtach-type) (quote 'command)))
          (note (plist-get args :note))
          (attach (plist-get args :attach))
          (dispatcher (or (plist-get args :dispatcher) (quote (if (file-remote-p default-directory)
                                                                'start-file-process
                                                                'make-process))))
          (command-transformer (or (plist-get args :command-transformer) (quote #'detached-command-shell-transformer)))
          (condition (or (plist-get args :condition) t))
          (body (plist-get args :body)))
    `(if detached--process-config
       ;; `detached' already configured, evaluate body
       (progn
         ,body)
       ;; configure `detached' before evaluating the body
       (let* ((detached--process-config nil)
               (detached-process-id detached-process-id))
         (if (not ,condition)
           (progn
             ,body)
           (detached--set-process-config :dispatcher ,dispatcher)
           (detached--set-process-config :origin ,origin)
           (detached--set-process-config :name ,name)
           (detached--set-process-config :process-mode ,process-mode)
           (detached--set-process-config :process-type ,process-type)
           (detached--set-process-config :log-type ,log-type)
           (detached--set-process-config :dtach-type ,dtach-type)
           (detached--set-process-config :note ,note)
           (detached--set-process-config :attach ,attach)
           (detached--set-process-config :command-transformer ,command-transformer)
           (progn
             ,body))))))

(defmacro define-detached-function (fn &rest args)
  "Define a `detached' advice for the function FN using configuration from ARGS.

The function will generate an advice function and activate it around FN.
Accepts the following ARGS:
  :origin - The origin of the process (symbol).
  :name - The name of the process (string).
  :process-mode - The mode of the process (create, attach or tail).
  :process-type - The type of the process (command or session).
  :log-type - The type of the log (terminal or file).
  :dtach-type - The type of the dtach (command or session).
  :note - The note about the process (string).
  :attach - The attach function of the process (symbol).
  :command-transformer - The command transformer function.
  :condition - The condition to evaluate the body (t or nil).
  :overrides - The overrides to use in the detached function.
  :body - The body to evaluate."
  (let ((advice-name (intern (concat "detached-" (symbol-name fn))))
         (enabled-name (intern (concat "detached-" (symbol-name fn) "-enabled")))
         (params (seq-copy args))
         (overrides (or (plist-get args :overrides) (list (quote (_ignore t)))))
         (origin (or (plist-get :origin args) fn)))
    `(progn
       (defun ,advice-name (adviced-fn &rest adviced-args)
         "Advice for function ADVICED-FN."
         (if ,enabled-name
           (cl-letf* (,@overrides)
             (with-detached-process ,@params
               :origin (quote ,origin)
               :body (apply adviced-fn adviced-args)))
           (progn
             (apply adviced-fn adviced-args))))

       (defcustom ,enabled-name nil
         "If t enabled if nil disabled."
         :type 'boolean
         :group 'detached)

       (advice-add (quote ,fn) :around (function ,advice-name)))))

(defmacro define-detached-attach-function (fn &rest args)
  "Define a `detached' attach function for FN based on config in ARGS.

Accepts the following ARGS:
  :overrides - The overrides to use in the attach function.
  :body - The body of the attach function."
  (let* ((attach-name (intern (concat "detached-" (symbol-name fn) "-attach")))
          (body (plist-get args :body))
          (overrides (or (plist-get args :overrides) (list (quote (_ignore t))))))
    `(progn
       (defun ,attach-name (process)
         "Function to attach to PROCESS."
         (cl-letf* ((default-directory (detached-process-working-directory process))
                     (detached-process-id (detached-process-id process))
                     ,@overrides)
           (with-detached-process :process-mode 'attach :body ,body))))))

;;;; Functions

;;;; Make processes

(defun detached-make-process (fn &rest args)
  "Advice around `make-process'.

  The function will either create or attach to a detached process.  The
  advice will alter the command accordingly before calling FN with
  ARGS."
  (when (and detached--process-config
          (eq (detached--get-process-config :dispatcher) 'make-process)
          ;; TODO: Include the tramp prefix in `detached-process-ignored-names'
          ;; Or is it event needed anymore?
          (not (or
                 ;;(string-match "tramp" (plist-get args :name))
                 (seq-some (lambda (pattern)
                             (string-match-p pattern (plist-get args :name)))
                   detached-process-ignored-names))))
    (cond ((eq 'attach (detached--get-process-config :process-mode))
            (and detached-process-id
              (let* ((process (detached-get-process detached-process-id))
                      (dtach-command (detached--process-attach-cmd process)))
                (when detached-debug (message "`dtached' [make-process] attach process with args: %s" args))
                (setq args (plist-put args :command dtach-command)))))
      ((eq 'create (detached--get-process-config :process-mode))
        (let* ((command (funcall (detached--get-process-config :command-transformer) (plist-get args :command)))
                (process (detached-create-process command 'local))
                (dtach-command (detached--process-create-cmd process)))
          (setq detached-process-id (detached-process-id process))
          (when detached-debug (message "`dtached' [make-process] create process with args: %s" args))
          (setq args (plist-put args :command dtach-command))))
      ((eq 'tail (detached--get-process-config :process-mode))
        (and detached-process-id
          (let* ((process (detached-get-process detached-process-id))
                  (tail-command (detached--process-tail-cmd process)))
            (when detached-debug (message "`dtached' [make-process] tail process with args: %s" args))
            (setq args (plist-put args :command tail-command)))))
      (t (error "Invalid process mode")))
    (when-let* ((buffer-arg (plist-get args :buffer))
                 (buffer (get-buffer buffer-arg)))
      (with-current-buffer buffer
        (detached--enable-in-buffer))))
  (apply fn args))

(defun detached-start-file-process (fn &rest args)
  "Advice around `start-file-process'.

  The function will either create or attach to a detached process.  The
  advice will alter the command accordingly before calling FN with
  ARGS."
  (when (and detached--process-config
          (eq (detached--get-process-config :dispatcher) 'start-file-process))
    (pcase-let* ((`(,name ,buffer . ,program-and-args) args))
      ;; When monitoring the process-directory using
      ;; `file-notify-add-watch' it starts a new process, which
      ;; unintentionally gets detached unless we guard here. There
      ;; could be other async processes launched that we ignore
      (unless (seq-some (lambda (pattern)
                          (string-match-p pattern name))
                detached-process-ignored-names)
        (cond ((eq 'attach (detached--get-process-config :process-mode))
                (and detached-process-id
                  (let* ((process (detached-get-process detached-process-id))
                          (dtach-command (detached--process-attach-cmd process)))
                    (when detached-debug (message "`dtached' [start-file-process] attach process with args: %s" args))
                    (setq args `(,name ,buffer ,@dtach-command)))))
          ((eq 'create (detached--get-process-config :process-mode))
            (let* ((command (funcall (detached--get-process-config :command-transformer) program-and-args))
                    (process (detached-create-process command 'remote))
                    (dtach-command (detached--process-create-cmd process)))
              (setq detached-process-id (detached-process-id process))
              (when detached-debug (message "`dtached' [start-file-process] create process with args: %s" args))
              (setq args `(,name ,buffer ,@dtach-command))))
          ((eq 'tail (detached--get-process-config :process-mode))
            (and detached-process-id
              (let* ((process (detached-get-process detached-process-id))
                      (tail-command (detached--process-tail-cmd process)))
                (when detached-debug (message "`dtached' [start-file-process] tail process with args: %s" args))
                (setq args `(,name ,buffer ,@tail-command)))))
          (t (error "Invalid process mode")))
        (with-current-buffer buffer
          (detached--enable-in-buffer)))))
  (apply fn args))

;;;;; Process

(defun detached-select-process (&optional predicate)
  "Select a process through `completing-read'.

Optionally provide a PREDICATE to filter the candidates with."
  (let* ((processes (detached-get-processes))
          (sorted-processes (seq-sort-by #'detached-process-start-time #'> processes))
          (candidates (detached--process-candidates sorted-processes))
          (filtered-candidates (if predicate (seq-filter predicate candidates) candidates))
          (metadata `(metadata
                       (category . detached)
                       (cycle-sort-function . identity)
                       (display-sort-function . identity)
                       (annotation-function . detached--process-annotation-info)
                       (affixation-function .
                         ,(lambda (cands)
                            (seq-map (lambda (s)
                                       `(,s nil ,(detached--process-annotation-info s)))
                              cands)))))
          (collection (lambda (string predicate action)
                        (if (eq action 'metadata)
                          metadata
                          (complete-with-action action filtered-candidates string predicate))))
          (cand (completing-read "Select process: " collection nil t)))
    (detached--decode-process cand)))

(defun detached-get-processes ()
  "Get all the processes in the detached database."
  (let ((processes (sqlite-execute detached--db-connection
                     "SELECT * FROM processes;")))
    (when (listp processes)
      (thread-last processes
        (seq-map #'detached--db-process-to-plist)))))

(defun detached-get-process (id)
  "Get the process with ID."
  (let ((processes (sqlite-execute detached--db-connection
                     "SELECT * FROM processes WHERE id = ?;"
                     `(,id))))
    (when (listp processes)
      (thread-last processes
        (seq-map #'detached--db-process-to-plist)
        (car)))))

(defun detached-create-process (command &optional host)
  "Create a detached process for COMMAND on HOST."
  (let* ((id (detached--create-process-id command))
          (working-directory (detached--get-process-working-directory host))
          (process-directory (file-name-as-directory (detached--get-process-directory host))))
    (with-connection-local-variables
      (detached--db-add-process :id id
        :origin (symbol-name (detached--get-process-config :origin))
        :type (symbol-name (detached--get-process-config :process-type))
        :log-type (symbol-name (detached--get-process-config :log-type))
        :dtach-type (symbol-name (detached--get-process-config :dtach-type))
        :command command
        :directory (expand-file-name process-directory)
        :working-directory (expand-file-name working-directory)
        :name (detached--get-process-config :name)
        :note-id (detached--db-add-note (or (detached--get-process-config :note) "")
                   detached-note-mode)
        :attach (symbol-name (detached--get-process-config :attach))
        :start-time (time-to-seconds)
        :status "initialized"
        :exit-code 0
        :number-of-input 0
        :metadata-id (detached--db-add-metadata
                       (detached--generate-metadata)))
      (let ((process (detached-get-process id)))

        ;; Monitor directory where .socket and .log resides
        (unless (file-exists-p process-directory)
          (make-directory process-directory t))
        (detached--monitor-directory (expand-file-name process-directory))

        ;; Validate the process
        (detached--create-process-validator process)

        process))))

(defun detached-process-origin (process)
  "Return the origin of the PROCESS."
  (intern (plist-get process :origin)))

(defun detached-process-log-type (process)
  "Return type of log used to log PROCESS output."
  (intern (plist-get process :log-type)))

(cl-defun detached-process-socket (process &key (relative-path nil))
  "Return path to socket for PROCESS.

Make the path relative to the process host if RELATIVE-PATH is t."
  (detached--process-file process :extension ".socket" :relative-path relative-path))

(cl-defun detached-process-log (process &key (relative-path nil))
  "Return path to log for PROCESS.

Make the path relative to the process host if RELATIVE-PATH is t."
  (detached--process-file process :extension ".detached" :relative-path relative-path))

(cl-defun detached-process-hist (process &key (relative-path nil))
  "Return path to hist file for PROCESS.

Make the path relative to the process host if RELATIVE-PATH is t."
  (detached--process-file process :extension ".hist" :relative-path relative-path))

(defun detached-process-id (process)
  "Return id for PROCESS."
  (plist-get process :id))

(defun detached-process-identifier (process)
  "Return identifier for PROCESS."
  (or (detached-process-name process)
    (detached-process-command process)))

(defun detached-process-exit-code (process)
  "Return the exit code for PROCESS."
  (plist-get process :exit-code))

(defun detached-process-remote-p (process)
  "Return t if PROCESS is running on a remote host."
  (file-remote-p
    (detached-process-directory process)))

(defun detached-process-running-p (process)
  "Return t if PROCESS is running."
  (string= "running" (detached-process-status process)))

(defun detached-process-session-p (process)
  "Return t if PROCESS is of type session."
  (eq 'session (detached-process-type process)))

(defun detached-process-command-p (process)
  "Return t if PROCESS is of type command."
  (eq 'command (detached-process-type process)))

(defun detached-process-current-host-p (process)
  "Return t if PROCESS belgongs to the curren host."
  (string= (detached-process-host process)
    (detached--get-host)))

(defun detached-process-failed-p (process)
  "Return t if PROCESS failed."
  (not (= 0 (detached-process-exit-code process))))

(defun detached-process-succeeded-p (process)
  "Return t if PROCESS Succeeded."
  (= 0 (detached-process-exit-code process)))

(defun detached-process-history (process)
  "Return the recorded history file of PROCESS."
  (plist-get process :history))

(defun detached-process-number-of-input (process)
  "Return number of inputs registered to PROCESS."
  (plist-get process :number-of-input))

(defun detached-process-type (process)
  "Return the type of PROCESS."
  (intern (plist-get process :type)))

(defun detached-process-buffer (process &optional mode)
  "Return the buffer where PROCESS is in the specific MODE."
  (seq-find (lambda (buffer)
              (with-current-buffer buffer
                (and detached-buffer-process
                  (and (string= (plist-get detached-buffer-process :id)
                         (detached-process-id process))
                    (if mode
                      (eq mode (plist-get detached-buffer-process :mode))
                      t)))))
    (buffer-list)))

(defun detached-process-dtach-type (process)
  "Return dtach type for PROCESS."
  (intern (plist-get process :dtach-type)))

(defun detached-process-directory (process)
  "Return PROCESS directory."
  (plist-get process :directory))

(defun detached-process-command (process)
  "Return command running in PROCESS."
  (plist-get process :command))

(defun detached-process-output (process)
  "Return the output of PROCESS."
  (let ((detached-process-id (detached-process-id process)))
    (with-temp-buffer
      (insert-file-contents (detached-process-log process))
      (detached-output-mode)
      (buffer-string))))

(defun detached-process-host (process)
  "Return the hostname of PROCESS."
  (or (file-remote-p (detached-process-directory process) 'host)
    (system-name)))

(defun detached-process-name (process)
  "Return name running in PROCESS."
  (plist-get process :name))

(defun detached-process-note (process)
  "Return note about PROCESS."
  (when-let ((note-id (plist-get process :note-id)))
    (detached--db-get-note note-id)))

(defun detached-process-status (process)
  "Return the status of PROCESS."
  (plist-get process :status))

(defun detached-process-start-time (process)
  "Return the start time of PROCESS."
  (plist-get process :start-time))

(defun detached-process-duration (process)
  "Return duration of PROCESS."
  (- (or (plist-get process :end-time)
       (time-to-seconds))
    (plist-get process :start-time)))

(defun detached-process-working-directory (process)
  "Return the working directory of PROCESS."
  (plist-get process :working-directory))

(defun detached-process-metadata (process)
  "Return metadata for PROCESS."
  (detached--db-get-metadata (plist-get process :metadata-id)))

(defun detached-process-project-root (process)
  "Return project root of PROCESS."
  (with-temp-buffer
    (when-let* ((default-directory (detached-process-working-directory process))
                 (project (project-current)))
      (project-root project))))

;;;;; Setup

(defun detached-init ()
  "Initialize `detached'."
  ;; 1) Database
  (detached-db-init)

  ;; 2) Setup integration
  (detached-setup-core)
  (detached-setup-eshell)
  (detached-setup-async-shell-command)
  (detached-setup-compile)
  (detached-setup-shell)

  ;; 3) Enable auto monitoring
  (detached-enable-auto-monitor)

  ;; TODO: Theory why this is needed is that sockets can remain if they are active when the computer is shutdown?
  ;;(detached--cleanup-sockets)
  )

(defun detached-setup-core ()
  "Setup core integration of `detached'."
  ;; Advices
  (advice-add 'make-process :around #'detached-make-process)
  (advice-add 'start-file-process :around #'detached-start-file-process)
  (advice-add 'comint-send-input :around #'detached-comint-send-input))

(defun detached-setup-eshell ()
  "Setup integration with `eshell'."
  ;; Advices
  (advice-add 'eshell-parse-arguments :around #'detached--eshell-parse-arguments))

(defun detached-setup-async-shell-command ()
  "Setup integration with `async-shell-command'."
  (eval-when-compile
    ;; Detached functions
    (define-detached-function async-shell-command
      :overrides
      ;; Avoid having echo of input shown
      ((comint-process-echoes t)))

    ;; Attach functions
    (define-detached-attach-function async-shell-command
      :body (call-interactively #'async-shell-command)
      :overrides (((symbol-function #'read-shell-command)
                    (lambda (&rest _args)
                      ;; Avoid recording the command when attaching
                      (detached-process-command process))))))

  ;; Hooks
  (add-hook 'shell-command-mode-hook #'detached--enable-in-buffer))

(defun detached-setup-compile ()
  "Setup integration with `compile'."
  (eval-when-compile
    ;; Detached functions
    (define-detached-function compile)
    (define-detached-function recompile
      :origin 'compile)

    ;; Attach functions
    (define-detached-attach-function compile
      :body (call-interactively #'compile)
      :overrides (((symbol-function #'compilation-read-command)
                    (lambda (_command)
                      ;; Avoid recording the command when attaching
                      (detached-process-command process)))))))

(defun detached-setup-shell ()
  "Setup integration with `shell'."
  ;; Attach functions
  (eval-when-compile
    (define-detached-attach-function
      shell
      :body
      (let ((buffer
              (or (thread-last (buffer-list)
                    (seq-filter (lambda (buffer)
                                  (string-match-p "^\\*detached shell.*" (buffer-name buffer))))
                    (seq-find (lambda (buffer)
                                (with-current-buffer buffer
                                  (string= (plist-get detached-buffer-process :id)
                                    (detached-process-id process))))))
                (get-buffer-create (generate-new-buffer-name "*detached shell*")))))
        (detached-shell buffer))
      :overrides (((getenv "HISTFILE") "")
                   (shell-history-file-name (detached-process-hist process :relative-path t)))))

  ;; Persistent hooks/advices (these have no effect if `detached' is not enabled in the buffer)
  (add-hook 'shell-mode-hook #'detached--comint-save-history-on-kill)
  (add-hook 'shell-mode-hook #'detached--comint-redraw-prompt)
  (add-hook 'shell-mode-hook #'detached--comint-set-history)
  (add-hook 'shell-mode-hook #'detached--comint-no-echo)
  (advice-add 'shell-cd :around #'detached--shell-update-working-directory)
  (add-hook 'shell-mode-hook #'detached--enable-in-buffer)
  (advice-add 'shell :around #'detached--shell-override-history))

;;;;; Other

(defun detached-db-init ()
  "Initialize the detached database."
  (if (file-exists-p detached-db-file)
    (setq detached--db-connection (sqlite-open detached-db-file))
    (setq detached--db-connection (sqlite-open detached-db-file))
    (mapc (lambda (schema)
            (sqlite-execute detached--db-connection
              (format "CREATE TABLE %s (%s);"
                (car schema)
                (string-join (cdr schema) ", "))))
      detached--db-schema)))

(defun detached-process-terminated-notification (process)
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

(defun detached-command-shell-transformer (input)
  "Transform shell INPUT to a command."
  (pcase-let ((`(,_shell ,_shell-flag ,args) input))
    args))

(defun detached-command-list-transformer (input)
  "Transform list INPUT to a string."
  (string-join input " "))

(defun detached-comint-send-input (fn &rest args)
  "Increase count after calling FN with ARGS."
  (apply fn args)

  ;; Update session
  (when-let* ((id (plist-get detached-buffer-process :id))
               (process (detached-get-process id))
               (is-session (detached-process-session-p process))
               ;; TODO: Harmonize with other is-allowed
               (is-allowed (member (detached-process-origin process)
                             '(shell))))

    ;; Only update this if we are running `detached'
    (setq detached--buffer-history-count (1+ detached--buffer-history-count))

    ;; Write history to file
    (let ((comint-input-ring-file-name (detached-process-hist process)))
      (comint-write-input-ring))

    ;; Update process
    (detached--db-update-process-value :id id
      :key "number_of_input"
      :value (1+ (detached-process-number-of-input process)))))

(defun detached-process-get-metadata-value (process key)
  "Return metadata value for KEY off PROCESS."
  (alist-get key (plist-get (detached-process-metadata process) :content) 0 0 #'string=))

;;;; Commands

;;;;; Process

(defun detached-attach-process (process)
  "Attach to detached PROCESS."
  (interactive (list
                 (detached-select-process (lambda (candidate)
                                            (detached-process-running-p (cdr candidate))))))
  (if-let ((buffer (detached-process-buffer process 'attach)))
    (select-window
      (display-buffer buffer detached-display-buffer-action))
    (if-let* ((detached-process-id (detached-process-id process))
               (default-directory (detached-process-working-directory process))
               (attach-fun (or (intern (plist-get process :attach))
                             (intern (format "detached-%s-attach" (intern (plist-get process :origin)))))))
      (if (functionp attach-fun)
        (funcall attach-fun process)
        (message "Attach function `%s' doesn't exist" attach-fun))
      (message "No running process to attach to"))))

(defun detached-tail-process (process)
  "Tail a detached PROCESS."
  (interactive (list
                 (detached-select-process (lambda (candidate)
                                            (detached-process-running-p (cdr candidate))))))
  (if-let ((buffer (detached-process-buffer process 'tail)))
    (select-window
      (display-buffer buffer detached-display-buffer-action))
    (if-let* ((detached-process-id (detached-process-id process))
               (default-directory (detached-process-working-directory process))
               (buffer (get-buffer-create (format "*detached-tail:%s*" detached-process-id))))
      (with-detached-process
        :process-mode 'tail
        :body (progn (make-comint-in-buffer (format "detached-tail-%s" detached-process-id)
                       buffer "detached" nil nil)
                (select-window
                  (display-buffer buffer detached-display-buffer-action))
                (with-current-buffer buffer
                  (goto-char (point-max)))))
      (message "No running process to tail"))))

(defun detached-view-process (process &optional compile)
  "View the output of a detached PROCESS.

Optionally if COMPILE is t then mimic compilation mode."
  (interactive (list (detached-select-process)))
  (when-let* ((detached-process-id (detached-process-id process))
               (detached--process-config `(:process-mode ,(if compile 'compile 'view)))
               (buffer (get-buffer-create (format "*detached-%s:%s*"
                                            (if compile 'compile 'view)
                                            detached-process-id))))
    (with-current-buffer buffer
      (let ((buffer-read-only nil))
        (erase-buffer)
        (insert-file-contents (detached-process-log process))
        (detached-output-mode)
        (detached--set-buffer-process)
        (detached--enable-in-buffer)
        (setq default-directory (detached-process-working-directory process))
        (when compile
          (compilation-minor-mode)
          (setq-local font-lock-defaults '(compilation-mode-font-lock-keywords t))
          (font-lock-mode)))
      (goto-char (point-max))
      (select-window
        (display-buffer buffer detached-display-buffer-action)))))

(defun detached-compile-process (process)
  "View the output of a detached PROCESS in compilation mode."
  (interactive (list (detached-select-process)))
  (when process
    (detached-view-process process 'compile)))

(defun detached-terminate-process (process)
  "Terminate the detached PROCESS."
  (interactive (list
                 (detached-select-process (lambda (candidate)
                                            (detached-process-running-p (cdr candidate))))))
  (if-let* ((detached-process-id (detached-process-id process))
             (default-directory (detached-process-working-directory process))
             (buffer (get-buffer-create (format "*detached-terminate:%s*" detached-process-id))))
    (cl-letf* (((getenv "HISTFILE") "")
                (tramp-histfile-override t)
                (comint-input-ring-file-name nil)
                (termination-delay 1.0)
                (comint-exec-hook
                  `(,(lambda ()
                       (run-with-timer termination-delay nil
                         (lambda ()
                           ;; Attach process to shell
                           (with-current-buffer buffer
                             (cl-letf* ((dtach-command (detached--process-attach-cmd process :return-type 'string)))
                               (comint-simple-send (get-buffer-process (current-buffer)) dtach-command)
                               (run-with-timer termination-delay nil
                                 (lambda ()
                                   ;; Send interuption
                                   (with-current-buffer buffer
                                     (let ((kill-buffer-query-functions nil))
                                       (if (detached-process-session-p process)
                                         (call-interactively #'comint-send-eof)
                                         (call-interactively #'comint-interrupt-subjob))
                                       (run-with-timer termination-delay nil
                                         (lambda ()
                                           ;; Possibly clean-up after termination
                                           ;; TODO: Re-enable Do we need this?
                                           ;; (detached-maybe-cleanup-socket process)

                                           ;; Kill shell buffer
                                           (with-current-buffer buffer
                                             (let ((kill-buffer-query-functions nil))
                                               (kill-buffer)))))))))))))))))
      ;; Start an interactive shell
      (make-comint-in-buffer (format "detached-terminate-%s" detached-process-id) buffer detached-process-shell nil "-i"))
    (message "No running process to terminate")))

(defun detached-delete-process (process)
  "Delete PROCESS.

The command does not support deletion of running processes."
  (interactive (list (detached-select-process)))
  (when process
    (if (detached-process-running-p process)
      (message "Can't delete a running process")
      (delete-file (detached-process-log process :relative-path nil)))))

(defun detached-maybe-cleanup-socket (process)
  "Remove PROCESS's dtach socket if it is not possible to connect to."
  (cl-letf* ((detached-process-id (detached-process-id process))
              (default-directory (detached-process-directory process))
              (buffer (get-buffer-create (format "*detached-test-attach:%s" detached-process-id))))
    (with-detached-process :process-mode 'attach
      :body (cl-letf* (((getenv "HISTFILE") "")
                        (tramp-histfile-override t)
                        (comint-input-ring-file-name nil)
                        (termination-delay 1.0)
                        (comint-buffer (make-comint-in-buffer
                                         (format "detached-test-attach:%s" detached-process-id)
                                         buffer
                                         "detached"))
                        (comint-exec-hook
                          `(,(lambda ()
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
                    (let ((socket (detached-process-socket process :relative-path nil)))
                      (message "Deleting danging socket: %s" socket)
                      (delete-file socket)
                      ;; TODO: This manual deletion should not be needed, the monitor should capture deletion of the socket, but that is not done, why?
                      (detached--terminate-process process)))))))))

(defun detached--cleanup-sockets ()
  "Delete sockets which are not possible to connect to."
  ;; TODO: Move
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

(defun detached-open-process-directory ()
  "Open the detached process directory.
If multiple exists in the database the user can select which one to open."
  (interactive)
  (if-let ((directories (detached-get-process-directories)))
    (if (= (length directories) 1)
      (progn
        (find-file (car directories))
        (detached-dired-info-mode))
      (when-let ((directory (completing-read "Select directory: " directories)))
        (find-file directory)
        (detached-dired-info-mode)))
    (message "No detached directories")))

(defun detached-update-process-note (process)
  "Simple interface to update PROCESS note."
  (interactive (list
                 (detached-select-process)))
  (when-let* ((note (detached-process-note process))
               (content (read-string "Note: " (plist-get note :content))))
    (detached--db-update-note :id (plist-get note :id)
      :content content)))

(defun detached-edit-process-note (process)
  "Open a dedicated buffer to update the PROCESS note."
  (interactive (list
                 (detached-select-process)))
  (when-let* ((note (detached-process-note process))
               (buffer (get-buffer-create "*Edit Process Note*"))
               (detached--process-config `(:process-mode note))
               (detached-process-id (detached-process-id process)))
    (with-current-buffer buffer
      (erase-buffer)
      (insert (plist-get note :content))
      (funcall (plist-get note :mode))
      (detached--set-buffer-process))
    (pop-to-buffer buffer)))

(defun detached-save-process-note ()
  "Save the edited process note."
  (interactive)
  (when-let* ((process-id (plist-get detached-buffer-process :id))
               (process (detached-get-process process-id))
               (content (buffer-string)))
    (detached--db-update-note :id (plist-get process :note-id) :content content)))

(defun detached-copy-process-output (process)
  "Copy PROCESS output to clipboard."
  (interactive (list
                 (detached-select-process)))
  (when process
    (with-temp-buffer
      (insert (detached-process-output process))
      (kill-new (buffer-string)))))

(defun detached-copy-process-command (process)
  "Copy PROCESS command to clipboard."
  (interactive (list
                 (detached-select-process)))
  (when process
    (kill-new (detached-process-command process))))

;;;;; Dired

(defun detached-dired-mark-files-command-regexp (regexp &optional marker-char)
  "Mark files where process commands matches REGEXP.

Optionally provide a prefix-argument MARKER-CHAR to unmark files instead."
  (interactive
    (list (read-regexp (concat (if current-prefix-arg "Unmark" "Mark")
                         " commands (regexp): "))
      (if current-prefix-arg ?\s))
    detached-dired-info-mode)
  (detached-dired-mark (lambda (process)
                         (string-match regexp (detached-process-identifier process)))
    marker-char))

(defun detached-dired-mark-files-succeeded-process (&optional marker-char)
  "Mark all files with succeeded processes.

Optionally provide a pregix-argument MARKER-CHAR to unmark files instead."
  (interactive
    (list (if current-prefix-arg ?\s))
    detached-dired-info-mode)
  (detached-dired-mark #'detached-process-succeeded-p marker-char))

(defun detached-dired-mark-files-failed-process (&optional marker-char)
  "Mark all files with failed processes.

Optionally provide a pregix-argument MARKER-CHAR to unmark files instead."
  (interactive
    (list (if current-prefix-arg ?\s))
    detached-dired-info-mode)
  (detached-dired-mark #'detached-process-failed-p marker-char))

(defun detached-dired-mark (predicate &optional marker-char)
  "Mark all files where PREDICATE is true.

Optionally privide MARKER-CHAR to unmark files instead."
  (let ((dired-marker-char (or marker-char dired-marker-char)))
    (dired-mark-if
      (and (not (looking-at-p dired-re-dot))
	    (not (eolp))			; empty line
	    (when-let* ((fn (dired-get-filename t t))
                     (id (file-name-base fn))
                     (process (detached-get-process id)))
          (funcall predicate process)))
      "matching file")))

;;;;; Shell

;;;###autoload
(defun detached-shell (&optional buffer)
  "Launch a detached `shell'.

Optionally use provided BUFFER."
  (interactive)
  (if detached-shell-enabled
    (let* ((default-directory (if current-prefix-arg
                                (read-directory-name
		                          "Default directory: " default-directory default-directory
		                          t nil)
                                default-directory))
            (buffer (or buffer (if current-prefix-arg
                                 (get-buffer-create (generate-new-buffer-name "*detached shell*"))
                                 (get-buffer-create "*detached shell*")))))
      (with-current-buffer buffer
        (if (eq major-mode 'shell-mode)
          (select-window
            (display-buffer buffer detached-display-buffer-action))
          (with-detached-process
            :origin 'shell
            :process-type 'session
            :dtach-type 'session
            :name "detached shell"
            :command-transformer #'detached-command-list-transformer
            :body (shell buffer)))))
    (message "`detached-shell-enabled' is nil")))

(defun detached-shell-command ()
  "Start a detached process in `shell'."
  (interactive nil shell-mode)
  (if detached-shell-enabled
    (with-detached-process
      :origin 'shell
      :body (let ((comint-input-sender #'detached--shell-input-sender))
              (comint-send-input)))
    (message "`detached-shell-enabled' is nil")))

(defun detached-shell-command-attach (process)
  "Attach to a detached PROCESS command in `shell'."
  (interactive (list
                 (detached-select-process (lambda (candidate)
                                            (let ((process (cdr candidate)))
                                              (and (detached-process-running-p process)
                                                (detached-process-command-p process)
                                                (detached-process-current-host-p process))))))
    shell-mode)
  (if-let* ((detached-process-id (detached-process-id process))
             (comint-input-sender #'detached--shell-input-sender))
    (with-detached-process
      :process-mode 'attach
      :body (comint-send-input))
    (message "No active command to attach to on %s" (detached--get-host))))

(defun detached-shell-command-detach ()
  "Detach current process in `shell'."
  (interactive nil shell-mode)
  (when-let* ((is-attached detached-buffer-process)
               (shell-process (get-buffer-process (current-buffer))))
    (comint-simple-send shell-process "\C-\\")
    (detached--disable-in-buffer (detached-get-process
                                   (plist-get detached-buffer-process :id)))))

;;;;; Eshell

(defun detached-eshell-command ()
  "Start a detached process in `eshell'."
  (interactive nil eshell-mode)
  (with-detached-process
    :origin 'eshell
    :dispatcher nil
    :body (call-interactively #'eshell-send-input)))

(defun detached-eshell-attach (process)
  "Attach to a detached PROCESS command in `eshell'."
  (interactive (list
                 (detached-select-process (lambda (candidate)
                                            (let ((process (cdr candidate)))
                                              (and (detached-process-running-p process)
                                                (detached-process-command-p process)
                                                (detached-process-current-host-p process))))))
    eshell-mode)
  (if-let* ((detached-process-id (detached-process-id process))
             (dtach-command (detached--process-attach-cmd process :return-type 'string)))
    (cl-letf* (((symbol-function #'eshell-add-to-history) #'ignore))
      (let ((kill-ring nil))
        (eshell-kill-input))
      ;; Hide the input from the user
      (let ((begin (point))
             (end))
        (insert dtach-command)
        (setq end (point))
        (put-text-property begin end 'invisible t)
        (insert "\n"))
      ;; Enable detached mode
      (detached--set-buffer-process)
      (detached-mode)
      (call-interactively #'eshell-send-input))
    (message "No active command to attach to on %s" (detached--get-host))))

(defun detached-eshell-detach ()
  "Detach current `detached' process."
  (interactive nil eshell-mode)
  (when detached-buffer-process
    (when-let* ((process (and eshell-process-list (caar eshell-process-list)))
                 (dtach-process-p (string= (process-name process) "dtach")))
      (process-send-string process "\C-\\")
      (detached--disable-in-buffer (detached-get-process
                                     (plist-get detached-buffer-process :id))))))

;;;;; Database

;;;;; Context process

(defun detached-add-note-in-buffer ()
  "Add note to process in buffer."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (process-id (plist-get detached-buffer-process :id))
             (process (detached-get-process process-id)))
    (detached-update-process-note process)
    (message "No detached process in current context")))

(defun detached-copy-output-in-buffer ()
  "Copy process output in buffer."
  (interactive nil detached-mode)
  (if-let* ((process-id (plist-get detached-buffer-process :id))
             (process (detached-get-process process-id)))
    (detached-copy-process-output process)
    (message "No detached process in current context")))

(defun detached-copy-command-in-buffer ()
  "Copy process command in buffer."
  (interactive nil detached-mode)
  (if-let* ((process-id (plist-get detached-buffer-process :id))
             (process (detached-get-process process-id)))
    (detached-copy-process-command process)
    (message "No detached process in current context")))

(defun detached-switch-to-view ()
  "Switch to view of the current detached process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (process-id (plist-get detached-buffer-process :id))
             (process (detached-get-process process-id)))
    (if (eq 'view (plist-get detached-buffer-process :mode))
      (message "Already in view")
      (detached-view-process process))
    (message "No detached process in current context")))

(defun detached-switch-to-compile ()
  "Switch to compilation view of the current detached process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (process-id (plist-get detached-buffer-process :id))
             (process (detached-get-process process-id)))
    (if (eq 'compile (plist-get detached-buffer-process :mode))
      (message "Already in compile")
      (detached-compile-process process))
    (message "No detached process in current context")))

(defun detached-switch-to-attach ()
  "Switch to attach of the current detached process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (process-id (plist-get detached-buffer-process :id))
             (process (detached-get-process process-id)))
    (if (eq 'attach (plist-get detached-buffer-process :mode))
      (message "Already in attach")
      (detached-attach-process process))
    (message "No detached process in current context")))

(defun detached-switch-to-tail ()
  "Switch to tail of the current detached process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (process-id (plist-get detached-buffer-process :id))
             (process (detached-get-process process-id))
             (is-not-tail (not (eq 'tail (plist-get detached-buffer-process :mode)))))
    (detached-tail-process process)
    (message "No detached process in current context")))

;;;; Support functions

;;;;; Process

(defun detached--set-buffer-process ()
  "Set the buffer process variable."
  (let ((mode (pcase (detached--get-process-config :process-mode)
                ('create 'attach)
                ('attach 'attach)
                ('tail 'tail)
                ('view 'view)
                ('compile 'compile)
                ('note 'note)
                (_ 'other))))
    (setq detached-buffer-process `(:id ,detached-process-id :mode ,mode))))

(defun detached--get-process-directory (host)
  "Return process directory for HOST."
  (cond ((eq host 'local)
          (if (file-remote-p default-directory)
            ;; If requested a local directory, but default-directory
            ;; is on a remote machine fallback to local
            ;; detached-process-directory
            detached-process-directory
            detached-process-directory))
    ((eq host 'remote)
      (if-let ((remote-prefix (file-remote-p default-directory)))
        (with-connection-local-variables
          (concat remote-prefix detached-process-directory))
        detached-process-directory))
    ;; No host specified
    (t (if-let ((remote-prefix (file-remote-p default-directory)))
         (with-connection-local-variables
           (concat remote-prefix detached-process-directory))
         detached-process-directory))))

(defun detached--get-process-working-directory (host)
  "Return process working directory for HOST."
  (cond ((eq host 'local)
          (if (file-remote-p default-directory)
            ;; If requested a local directory, but default-directory
            ;; is on a remote machine fallback to local
            ;; detached-process-directory
            detached-process-directory
            default-directory))
    ((eq host 'remote)
      default-directory
      (if (file-remote-p default-directory)
        default-directory
        detached-process-directory))
    ;; No host specified
    (t default-directory)))

(cl-defun detached--process-create-cmd (process &key (return-type 'list))
  "Return command to create a `detached' PROCESS.

  Optionally specify the RETURN-TYPE."
  (with-connection-local-variables
    (let* ((return-string (eq return-type 'string))
            (command  (if (eq (detached-process-log-type process) 'terminal)
                        `(,detached-dtach-program
                           "-c" ,(detached-process-socket process :relative-path t)
                           "-z" "-r" "none" ,detached-process-shell "-c"
                           ,(if return-string
                              (format "\"%s\"" (detached--process-script-cmd process return-string))
                              (detached--process-script-cmd process return-string)))
                        `(,detached-dtach-program
                           "-c" ,(detached-process-socket process :relative-path t)
                           "-z" "-r" "none" ,detached-process-shell "-c"
                           ,(if return-string
                              (format "\"%s\"" (detached--process-tee-cmd process return-string))
                              (detached--process-tee-cmd process return-string))))))
      (if return-string
        (string-join command " ")
        command))))

(defun detached--process-script-cmd (process &optional quote)
  "Return script command for creating a PROCESS.

  Optionally QUOTE the command."
  (format "script --quiet --flush --return --log-out %s%s"
    (detached-process-log process :relative-path t)
    (if (eq 'command (detached-process-dtach-type process))
      (if quote
        (format " --command \\\"%s\\\"" (detached-process-command process))
        ;; TODO: Is it only quotes that needs to be escape or more is needed here?
        (format " --command \"%s\"" (string-replace "\"" "\\\"" (detached-process-command process))))
      "")))

(defun detached--process-tee-cmd (process &optional quote)
  "Return tee command for creating a PROCESS.

  Optionally QUOTE the command."
  (format "{ %s; } 2>&1 | tee %s"
    (if (eq 'command (detached-process-dtach-type process))
      (if quote
        (format "%s -c \\\"%s\\\""
          detached-process-shell
          (detached-process-command process))
        (format "%s -c \"%s\""
          detached-process-shell
          (detached-process-command process)))
      (detached-process-command process))
    (detached-process-log process :relative-path t)))

(cl-defun detached--process-attach-cmd (process &key (return-type 'list))
  "Return command to attach to PROCESS.

  Optionally specify the RETURN-TYPE."
  (with-connection-local-variables
    (let* ((socket (detached-process-socket process
                     :relative-path t))
            (command `(,detached-dtach-program "-a" ,socket)))
      (if (eq 'list return-type)
        command
        (string-join command " ")))))

(defun detached--process-tail-cmd (process)
  "Return tail command for tailing a PROCESS."
  (let* ((log (detached-process-log process
                :relative-path t)))
    (if detached-tail-context-limit
      `(,detached-tail-program "-F" "-n" ,(number-to-string detached-tail-context-limit) ,log)
      `(,detached-process-shell "-c" ,(format "%s %s; %s -F -n 0 %s"
                                        detached-cat-program log
                                        detached-tail-program log)))))

(defun detached--set-process-config (key value)
  "Set KEY to VALUE in process config."
  (setq detached--process-config
    (plist-put detached--process-config key value)))

(defun detached--get-process-config (key)
  "Get value of KEY in process config."
  (plist-get detached--process-config key))

(cl-defun detached--process-file (process &key extension (relative-path nil))
  "Return path to file with EXTENSION for PROCESS.

Make the path relative to the process host if RELATIVE-PATH is t."
  (let* ((file (expand-file-name (concat (detached-process-id process) extension)
                 (detached-process-directory process))))
    (if (and relative-path (detached-process-remote-p process))
      (string-remove-prefix (file-remote-p (detached-process-directory process)) file)
      file)))

(defun detached--create-process-id (command)
  "Return a unique id as a filename generated from COMMAND."
  (let* ((id-prefix (detached--command-to-filename command))
          (current-time (format-time-string "%Y%m%dT%H%M%S" (current-time)))
          (revision 0)
          (id (concat id-prefix "_"
                current-time "_"
                (number-to-string revision))))
    (while (detached-get-process id)
      (setq revision (1+ revision))
      (setq id (concat id-prefix "_" (number-to-string revision))))
    id))

(defun detached--command-to-filename (command)
  "Convert COMMAND to a string which can be used as filename."
  (let ((filename (downcase command)))
    (setq filename (string-trim filename))
    (setq filename (replace-regexp-in-string " " "_" filename))
    (setq filename (replace-regexp-in-string "[^a-z0-9_]" "" filename))
    (setq filename (truncate-string-to-width filename detached-identifier-command-length))
    filename))

(defun detached--set-process-end-time (process)
  "Set the PROCESS end-time."
  (detached--async-file-modification-time
    (detached-process-log process)
    (lambda (end-time)
      (when detached-debug
        (message "`detached' [set] process end time: %s"
          (detached-process-id process)))
      (detached--db-update-process-value
        :id (detached-process-id process)
        :key "end_time"
        :value end-time))))

(defun detached--set-process-exit-code (process)
  "Parse PROCESS log and set its exit code.

The default value is 0 if no exit code is found in the log."
  (when detached-debug (message "`detached' [set] exit code"))
  (if (string= "text" (detached-process-log-type process))
    (detached--db-update-process-value
      :id (detached-process-id process)
      :key "exit_code"
      :value 0)
    (detached--async-get-file-content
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
          (detached--db-update-process-value
            :id (detached-process-id process)
            :key "exit_code"
            :value exit-code))))))

(defun detached--output-hide-script-output (process)
  "Hide script output from PROCESS."
  (when (eq 'terminal (detached-process-log-type process))
    ;; Remove header
    (save-excursion
      (goto-char (point-min))
      (delete-region (point) (progn (forward-line 1) (point))))

    (when (equal "terminated" (detached-process-status process))
      ;; Remove footer
      (save-excursion
        (goto-char (point-max))
        (delete-region (point) (progn (forward-line -2) (point)))))))

(defun detached--get-filename-process (filename)
  "Return FILENAME's process."
  (detached-get-process (file-name-base filename)))

(defun detached--get-host ()
  "Return the name of the host."
  (or (file-remote-p default-directory 'host)
    (system-name)))

;;;;; Comint

(defun detached--comint-redraw-prompt ()
  "Redraw the prompt if that is the last thing shown in process output."
  (when-let* ((regexp comint-prompt-regexp)
               (process-id detached-process-id)
               (process (detached-get-process process-id))
               (is-attaching (eq 'attach (plist-get detached--process-config :process-mode)))
               (is-session (detached-process-session-p process))
               (buffer (current-buffer)))
    (with-temp-buffer
      (insert-file-contents-literally (detached-process-log process))
      (goto-char (point-max))
      (when (string-match regexp (car (last (split-string (thing-at-point 'line) "\n"))))
        (with-current-buffer buffer
          (comint-send-input nil t)
          ;; Sleep to make sure the commands are executed in serial
          (sleep-for 0.1)
          (comint-clear-buffer))))))

(defun detached--comint-no-echo ()
  "Avoid having echo of input shown in current comint buffer."
  (when-let* ((process-id detached-process-id)
               (process (detached-get-process process-id))
               (is-session (detached-process-session-p process)))
    (setq comint-process-echoes t)))

(defun detached--comint-save-history-on-kill ()
  "Add hook to save history when killing current buffer."
  (add-hook 'kill-buffer-hook #'detached--comint-save-history 0 t))

(defun detached--comint-write-history (process)
  "Write PROCESS history to file."
  ;; TODO: Rewrite to use async functionality
  (when-let* ((is-session (detached-process-session-p process))
               (history-is-set (detached-process-history process))
               (hist-file-exists (file-exists-p (detached-process-hist process)))
               (count (detached-process-number-of-input process))
               (separator comint-input-ring-separator)
               (has-input (> count 0))
               (full-history
                 ;; Extract full process history
                 (with-temp-buffer
                   (insert-file-contents-literally (detached-process-hist process))
                   (split-string (buffer-string) separator t)))
               ;; Extract partial process history
               (partial-history (seq-reverse (seq-take (seq-reverse full-history) count))))

    ;; Append to history file
    (with-temp-buffer
      (insert (string-join partial-history separator))
      (insert "\n")
      (append-to-file (point-min) (point-max) (detached-process-history process)))

    ;; Remove session history
    (delete-file (detached-process-hist process))))

(defun detached--comint-save-history ()
  "Save history from current `comint' process."
  (let* ((ring comint-input-ring)
          (index (ring-length ring))
          (count detached--buffer-history-count)
          (partial-history-file comint-input-ring-file-name)
          (process-id (plist-get detached-buffer-process :id))
          (process (and detached-buffer-process (detached-get-process process-id))))

    ;; Write partial history to comint history file
    (when (and (or (not process) (not (detached-process-session-p process)))
            comint-input-ring-file-name)
      (with-temp-buffer
        (while (> count 0)
          (setq count (1- count))
          (insert (ring-ref ring (+ index count)) comint-input-ring-separator))
        (append-to-file (point-min) (point-max) partial-history-file)))))

(defun detached--comint-set-history ()
  "Set process history if process is a session."
  (when-let* ((process (detached-get-process detached-process-id))
               (is-session (detached-process-session-p process))
               ;; TODO: Create a customizable list of allowed origins
               ;; The reason for this is that we want to avoid
               ;; processes like ob-shell to write to the history even
               ;; though that is a session
               (is-allowed (member (detached-process-origin process)
                             '(shell))))
    (sqlite-execute detached--db-connection
      "UPDATE processes SET history = CASE WHEN history IS NULL THEN ? ELSE history END WHERE ID = ?;"
      `(,comint-input-ring-file-name ,(detached-process-id process)))))

;;;;; Shell

(defun detached--shell-input-sender (proc string)
  "Create a `detached' process based on STRING and send to PROC."
  (with-connection-local-variables
    (if (eq 'attach (detached--get-process-config :process-mode))
      ;; Attach
      (let* ((process (detached-get-process detached-process-id))
              (dtach-command (detached--process-attach-cmd process :return-type 'string)))
        (setq string dtach-command))
      ;; Create
      (let* ((process (detached-create-process string))
              (dtach-command (detached--process-create-cmd process :return-type 'string)))
        (setq detached-process-id (detached-process-id process))
        (setq string dtach-command)))
    (detached--set-buffer-process)
    (detached-mode)
    (comint-simple-send proc string)))

(defun detached--shell-update-working-directory (fn &rest args)
  "Update working directory if in a detached session before calling FN with ARGS."
  (when-let* ((process-id (plist-get detached-buffer-process :id))
               (process (detached-get-process process-id))
               (is-session (detached-process-session-p process)))
    (detached--db-update-process-value :id process-id
      :key "working_directory"
      :value (expand-file-name
               (file-name-as-directory (car args)))))
  (apply fn args))

(defun detached--shell-override-history (orig-fun &rest args)
  "Disable shell history before calling ORIG-FUN with ARGS.

To avoid having the shell history being cluttered with dtach commands
the `comint-input-ring' is used instead to the record the history."
  (if detached-shell-enabled
    (cl-letf (((getenv "HISTFILE") ""))
      (apply (if (called-interactively-p 'any)
               #'funcall-interactively #'funcall)
        orig-fun
        args))
    (apply (if (called-interactively-p 'any)
             #'funcall-interactively #'funcall)
      orig-fun
      args)))

;;;;; Monitoring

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
            (detached--db-delete-process :id (detached-process-id process)))
    (detached--get-processes-in-process-directory directory)))

(defun detached--determine-process-status (process files)
  "Determine the status of PROCESS based on FILES in directory."
  (cond ((member (concat (detached-process-id process) ".socket") files)
          'running)
    ((member (concat (detached-process-id process) ".detached") files)
      'terminated)
    (t 'deleted)))

(defun detached--sync-single-process (process files)
  "Sync PROCESS with database based on FILES."
  (let ((status (detached--determine-process-status process files)))
    (pcase status
      ('deleted
        (detached--db-delete-process :id (detached-process-id process)))
      ('running
        (detached--update-to-running process))
      ('terminated
        (detached--terminate-process process)))))

(defun detached--update-to-running (process)
  "Update PROCESS status to running if not already."
  (unless (string= "running" (detached-process-status process))
    (when detached-debug (message "`detached' [update] to running: %s" (detached-process-id process)))
    (detached--db-update-process-value
      :id (detached-process-id process)
      :key "status"
      :value "running")))

(defun detached--async-path-exists-p (path callback)
  "Check if PATH exists asynchronously and call CALLBACK with result.
PATH should be a full path (local or remote).
For remote paths (e.g., /ssh:host:/path), the remote connection info
 is extracted.
For local paths, `default-directory' is used as-is.
CALLBACK is called with t if the path exists, nil otherwise."
  (when detached-debug (message "`detached' [async] path exists: %s" path))
  (let* ((parsed-path (file-remote-p path 'localname 'never))
          (default-directory (if parsed-path
                               (file-remote-p path nil 'never)  ; Extract /ssh:host: part
                               default-directory))
          (local-path (or parsed-path path))  ; Use local part for remote, full path for local
          (process (start-file-process
                     "detached-core-path-exists-check"
                     nil
                     "test" "-e" local-path)))
    (set-process-sentinel
      process
      (lambda (proc _event)
        (when (memq (process-status proc) '(exit signal))
          (let ((exit-code (process-exit-status proc)))
            (funcall callback (zerop exit-code))))))
    process))

(defun detached--async-delete-file (file callback)
  "Delete FILE asynchronously and call CALLBACK if successful.
CALLBACK is called with no arguments only if the deletion
succeeds (exit code 0).
Works with local and TRAMP paths."
  (let* ((default-directory (file-name-directory file))
          (process (start-file-process
                     "detached-core-delete-file"
                     nil
                     "rm"
                     (file-remote-p file 'localname 'never))))
    (set-process-sentinel
      process
      (lambda (proc _event)
        (when (memq (process-status proc) '(exit signal))
          (let ((exit-code (process-exit-status proc)))
            (when (zerop exit-code)
              (funcall callback))))))
    process))

(defun detached--async-get-file-content (file callback)
  "Get content of FILE into asynchronously and call CALLBACK.
CALLBACK is called with the content, or nil on error.
Works with local and TRAMP paths."
  (let* ((temp-buffer (generate-new-buffer " *detached-core-insert-file*"))
          (process (start-file-process
                     "detached-core-insert-file"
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

(defun detached--async-append-to-file (content file callback)
  "Append CONTENT to FILE asynchronously and call CALLBACK when done.
CALLBACK is called with t on success, or nil on error.
Works with local and TRAMP paths."
  (let* ((temp-buffer (generate-new-buffer " *detached-core-append-file*"))
          (default-directory (file-name-directory file))
          (local-file (if (file-remote-p file)
                        (file-remote-p file 'localname)
                        file))
          ;; Use shell-quote-argument to properly escape all special chars
          (command (format "printf '%%s' %s >> %s"
                     (shell-quote-argument content)
                     (shell-quote-argument local-file)))
          (process (start-file-process-shell-command
                     "detached-core-append-file"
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

(defun detached--async-list-files (directory callback &optional predicate)
  "List files in DIRECTORY asynchronously and call CALLBACK with results.
CALLBACK is called with a list of filenames (strings) in the directory.
PREDICATE is an optional function that takes a filename and returns non-nil
to include it in the results. If nil, all files are included.
Works with local and TRAMP paths."
  (let* ((default-directory (file-name-directory directory))
          (buffer (generate-new-buffer " *detached-core-list-files*"))
          (local-directory-name (if (file-remote-p directory)
                                  (file-remote-p directory 'localname 'never)
                                  directory))
          (process (start-file-process
                     "detached-core-list-files"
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

(defun detached--async-file-modification-time (filename callback)
  "Get modification time of FILENAME asynchronously and call CALLBACK with result."
  (let* ((default-directory (file-name-directory filename))
          (buffer (generate-new-buffer " *detached-file-modification-time*"))
          ;; ls -n is more portable
          (process (start-file-process
                     "detached-core-file-modification-time"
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

(defun detached--get-directory-host (directory)
  "Return the host of the DIRECTORY."
  (or (file-remote-p directory) "localhost"))

(defun detached--is-connected-to-host-p (host)
  "Return t if there is a connection to HOST."
  (or (string= "localhost" host)
    (file-remote-p host nil 'connected)))

(defun detached--tramp-post-process-creation (proc vec)
  "Run after a TRAMP connection has been established to PROC use VEC."
  (if (seq-some (lambda (pattern)
                  (string-match-p pattern (process-name proc)))
        detached-process-ignored-names)
    (when detached-debug (message "detached [tramp] ignored process opened with args:%s, %s" proc vec))
    (when detached-debug (message "`detached' [tramp] connection opened with args:%s, %s" proc vec))
    (let ((host (concat "/" (tramp-file-name-method vec) ":"
                  ;; TODO: Look into making this correct for all use-cases
                  (when (tramp-file-name-user vec) (concat (tramp-file-name-user vec) "@"))
                  (tramp-file-name-host vec)
                  ":")))
      (detached--monitor-host host))))

(defun detached--monitored-hosts ()
  "Return all hosts that are monitored."
  (thread-last detached--monitored-directories
    (seq-map #'car)
    (seq-map #'detached--get-directory-host)
    (seq-uniq)))

(defun detached--initialize-remote-connections ()
  "Initialize connections to remote hosts."
  ;; TODO: Consider renaming or deleting this function
  (thread-last (detached-get-processes)
    (seq-map #'detached-process-directory)
    (seq-uniq)
    (seq-filter #'file-remote-p)
    (seq-do #'detached--connect-to-host)))

(defun detached--get-processes-in-process-directory (process-directory)
  "Return all the processes in PROCESS-DIRECTORY."
  (seq-filter (lambda (it)
                (string= process-directory (detached-process-directory it)))
    (detached-get-processes)))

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
      ;; TODO: Consider wrapping this in a ignore-errors
      (push
        `(,directory . ,(file-notify-add-watch directory
                          '(change)
                          #'detached--monitor-handler))
        detached--monitored-directories)
      ;; TODO: Debug this one
      (detached--sync-directory directory))))

(defun detached--get-host-process-directories (host)
  "Return process directories on HOST."
  (thread-last (detached-get-process-directories)
    (seq-filter (lambda (it) (string= (detached--get-directory-host it)
                               host)))))

(defun detached--sync-database-with-host (host)
  "Synchronize the process directories on HOST with the database."
  ;; We need to delay the synchronization for remote hosts because at this point TRAMP has not finalized the initialization.
  ;; TODO: Investigate if this is still necessary after improving the rest of the code
  (cond
    ;; Localhost: sync immediately without delay
    ((string= host "localhost")
      (seq-do #'detached--sync-directory (detached--get-host-process-directories host)))
    ;; Remote host: check if timer already scheduled
    ((alist-get host detached--host-sync-timers nil nil #'string=)
      (message "Skipping sync for host %s - timer already scheduled" host))
    ;; Remote host: schedule delayed sync
    (t
      (let* ((tramp-initialization-delay 3)
              (timer (run-at-time tramp-initialization-delay nil
                       (lambda ()
                         ;; Remove from pending list when sync completes
                         (setq detached--host-sync-timers
                           (assoc-delete-all host detached--host-sync-timers))
                         (seq-do #'detached--sync-directory (detached--get-host-process-directories host))))))
        ;; Store the timer in the alist
        (push (cons host timer) detached--host-sync-timers)))))

(defun detached--create-process-validator (process)
  "Create a function to validate PROCESS.

It can take some time for a dtach socket to be created.  Therefore all
processes are created with status initialized.  This function creates a
function to verify that a process was started correctly.  If the
process is missing its deleted from the database."
  (run-with-timer detached-dtach-socket-creation-delay
    nil
    (lambda ()
      (when detached-debug
        (message "`detached' [validator] running for process: %s" (detached-process-id process)))
      (detached--async-path-exists-p (detached-process-log process)
        (lambda (log-exists)
          (if-let* ((log-missing-p (not log-exists)))
            (progn
              (when detached-debug
                (message "`detached' [validator] deleting process: %s" (detached-process-id process)))
              (detached--db-delete-process :id (detached-process-id process)))
            (detached--async-path-exists-p (detached-process-socket process)
              (lambda (socket-exists)
                (when detached-debug
                  (message "`detached' [validator] checking if socket exist for process: %s" (detached-process-id process)))
                (let ((has-socket socket-exists)
                       (is-initialized (string= "initialized" (detached-process-status process))))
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
                      (detached--db-update-process-value :id (detached-process-id process)
                        :key "status"
                        :value "running"))
                    (when detached-debug
                      (message "`detached' [validator] didn't update the status of the process: %s"
                        (detached-process-id process)))))))))))))

(defun detached--terminate-process (process)
  "PROCESS has been terminated."
  (if (string= "terminated"
        (detached--db-get-process-value
          :id (detached-process-id process)
          :key "status"))
    (when detached-debug
      (message "`detached' [terminated] process already terminated: %s"
        (detached-process-id process)))

    ;; Update the process
    (detached--db-update-process-value
      :id (detached-process-id process)
      :key "status"
      :value "terminated")
    (detached--set-process-exit-code process)
    (detached--set-process-end-time process)

    ;; Update database
    ;; TODO: Is this still needed?
    (setq process (detached-get-process (detached-process-id process)))

    ;; Write history
    (detached--comint-write-history process)

    ;; Shutdown tail processes
    (detached--terminate-tail-process process)

    ;; Disable in specific buffers
    (detached--disable-in-buffer process)

    ;; Notification
    (funcall detached-notification-function process)))

(defun detached--disable-in-buffer (process)
  "Disable detached in PROCESS's attached buffer."
  (when-let* ((disable-modes '(shell-mode eshell-mode))
               (is-command (detached-process-command-p process))
               (attached-buffer (detached-process-buffer process 'attach)))
    (with-current-buffer attached-buffer
      (when (memq major-mode disable-modes)
        (setq detached-buffer-process nil)
        (detached-mode -1)))))

(defun detached--terminate-tail-process (process)
  "Terminate any tail buffer of PROCESS."
  (when-let ((buffer (detached-process-buffer process 'tail)))
    (with-current-buffer
      (kill-process (get-buffer-process (current-buffer))))))

(defun detached--tramp-connection-closed (process-directory)
  "The TRAMP connection to PROCESS-DIRECTORY has been closed."
  (setq detached--monitored-directories
    (assoc-delete-all process-directory detached--monitored-directories #'string=)))

(defun detached--monitor-handler (event)
  "Act on EVENT in a detached process directory."
  (when detached-debug (message "`detached' [monitor] entered with event: %s" event))
  (pcase-let* ((`(,_descriptor ,action ,file) event)
                (extension (file-name-extension file))
                (process-directory (file-name-directory file))
                (process-id (file-name-base file)))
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
            (when-let ((process (detached-get-process process-id)))
              (when detached-debug
                (message "`detached' [monitor] process terminated: %s" process-id))
              (detached--terminate-process process)))

          ;; Detached file deleted - process is deleted
          ("detached"
            (when detached-debug (message "`detached' [monitor] process deleted: %s" process-id))
            (detached--db-delete-process :id process-id))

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
            (detached--db-update-process-value :id process-id
              :key "status"
              :value "running"))
          ("socket"
            (when detached-debug
              (message "`detached' [monitor] process socket created: %s" process-id)))
          (_
            (when detached-debug
              (message "`detached' [monitor] unknown file created: %s (extension %s)" file extension))))))))

;;;;; Database

(cl-defun detached--db-add-process (&key id
                                     origin
                                     command
                                     type
                                     log-type
                                     dtach-type
                                     directory
                                     working-directory
                                     name
                                     note-id
                                     attach
                                     start-time
                                     end-time
                                     status
                                     exit-code
                                     history
                                     number-of-input
                                     metadata-id)
  "Add a process to the detached database.

ID is the ID of the process.
ORIGIN is the identifier of the process origin.
COMMAND is the command of the process.
TYPE is the type of the process.
LOG-TYPE is the type of the log.
DTACH-TYPE is the type of dtach (session or command).
DIRECTORY is where the process .socket and .log resides.
WORKING-DIRECTORY is the directory where the process runs.
NAME is the an alternative name of the process instead of its command.
NOTE-ID is an id to a user defined note about the process.
ATTACH is the function to use when attaching to the process.
START-TIME is the time the process started.
END-TIME is the time the process ended.
STATUS is the state of the process.
EXIT-CODE is the exit code of the process.
HISTORY is the history of the process.
NUMBER-OF-INPUT is the number of inputs the process has received.
METADATA-ID is an ID to additional information about the process."
  (let ((rows '("id" "origin" "command" "type" "log_type" "dtach_type"
                 "directory" "working_directory" "name" "note_id"
                 "attach" "start_time" "end_time" "status" "exit_code"
                 "history" "number_of_input" "metadata_id")))
    (sqlite-execute detached--db-connection
      (format "INSERT INTO processes (%s) VALUES (%s);"
        (string-join rows ", ")
        (string-join (make-list (length rows) "?") ", "))
      `(,id ,origin ,command ,type ,log-type ,dtach-type
         ,directory ,working-directory ,name ,note-id
         ,attach ,start-time ,end-time ,status ,exit-code
         ,history ,number-of-input ,metadata-id))))

(cl-defun detached--db-delete-process (&key id)
  "Delete the process with ID.

Also delete its metadata and notes from the corresponding tables."
  (when detached-debug (message "`detached' [db] delete process: %s" id))
  (let ((process (detached-get-process id)))
    (sqlite-execute detached--db-connection
      "DELETE FROM processes WHERE id = ?;"
      `(,id))
    (sqlite-execute detached--db-connection
      "DELETE FROM notes WHERE id = ?;"
      `(,(plist-get process :note-id)))
    (sqlite-execute detached--db-connection
      "DELETE FROM metadatas WHERE id = ?;"
      `(,(plist-get process :metadata-id)))))

(cl-defun detached--db-update-process-value (&key id key value)
  "Update the value of KEY to VALUE for the process with ID."
  (sqlite-execute detached--db-connection
    (format "UPDATE processes SET %s = ? WHERE id = ?;"
      key)
    `(,value ,id)))

(cl-defun detached--db-get-process-value (&key id key)
  "Get the value of KEY for the process with ID."
  (caar (sqlite-select detached--db-connection
          (format "SELECT %s FROM processes WHERE id = ?;"
            key)
          `(,id))))

(defun detached-get-process-directories ()
  "Return a list of all process directories."
  (thread-last (sqlite-select detached--db-connection
                 "SELECT DISTINCT directory FROM processes;")
    (seq-map #'car)))

(defun detached--db-process-to-plist (process)
  "Parse a PROCESS list into a property list."
  (pcase-let* ((`(,id ,origin ,command ,type ,log-type ,dtach-type
                   ,directory ,working-directory ,name
                   ,note-id ,attach ,start-time ,end-time
                   ,status ,exit-code ,history ,number-of-input ,metadata-id)
                 process))
    `(:id ,id
       :origin ,origin
       :command ,command
       :type ,type
       :log-type ,log-type
       :dtach-type ,dtach-type
       :directory ,directory
       :working-directory ,working-directory
       :name ,name
       :note-id ,note-id
       :attach ,attach
       :start-time ,start-time
       :end-time ,end-time
       :status ,status
       :exit-code ,exit-code
       :history ,history
       :number-of-input ,number-of-input
       :metadata-id ,metadata-id)))

(defun detached--db-add-note (content mode)
  "Add a note with CONTENT and MODE to the detached database."
  (let ((id (detached--db-new-id "notes")))
    (sqlite-execute detached--db-connection
      "INSERT INTO notes (id, content, mode) VALUES (?, ?, ?);"
      (list id
        content
        (symbol-name mode)))
    id))

(defun detached--db-get-note (id)
  "Retrieve a note from the database by ID."
  (pcase-let* ((`((,id ,content ,mode))
                 (sqlite-execute detached--db-connection
                   "SELECT * FROM notes WHERE id = ?;"
                   (list id))))
    `(:id ,id :content ,content :mode ,(intern mode))))

(cl-defun detached--db-update-note (&key id content)
  "Update the CONTENT of note with ID."
  (sqlite-execute detached--db-connection
    "UPDATE notes SET content = ? WHERE id = ?;"
    `(,content ,id)))

(defun detached--db-add-metadata (content)
  "Add metadata CONTENT to the detached database."
  (let* ((id (detached--db-new-id "metadatas")))
    (sqlite-execute detached--db-connection
      "INSERT INTO metadatas (id, content) VALUES (?, ?);"
      (list id
        (prin1-to-string content)))
    id))

(defun detached--db-get-metadata (id)
  "Retrieve metadata from the database by ID."
  (pcase-let* ((`((,id ,content))
                 (sqlite-select detached--db-connection
                   "SELECT * FROM metadatas WHERE id = ?;"
                   (list id))))
    `(:id ,id :content ,(read content))))

(defun detached--db-new-id (table)
  "Return a new unique id for TABLE based on existing ids in the database."
  (if-let ((max-id
             (caar
               (sqlite-select
                 detached--db-connection
                 (string-join `("SELECT MAX(id)"
                                 ,(concat "FROM " table))
                   "\n")))))
    (1+ max-id)
    0))

;;;;; Dired

(defun detached--dired-remove-overlays ()
  "Remove detached overlays in `dired' buffer."
  (remove-overlays (point-min)
    (point-max)
    'detached
    t))

(defun detached--dired-info ()
  "Enable detached info in `dired' buffer using overlays."
  ;; Remove any existing overlays
  (detached--dired-remove-overlays)

  ;; Hide everything except log files
  (dired-mark-if
    (if (looking-at-p dired-re-dot)
      t
      (and (not (eolp))			; empty line
	    (let ((fn (dired-get-filename t t)))
	      (and fn (not (string-match-p ".*\.detached" fn))))))
    nil)
  (dired-do-kill-lines nil "")

  ;; Alter display of filenames
  (let ((candidates (detached--process-candidates (detached-get-processes))))
    (goto-char (point-min))
    (let ((text-property nil))
      (while (setq text-property (text-property-search-forward 'dired-filename))
        (when-let* ((filename (dired-get-filename 'no-dir t))
                     (extension (file-name-extension filename))
                     (is-log (string-match "detached" extension)))
          (let* ((beg (prop-match-beginning text-property))
                  (end (prop-match-end text-property))
                  (overlay (make-overlay beg end))
                  (id (file-name-base filename))
                  (name (thread-last candidates
                          (seq-find (lambda (it)
                                      (string-equal (detached-process-id (cdr it)) id)))
                          (car))))
            (overlay-put overlay 'detached t)
            (overlay-put overlay 'detached-process-id id)
            (overlay-put overlay 'display (concat name (detached--process-annotation-info name)))))))))

;;;;; Eshell

(defun detached--eshell-parse-arguments (fn &rest args)
  "Override FN parser and ARGS.

  Replace the output with `detached' generated command."
  (if detached--process-config
    (let* ((command (buffer-substring-no-properties
			          eshell-last-output-end (1- (point))))
            (process (detached-create-process command))
            (detached-process-id (detached-process-id process))
            (dtach-command (detached--process-create-cmd process :return-type 'list)))
      (detached--set-buffer-process)
      (detached-mode)
      dtach-command)
    (apply fn args)))

;;;;; Completion/Annotation

(defun detached--note-title-str (process)
  "Return string for the PROCESS note title.
Removes leading '*' or '#' characters followed by spaces."
  (let* ((note (detached-process-note process))
          (content (plist-get note :content)))
    (when content
      (string-trim (replace-regexp-in-string "^[*#]*\\s-*" "" (car (split-string content "\n")))))))

(defun detached--status-str (process)
  "Return string if PROCESS has failed."
  (pcase (detached-process-status process)
    ("terminated" (if (= (detached-process-exit-code process) 0)
                    ""
                    "!"))
    ("running" "*")
    (_ "")))

(defun detached--creation-str (process)
  "Return PROCESS's creation time."
  (format-time-string
    "%b %d %H:%M"
    (detached-process-start-time process)))

(defun detached--duration-str (process)
  "Return PROCESS's duration time."
  (let* ((duration (round (detached-process-duration process)))
          (hours (/ duration 3600))
          (minutes (/ (mod duration 3600) 60))
          (seconds (mod duration 60)))
    (cond ((> duration (* 60 60)) (format "%sh %sm %ss" hours minutes seconds))
      ((> duration 60) (format "%sm %ss" minutes seconds))
      (t (format "%ss" seconds)))))

(defun detached--command-str (process max-length)
  "Return PROCESS's command as a string restrict it to MAX-LENGTH."
  (let ((command (detached-process-identifier process)))
    (if (<= (length command) max-length)
      (truncate-string-to-width
        command
        max-length
        0 ?\s)
      (concat (substring (detached-process-identifier process) 0 (- max-length 3)) "..."))))

(defun detached--process-candidates (processes)
  "Return an alist of PROCESSES candidates."
  (when processes
    (setq detached--annotation-widths
      (detached--annotation-widths processes detached-annotation-format))
    (let ((command-length
            (thread-last processes
              (seq-map #'detached-process-identifier)
              (seq-map #'length)
              (seq-max)
              (min (plist-get detached-command-format :width)))))
      (let ((command-fun (plist-get detached-command-format :function)))
        (setq detached--process-candidates
          (thread-last processes
            (seq-map (lambda (it)
                       `(,(apply command-fun `(,it ,command-length))
                          . ,it)))
            (detached--process-deduplicate)
            (seq-map (lambda (it)
                       `(,(concat (car it)
                            (make-string (plist-get detached-command-format :padding) ?\s))
                          . ,(cdr it))))))))))

(defun detached--process-annotation-info (item)
  "Associate ITEM to a process and return ts annotation."
  (let ((process (cdr (assoc item detached--process-candidates))))
    (string-join
      (cl-loop for annotation in detached-annotation-format
        collect (let ((str (funcall (plist-get annotation :function) process))
                       (width (alist-get (plist-get annotation :function) detached--annotation-widths)))
                  (when (> width 0)
                    (concat
                      (truncate-string-to-width
                        (propertize str 'face (plist-get annotation :face))
                        width
                        0 ?\s)
                      (make-string (plist-get annotation :padding) ?\s)))))
      "")))

(defun detached--decode-process (item)
  "Return the process associated with ITEM."
  (cdr (assoc item detached--process-candidates)))

(defun detached--process-deduplicate (processes)
  "Make car of PROCESSES unique by adding an identifier to it."
  (let* ((ht (make-hash-table :test #'equal :size (length processes)))
          (occurences
            (thread-last processes
              (seq-group-by #'car)
              (seq-map (lambda (it) (seq-length (cdr it))))
              (seq-max)))
          (identifier-width (if (> occurences 1)
                              (+ (length (number-to-string occurences)) 3)
                              0))
          (reverse-processes (seq-reverse processes)))
    (dolist (process reverse-processes)
      (if-let (count (gethash (car process) ht))
        (setcar process (format "%s%s" (car process)
                          (truncate-string-to-width
                            (propertize (format " (%s)" (puthash (car process) (1+ count) ht))
                              'face 'detached-identifier-face)
                            identifier-width 0 ?\s)))
        (puthash (car process) 0 ht)
        (setcar process (format "%s%s" (car process) (make-string identifier-width ?\s)))))
    (seq-reverse reverse-processes)))

(defun detached--annotation-widths (processes annotation-format)
  "Return widths for ANNOTATION-FORMAT based on PROCESSES."
  (seq-map (lambda (it) (detached--annotation-width processes it)) annotation-format))

(defun detached--annotation-width (processes annotation)
  "Determine width for ANNOTATION based on PROCESSES."
  (let ((annotation-fun (plist-get annotation :function))
         (width (plist-get annotation :width)))
    `(,annotation-fun .
       ,(thread-last processes
          (seq-map annotation-fun)
          (seq-map #'length)
          (seq-max)
          (min width)))))

;;;;; Other

(defun detached--enable-in-buffer ()
  "Function to conditionally enable `detached-mode' in current buffer."
  (when detached-process-id
    (detached-mode)
    (detached--set-buffer-process)))

(defun detached--generate-metadata ()
  "Return an alist of process's metadata."
  (seq-map (lambda (annotator)
             (let ((name (car annotator))
                    (func (cdr annotator)))
               `(,name . ,(funcall func))))
    detached-metadata-annotators))

;;;; Modes

;;;;; Major modes

;;;###autoload
(define-derived-mode detached-output-mode special-mode "Detached"
  "Major mode for detached process output."
  (let ((buffer-read-only nil))
    (comint-carriage-motion (point-min) (point-max))
    (ansi-color-apply-on-region (point-min) (point-max))
    (when-let* ((process (or (when-let* ((id detached-process-id))
                               (detached-get-process id))
                           (detached--get-filename-process
                             (buffer-file-name)))))
      (detached--output-hide-script-output process))
    (set-buffer-modified-p nil))
  (setq buffer-read-only t))

;;;;; Minor modes

(defvar detached-mode-map
  (let ((map (make-sparse-keymap)))
	map)
  "Keymap for `detached-mode'.")

;;;###autoload
(define-minor-mode detached-mode
  "Minor mode which is enabled when the process is `detached'."
  :lighter " Detached"
  :keymap (let ((map (make-sparse-keymap)))
			map))

;;;###autoload
(define-minor-mode detached-dired-info-mode
  "Minor mode to alter the display and commands for `dired' mode."
  :keymap (let ((map (make-sparse-keymap)))
			map)
  (if detached-dired-info-mode
    (progn
      (add-hook 'dired-before-readin-hook #'detached--dired-remove-overlays nil t)
      (add-hook 'dired-after-readin-hook #'detached--dired-info nil t)
      (detached--dired-info))
    (remove-hook 'dired-before-readin-hook #'detached--dired-remove-overlays t)
    (remove-hook 'dired-after-readin-hook #'detached--dired-info t)
    (detached--dired-remove-overlays)
    (dired-revert)))

;; WIP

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

(provide 'detached)

;;; detached.el ends here
