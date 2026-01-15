;;; detached.el --- A package which implements support for detached processes -*- lexical-binding: t; -*-

;; Copyright (C) 2020-2025  Free Software Foundation, Inc.

;; Author: Niklas Eklund <niklas.eklund@posteo.net>
;; Maintainer: detached.el Development <~niklaseklund/detached.el@lists.sr.ht>
;; URL: https://sr.ht/~niklaseklund/detached.el/
;; Version: 1.0.0
;; Package-Requires: ((emacs "30.1"))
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

(require 'detached-db)
(require 'detached-monitor)
(require 'detached-org)
(require 'detached-ui)
(require 'ansi-color)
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

(defcustom detached-uuidgen-program "uuidgen"
  "The program to use for generating UUIDs."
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

(defcustom detached-dtach-socket-creation-delay 1.0
  "A maximum delay, in seconds, that is reasonable for dtach socket creation."
  :type 'float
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

(defcustom detached-metadata-collectors nil
  "A list of functions to collect input metadata.
Each function should accept one argument: INPUT-ID.
The function is responsible for calling
`detached-add-metadata' to register metadata."
  :type '(repeat function)
  :group 'detached)

(defcustom detached-process-ignored-names
  '("\\`gio\\'"
     "\\`detached-async")
  "List of regular expressions matching process names to ignore.

When the advices runs, process names matching
any of these patterns will not be detached.  This is useful for internal
processes that should not be intercepted by detached."
  :type '(repeat regexp)
  :group 'detached)

(defcustom detached-debug-level 'error
  "The current debug verbosity level.
Possible values are error,  warn,  info, or  debug."
  :type 'symbol
  :group 'detached)

(defcustom detached-monitor-update-interval 5
  "Interval in seconds for the idle timer to monitor update."
  :type 'number
  :group 'detached)

(defcustom detached-note-major-mode 'text-mode
  "Major mode to use for detached notes."
  :type 'symbol
  :group 'detached)

(defcustom detached-after-add-input-output-hook nil
  "Hook run after adding input-output.
Each function is called with INPUT-ID as argument."
  :type 'hook
  :group 'detached)

;;;;; Public

(defvar detached-process-id nil
  "The value is the id of the detached process.")

(defvar-local detached-buffer-process nil
  "If non-nil contains the id of the attached process.")

;;;;; Private

(defvar detached--process-config nil
  "The configuration for the detached process.")

(defvar-local detached--buffer-history-count 0
  "The history count in the current buffer.")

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
  :attach - The attach function of the process (symbol).
  :output-parser-fn - The parser function for the output (symbol).
  :command-transformer - The command transformer function.
  :condition - The condition to evaluate the body (t or nil).
  :body - The body to evaluate."
  (let* ((origin (plist-get args :origin))
          (name (plist-get args :name))
          (process-mode (or (plist-get args :process-mode) (quote 'create)))
          (process-type (or (plist-get args :process-type) (quote 'command)))
          (log-type (or (plist-get args :log-type) (quote 'terminal)))
          (dtach-type (or (plist-get args :dtach-type) (quote 'command)))
          (attach (plist-get args :attach))
          (output-parser-fn (plist-get args :output-parser-fn))
          (dispatcher (or (plist-get args :dispatcher)
                        (quote (if (file-remote-p default-directory)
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
           (detached--set-process-config :attach ,attach)
           (detached--set-process-config :output-parser-fn ,output-parser-fn)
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
  :attach - The attach function of the process (symbol).
  :output-parser-fn - The parser function for the output (symbol).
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
       (defun ,attach-name (process-id)
         "Function to attach to process with PROCESS-ID."
         (cl-letf* ((default-directory (detached-process-working-directory process-id))
                     (detached-process-id process-id)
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
          (not (or
                 ;; TODO: Include the tramp prefix in `detached-process-ignored-names'
                 ;; Or is it event needed anymore?
                 ;;(string-match "tramp" (plist-get args :name))
                 (seq-some (lambda (pattern)
                             (string-match-p pattern (plist-get args :name)))
                   detached-process-ignored-names))))
    (cond ((eq 'attach (detached--get-process-config :process-mode))
            (and detached-process-id
              (let* ((dtach-command (detached--process-attach-cmd detached-process-id)))
                (detached-debug-message 'debug "make-process" "attach process with args: %s" args)
                (setq args (plist-put args :command dtach-command)))))
      ((eq 'create (detached--get-process-config :process-mode))
        (let* ((command (funcall (detached--get-process-config :command-transformer) (plist-get args :command)))
                (process-id (detached-create-process command 'local))
                (dtach-command (detached--process-create-cmd process-id)))
          (setq detached-process-id process-id)
          (detached-debug-message 'debug "make-process" "create process with args: %s" args)
          (setq args (plist-put args :command dtach-command))))
      ((eq 'tail (detached--get-process-config :process-mode))
        (and detached-process-id
          (let* ((tail-command (detached--process-tail-cmd detached-process-id)))
            (detached-debug-message 'debug "make-process" "tail process with args: %s" args)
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
                  (let* ((dtach-command (detached--process-attach-cmd detached-process-id)))
                    (detached-debug-message 'debug "start-file-process" "attach process with args: %s" args)
                    (setq args `(,name ,buffer ,@dtach-command)))))
          ((eq 'create (detached--get-process-config :process-mode))
            (let* ((command (funcall (detached--get-process-config :command-transformer) program-and-args))
                    (process-id (detached-create-process command 'remote))
                    (dtach-command (detached--process-create-cmd process-id)))
              (setq detached-process-id process-id)
              (detached-debug-message 'debug "start-file-process" "create process with args: %s" args)
              (setq args `(,name ,buffer ,@dtach-command))))
          ((eq 'tail (detached--get-process-config :process-mode))
            (and detached-process-id
              (let* ((tail-command (detached--process-tail-cmd detached-process-id)))
                (detached-debug-message 'debug "start-file-process" "tail process with args: %s" args)
                (setq args `(,name ,buffer ,@tail-command)))))
          (t (error "Invalid process mode")))
        (with-current-buffer buffer
          (detached--enable-in-buffer)))))
  (apply fn args))

;;;;; Process

(defun detached-create-process (command &optional host)
  "Create a detached process for COMMAND on HOST."
  (let* ((working-directory (detached--get-process-working-directory host))
          (process-directory (file-name-as-directory (detached--get-process-directory host))))
    (with-connection-local-variables
      (detached-debug-message 'debug "create" "process with following config: %s" detached--process-config)
      (detached-debug-message 'debug "create" "output-parser-fn: %s" (detached--get-process-config :output-parser-fn))
      (let* ((attach-fn
               (if-let ((attach (detached--get-process-config :attach)))
                 attach
                 (intern (format "detached-%s-attach" (detached--get-process-config :origin)))))
              (process-id
                (detached-add-process
                  :origin (detached--get-process-config :origin)
                  :type (detached--get-process-config :process-type)
                  :log-type (detached--get-process-config :log-type)
                  :dtach-type (detached--get-process-config :dtach-type)
                  :directory (expand-file-name process-directory)
                  :name (detached--get-process-config :name)
                  :attach-fn attach-fn
                  :output-parser-fn (detached--get-process-config :output-parser-fn)))
              (input-id (detached-add-input
                          :command command
                          :process-id process-id
                          :working-directory (expand-file-name working-directory))))

        ;; Collect metadata
        (detached-collect-metadata input-id)

        ;; Monitor process
        (detached-monitor-process process-id)

        process-id))))

(defun detached-collect-metadata (input-id)
  "Collect metadata for INPUT-ID.
Calls each function in `detached-metadata-collectors' with INPUT-ID.
Each collector is responsible for calling `detached-add-metadata' itself."
  (seq-do (lambda (collector)
            (condition-case err
              (funcall collector input-id)
              (error
                (message "Error in metadata collector %s: %s" collector err))))
    detached-metadata-collectors))

;;;;; Getters

(defun detached-get-processes ()
  "Get all the processes in the detached database."
  (detached-db-get-processes))

(defun detached-get-process (id)
  "Get the process with ID."
  (detached-db-get-process id))

(defun detached-process-origin (process-or-id)
  "Return the origin of the PROCESS-OR-ID."
  (intern
    (detached--get-process-data process-or-id :origin)))

(defun detached-process-log-type (process-or-id)
  "Return type of log used to log PROCESS-OR-ID output."
  (intern
    (detached--get-process-data process-or-id :log-type)))

(defun detached-process-id (process-or-id)
  "Return id for PROCESS-OR-ID."
  (if (numberp process-or-id)
    process-or-id
    (detached--get-process-data process-or-id :id)))

(defun detached-process-uuid (process-or-id)
  "Return the uuid for PROCESS-OR-ID."
  (detached--get-process-data process-or-id :uuid))

(defun detached-process-exit-code (process-or-id)
  "Return the exit code for PROCESS-OR-ID."
  (detached--get-process-data process-or-id :exit-code))

(defun detached-process-history (process-or-id)
  "Return the recorded history file of PROCESS-OR-ID."
  (detached--get-process-data process-or-id :history))

(defun detached-process-number-of-input (process-or-id)
  "Return number of inputs registered to PROCESS-OR-ID."
  (or
    (detached--get-process-data process-or-id :input-count)
    (seq-length (detached-process-inputs process-or-id))))

(defun detached-process-type (process-or-id)
  "Return the type of PROCESS-OR-ID."
  (intern
    (detached--get-process-data process-or-id :type)))

(defun detached-process-identifier (process-or-id)
  "Return identifier for PROCESS-OR-ID."
  (if-let ((name (detached-process-name process-or-id)))
    (if (detached-process-session-p process-or-id)
      (format "%s[%s]: %s"
        name
        (1- (detached-process-number-of-input process-or-id))
        (detached-process-command process-or-id))
      name)
    (detached-process-command process-or-id)))

(defun detached-process-dtach-type (process-or-id)
  "Return dtach type for PROCESS-OR-ID."
  (intern
    (detached--get-process-data process-or-id :dtach-type)))

(defun detached-process-directory (process-or-id)
  "Return PROCESS-OR-ID directory."
  (detached--get-process-data process-or-id :directory))

(defun detached-process-command (process-or-id)
  "Return command running in PROCESS-OR-ID."
  (detached--get-process-data process-or-id :command))

(defun detached-process-name (process-or-id)
  "Return name running in PROCESS-OR-ID."
  (detached--get-process-data process-or-id :name))

(defun detached-process-status (process-or-id)
  "Return the status of PROCESS-OR-ID."
  (detached--get-process-data process-or-id :status))

(defun detached-process-start-time (process-or-id)
  "Return the start time of PROCESS-OR-ID."
  (detached--get-process-data process-or-id :start-time))

(defun detached-process-end-time (process-or-id)
  "Return the end time of PROCESS-OR-ID."
  (detached--get-process-data process-or-id :end-time))

(defun detached-process-working-directory (process-or-id)
  "Return the working directory of PROCESS-OR-ID."
  (detached--get-process-data process-or-id :working-directory))

(defun detached-process-attach-fn (process-or-id)
  "Return the attach function for PROCESS-OR-ID."
  (intern (detached--get-process-data process-or-id :attach)))

(defun detached-parse-process-output (process-or-id)
  "Parse the output of the PROCESS-OR-ID."
  (when-let* ((process-id (detached-process-id process-or-id))
               (parser (detached-process-output-parser process-id)))
    (funcall parser process-id)))

(defun detached-process-output-parser (process-or-id)
  "Run the output parser function for PROCESS-OR-ID."
  (let* ((process-id (detached-process-id process-or-id)))
    ;; Get the parser-fn from the process
    (or (when-let ((parser (detached--get-process-data process-or-id :output-parser-fn)))
          (intern parser))
      ;; If not specified and the proces is a command fallback to default parser
      ;; For sessions we don't know what to do and therefore do nothing
      (when (detached-process-command-p process-id)
        #'detached-command-output-parser))))

(defun detached-process-duration (process-or-id)
  "Return duration of PROCESS-OR-ID."
  ;; TODO: Update to use duration of process once it is implemented
  (- (or (detached-process-end-time process-or-id)
       (time-to-seconds))
    (detached-process-start-time process-or-id)))

(defun detached-process-remote-p (process-or-id)
  "Return t if PROCESS-OR-ID is running on a remote host."
  (file-remote-p
    (detached-process-directory process-or-id)))

(defun detached-process-running-p (process-or-id)
  "Return t if PROCESS-OR-ID is running."
  (string= "running" (detached-process-status process-or-id)))

(defun detached-process-session-p (process-or-id)
  "Return t if PROCESS-OR-ID is of type session."
  (eq 'session (detached-process-type process-or-id)))

(defun detached-process-command-p (process-or-id)
  "Return t if PROCESS-OR-ID is of type command."
  (eq 'command (detached-process-type process-or-id)))

(defun detached-process-current-host-p (process-or-id)
  "Return t if PROCESS-OR-ID belgongs to the current host."
  (string= (detached-process-host process-or-id)
    (detached--get-host)))

(defun detached-process-failed-p (process-or-id)
  "Return t if PROCESS-OR-ID failed."
  (not (= 0 (detached-process-exit-code process-or-id))))

(defun detached-process-succeeded-p (process-or-id)
  "Return t if PROCESS-OR-ID succeeded."
  (= 0 (detached-process-exit-code process-or-id)))

(defun detached-process-initialized-p (process-or-id)
  "Return t if PROCESS-OR-ID is in initialized status."
  (when-let ((process-id (detached-process-id process-or-id)))
    (detached-db-process-initialized-p process-id)))

(defun detached-process-exist-p (process-id)
  "Return t if a process with PROCESS-ID exist."
  (detached-db-process-exist-p process-id))

(defun detached-process-terminated-p (process-or-id)
  "Return t if PROCESS-OR-ID has terminated."
  (when-let ((process-id (detached-process-id process-or-id)))
    (detached-db-process-terminated-p process-id)))

(cl-defun detached-process-socket (process-or-id &key (relative-path nil))
  "Return path to socket for PROCESS-OR-ID.

Make the path relative to the process host if RELATIVE-PATH is t."
  (detached--process-file process-or-id :extension ".socket" :relative-path relative-path))

(cl-defun detached-process-log (process-or-id &key (relative-path nil))
  "Return path to log for PROCESS-OR-ID.

Make the path relative to the process host if RELATIVE-PATH is t."
  (detached--process-file process-or-id :extension ".detached" :relative-path relative-path))

(cl-defun detached-process-hist (process-or-id &key (relative-path nil))
  "Return path to hist file for PROCESS-OR-ID.

Make the path relative to the process host if RELATIVE-PATH is t."
  (detached--process-file process-or-id :extension ".hist" :relative-path relative-path))

(defun detached-process-buffer (process-or-id &optional mode)
  "Return the buffer where PROCESS-OR-ID is in the specific MODE.

If MODE is nil then all the buffers with PROCESS-OR-ID are returned."
  (let* ((id (detached-process-id process-or-id))
          (process-buffers
            (seq-filter
              (lambda (buffer)
                (with-current-buffer buffer
                  (and detached-buffer-process
                    (and (= (detached-buffer-process-id) id)
                      (if mode
                        (eq mode (detached-buffer-process-mode))
                        t)))))
              (buffer-list))))
    (if (= 1 (length process-buffers))
      (car process-buffers)
      process-buffers)))

(defun detached-process-output (process-or-id)
  "Return the output of PROCESS."
  (let ((detached-process-id (detached-process-id process-or-id)))
    (with-temp-buffer
      (if-let ((output (detached-db-get-process-output
                         detached-process-id)))
        (insert output)
        (insert-file-contents (detached-process-log
                                detached-process-id)))
      (detached-output-mode)
      (buffer-string))))

(defun detached-process-host (process-or-id)
  "Return the hostname of PROCESS-OR-ID."
  (or (file-remote-p
        (detached-process-directory process-or-id) 'host)
    (system-name)))

(defun detached-process-note (process-or-id)
  "Return note about PROCESS-OR-ID."
  (detached-db-get-process-note
    (detached-process-id process-or-id)))

(defun detached-process-project-root (process-or-id)
  "Return project root of PROCESS-OR-ID."
  (with-temp-buffer
    (when-let* ((default-directory
                  (detached-process-working-directory process-or-id))
                 (project (project-current)))
      (project-root project))))

;;;;; Process revised

(defun detached-process (process-id)
  "Return the process with the PROCESS-ID."
  (detached-db-get-process process-id))

(defun detached-process-uuid-to-id (process-uuid)
  "Return the id for the PROCESS-UUID."
  (detached-db-get-process-id process-uuid))

(defun detached-process-inputs (process-or-id)
  "Return the inputs for the PROCESS-OR-ID."
  (when-let ((process-id (detached-process-id process-or-id)))
    (detached-db-get-process-input process-id)))

(defun detached-process-commands (process-or-id)
  "Return all the commands run in the PROCESS-OR-ID."
  (when-let ((process-id (detached-process-id process-or-id)))
    (detached-db-get-process-history process-id)))

(defun detached-process-first-command (process-id)
  "Return the first command of the process-id."
  (seq-first (detached-process-commands process-id)))

(defun detached-process-persistent-history-file (process-or-id)
  "Return the persistent history file for the PROCESS-OR-ID."
  (when-let ((process-id (detached-process-id process-or-id)))
    (plist-get
      (detached-db-get-process-persistent-history process-id)
      :file)))

(defun detached-process-persistent-history-content (process-or-id)
  "Return the persistent history content for the PROCESS-OR-ID."
  (when-let ((process-id (detached-process-id process-or-id)))
    (plist-get
      (detached-db-get-process-persistent-history process-id)
      :content)))

(defun detached-comint-read-input-ring (fn &rest args)
  "Alter the `comint-input-ring-file-name' before calling FN with ARGS."
  (if-let* ((has-process detached-process-id)
             (is-session (detached-process-session-p detached-process-id)))

    ;; Detached session
    (if-let* ((no-persistent-history (not (detached-process-persistent-history-file detached-process-id)))
               (persistent-history-supported
                 (member (detached-process-origin detached-process-id)
                   '(shell)))
               (persistent-file comint-input-ring-file-name)
               (persistent-content
                 (with-temp-buffer
                   (insert-file-contents-literally persistent-file)
                   (buffer-string))))

      ;; Initialize persistent history
      (progn
        (detached-add-persistent-history
          :process-id detached-process-id
          :file persistent-file
          :content persistent-content)
        (apply fn args))

      ;; Load persistent history
      (let* ((persistent-history (detached-process-persistent-history-content detached-process-id))
              (process-history (seq-rest (detached-process-commands 1)))
              (temp-file (make-temp-file "detached-input-ring-")))
        (with-temp-file temp-file
          (insert persistent-history)
          (when process-history (insert (string-join process-history "\n"))))
        (unwind-protect
          (let ((comint-input-ring-file-name temp-file))
            (apply fn args))
          (delete-file temp-file)))))

  ;; Normal case
  (apply fn args))

;;;;; Adders

(cl-defun detached-add-process (&key origin type log-type dtach-type
                                 directory name attach-fn output-parser-fn)
  "Add process to detached database.
ORIGIN and DIRECTORY are required.
TYPE (default: command), LOG-TYPE (default: text),
DTACH-TYPE (default: command),
NAME, ATTACH-FN, and OUTPUT-PARSER-FN are optional."
  (cl-check-type origin (not null) "origin is required")
  (cl-check-type directory (not null) "directory is required")

  (let* ((process (list
                    :origin (symbol-name origin)
                    :directory directory
                    :type (symbol-name (or type 'command))
                    :log-type (symbol-name (or log-type 'text))
                    :dtach-type (symbol-name (or dtach-type 'command))
                    :start-time (time-to-seconds)
                    :status "initialized")))
    (when name
      (setq process (plist-put process :name name)))
    (when output-parser-fn
      (setq process (plist-put process :output-parser-fn (symbol-name output-parser-fn))))
    (when attach-fn
      (setq process (plist-put process :attach (symbol-name attach-fn))))
    (detached-debug-message 'debug "add" "process with content: %s" process)
    (detached-db-add-process process)))

(cl-defun detached-add-input (&key command process-id working-directory prompt)
  "Add input to detached database.
COMMAND, PROCESS-ID, and WORKING-DIRECTORY are required.
PROMPT is optional."
  (cl-check-type command (not null) "command is required")
  (cl-check-type process-id (not null) "process-id is required")
  (cl-check-type working-directory (not null) "working-directory is required")

  (let ((input (list
                 :process-id process-id
                 :command command
                 :start-time (time-to-seconds)
                 :working-directory working-directory)))
    (when prompt
      (setq input (plist-put input :prompt prompt)))
    (detached-db-add-input input)))

(cl-defun detached-add-metadata (&key input-id key value is-displayable)
  "Add KEY VALUE and IS-DISPLAYABLE metadata to INPUT-ID.
INPUT-ID AND KEY required; VALUE and IS-DISPLAYABLE is optional."
  (cl-check-type input-id (not null) "input-id is required")
  (cl-check-type key (not null) "key is required")

  (detached-db-add-input-metadata
    (list :key key :value value :is-displayable is-displayable)
    input-id))

(cl-defun detached-add-output (&key output process-id input-id)
  "Add OUTPUT to PROCESS-ID or/and INPUT-ID."
  (cl-check-type output (not null) "output is required")
  (unless (or process-id input-id)
    (error "At least one of process-id or input-id must be provided"))

  (when process-id
    (detached-db-add-process-output output process-id))

  (when input-id
    (detached-db-add-input-output output input-id)
    (run-hook-with-args 'detached-after-add-input-output-hook input-id)))

(cl-defun detached-add-note (&key process-id content mode)
  "Add a note to the detached database.

PROCESS-ID is the unique identifier for the detached process (required).
CONTENT is the note content string (required).
MODE is the major mode symbol (required).

Signals an error if required parameters are not provided."
  (cl-check-type process-id (not null) "process-id is required")
  (cl-check-type content string)
  (cl-check-type mode (not null) "mode is required")

  (detached-db-add-note
    (list
      :content content
      :title (detached--note-title-parser content)
      :mode (symbol-name mode)
      :process-id process-id)))

(cl-defun detached-add-persistent-history (&key process-id file content)
  "Add a process persistent history to the detached database.

PROCESS-ID is the unique identifier for the detached process (required).
FILE is the name of the persistent history file (required).
CONTENT is the content of the persistent history file (required).

Signals an error if required parameters are not provided."
  (cl-check-type process-id (not null) "process-id is required")
  (cl-check-type file string)
  (cl-check-type content string)

  (detached-db-add-process-persistent-history
    (list :process-id process-id
      :file file
      :content content)))

;;;;; Setters

(defun detached-process-set (process-id key value)
  "Set the KEY to the VALUE of the process with the PROCESS-ID."
  (detached-db-update-process `(,key ,value) process-id))

(defun detached-input-set (input-id key value)
  "Set the KEY to the VALUE of the input with the INPUT-ID."
  (detached-db-update-input `(,key ,value) input-id))

;;;;; Input

(defun detached-input (input-id)
  "Return the input with the INPUT-ID."
  (detached-db-get-input input-id))

(defun detached-input-id (input-or-id)
  "Return the input-id of the INPUT-OR-ID."
  (if (numberp input-or-id)
    input-or-id
    (detached--get-input-value input-or-id :id)))

(defun detached-input-number (input-or-id)
  "Return the number for the INPUT-OR-ID."
  (when-let ((input-id (detached-input-id input-or-id)))
    (detached-db-get-input-number input-id)))

(defun detached-input-uuid (input-or-id)
  "Return the uuid for the INPUT-OR-ID."
  (let* ((process-id (detached-input-process-id input-or-id))
          (process-uuid (detached-process-uuid process-id))
          (input-number (detached-input-number input-or-id)))
    (format "%s:%s" process-uuid input-number)))

(defun detached-input-uuid-to-input-id (input-uuid)
  "Return the input-id for the INPUT-UUID."
  (when (string-match "\\(.+\\):\\(.+\\)" input-uuid)
    (when-let* ((process-uuid (match-string 1 input-uuid))
                 (process-id (detached-process-uuid-to-id process-uuid))
                 (input-number (match-string 2 input-uuid)))
      (detached-db-get-input-id process-id (string-to-number input-number)))))

(defun detached-input-uuid-to-process-id (input-uuid)
  "Return the process-id for the INPUT-UUID."
  (when (string-match "\\(.+\\):\\(.+\\)" input-uuid)
    (when-let* ((process-uuid (match-string 1 input-uuid)))
      (detached-process-uuid-to-id process-uuid))))

(defun detached-input-command (input-or-id)
  "Return the command for the INPUT-OR-ID."
  (detached--get-input-value input-or-id :command))

(defun detached-input-working-directory (input-or-id)
  "Return the working-directory for the INPUT-OR-ID."
  (detached--get-input-value input-or-id :working-directory))

(defun detached-input-prompt (input-or-id)
  "Return the prompt for the INPUT-OR-ID."
  (detached--get-input-value input-or-id :prompt))

(defun detached-input-process-id (input-or-id)
  "Return the process-id for the INPUT-OR-ID."
  (detached--get-input-value input-or-id :process-id))

(defun detached-input-output (input-or-id)
  "Return the output of the INPUT-OR-ID."
  (when-let ((input-id (detached-input-id input-or-id)))
    (detached-db-get-input-output input-id)))

(defun detached-input-metadatas (input-or-id)
  "Return all the metadatas for the INPUT-OR-ID."
  (when-let ((input-id (detached-input-id input-or-id)))
    (detached-db-get-input-metadata input-id)))

(defun detached-input-metadata (input-or-id key)
  "Return the metadata for the INPUT-OR-ID with the KEY."
  (when-let* ((input-id (detached-input-id input-or-id))
               (metadatas (detached-db-get-input-metadata input-id)))
    (seq-find
      (lambda (metadata)
        (string= key (detached-metadata-key metadata)))
      metadatas)))

(defun detached-input-completed-p (input-or-id)
  "Return t if input is completed."
  (detached--get-input-value input-or-id :completed))

;;;;; Metadata

(defun detached-metadata-key (metadata)
  "Return the key for the METADATA."
  (plist-get metadata :key))

(defun detached-metadata-value (metadata)
  "Return the value of METADATA."
  (plist-get metadata :value))

(defun detached-metadata-is-displayable-p (metadata)
  "Return t if metadata is displayable."
  (plist-get metadata :is-displayable))

;;;;; Note

(defun detached-note-major-mode (note)
  "Return major mode of NOTE."
  (when-let ((mode (plist-get note :mode)))
    (intern mode)))

(defun detached-note-title (note)
  "Return title of NOTE."
  (plist-get note :title))

(defun detached-note-content (note)
  "Return content of NOTE."
  (plist-get note :content))

;;;;; Other

(defun detached-buffer-process-id ()
  "Return the process-id in the current buffer."
  (plist-get detached-buffer-process :id))

(defun detached-buffer-process-mode ()
  "Return the detached process mode in the current buffer."
  (plist-get detached-buffer-process :mode))

;;;;; Setup

(defun detached-init ()
  "Initialize `detached'."
  ;; 1) Database
  (detached-db-init detached-db-file)

  ;; 2) Setup integration
  (detached-setup-core)
  (detached-setup-eshell)
  (detached-setup-async-shell-command)
  (detached-setup-compile)
  (detached-setup-shell)
  (detached-org-setup)

  ;; 3) Enable auto monitoring
  ;; TODO: Something goes wrong with the first processes launched on an empty database, needs debugging
  (detached-monitor-setup))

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
                      (detached-process-command process-id))))))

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
                      (detached-process-command process-id)))))))

(defun detached-setup-shell ()
  "Setup integration with `shell'."
  ;; Attach functions
  ;; TODO: Currently attaching does't get the correct history
  (eval-when-compile
    (define-detached-attach-function
      shell
      :body
      (let ((buffer
              (or (detached-process-buffer process-id 'attach)
                (get-buffer-create
                  (generate-new-buffer-name (format "*%s*" (detached-process-name process-id)))))))
        (shell buffer))
      :overrides (((getenv "HISTFILE") "")
                   (shell-history-file-name (detached-process-hist process-id :relative-path t)))))

  ;; Persistent hooks/advices (these have no effect if `detached' is not enabled in the buffer)
  (add-hook 'shell-mode-hook #'detached--comint-save-history-on-kill)
  (add-hook 'shell-mode-hook #'detached--comint-redraw-prompt)
  (add-hook 'shell-mode-hook #'detached--comint-set-history)
  (add-hook 'shell-mode-hook #'detached--comint-no-echo)
  (add-hook 'shell-mode-hook #'detached--enable-in-buffer)
  (advice-add 'comint-read-input-ring :around #'detached-comint-read-input-ring)
  (advice-add 'shell :around #'detached--shell-override-history))

;;;;; Other

(defun detached-command-shell-transformer (input)
  "Transform shell INPUT to a command."
  (pcase-let ((`(,_shell ,_shell-flag ,args) input))
    args))

(defun detached-command-list-transformer (input)
  "Transform list INPUT to a string."
  (string-join input " "))

(defun detached-command-output-parser (process-id)
  "Parse the output for a command type process with PROCESS-ID."
  (let* ((output (detached-process-output process-id))
          (input-id (detached-db-get-input-id process-id 1)))
    (detached-add-output
      :output output
      :input-id input-id)))

(defun detached-comint-output-parser (process-id)
  "Parse the output of the process with PROCESS-ID and update its inputs."
  (when-let* ((inputs (seq-rest (detached-db-get-process-input process-id)))
               (process-output (detached-process-output process-id))
               (parsed-results (detached--comint-parse-output
                                 process-output inputs
                                 (detached-db-process-terminated-p process-id))))

    ;; Update each input with its output and prompt (unless it has already been done)
    (dolist (result parsed-results)
      (let ((input-id (plist-get result :input-id))
             (prompt (plist-get result :prompt))
             (output (plist-get result :output)))

        (unless (detached-db-get-input-output input-id)

          ;; Add the output for this input
          (detached-add-output
            :output output
            :input-id input-id)

          ;; Update status to completed unless it already is
          (unless (detached-input-completed-p input-id)
            (detached-input-set input-id :completed t))

          ;; Update the input with the extracted prompt
          (detached-input-set input-id :prompt prompt))))))

(defun detached-comint-send-input (fn &rest args)
  "Increase count after calling FN with ARGS."
  (let ((working-directory default-directory))
    (apply fn args)

    ;; Update session
    (when-let* ((id (detached-buffer-process-id))
                 (is-session (detached-process-session-p id))
                 ;; TODO: Harmonize with other is-allowed
                 (is-allowed (member (detached-process-origin id)
                               '(shell))))

      ;; Record input and its metadata
      ;; NOTE: Only record input when non artificial
      (pcase-let ((`(,_new-line ,artificial) args))
        (unless artificial
          (let ((input-id (detached-add-input
                            :command (ring-ref comint-input-ring 0)
                            :process-id id
                            :working-directory working-directory)))
            (detached-collect-metadata input-id))))

      ;; Only update this if we are running `detached'
      (setq detached--buffer-history-count (1+ detached--buffer-history-count))

      ;; Write history to file
      (let ((comint-input-ring-file-name (detached-process-hist id)))
        (comint-write-input-ring)))))

(defun detached-debug-message (level context format &rest args)
  "Log a debug message at LEVEL with CONTEXT, FORMAT, and ARGS.
  
LEVEL is a symbol (error, warn, info, debug) that specifies
the verbosity of the message. CONTEXT is a string identifier for
the source of the message. FORMAT and ARGS are passed to
`format` for the actual debug message."
  (when (detached--should-log level)
    (let ((timestamp (format-time-string "%Y-%m-%d %H:%M:%S")))
      (message "[detached] [%s] [%s] [%s] %s"
        timestamp
        (symbol-name level)
        context
        (apply #'format format args)))))

;;;; Commands

;;;;; Process

(defun detached-attach-process (process-id)
  "Attach to detached process with PROCESS-ID."
  (interactive (list
                 (if (eq major-mode 'detached-ui-process-mode)
                   (tabulated-list-get-id)
                   (detached-ui-select-process
                     (lambda (candidate)
                       (detached-process-running-p candidate))))))
  (if-let ((buffer (detached-process-buffer process-id 'attach)))
    (select-window
      (display-buffer buffer detached-display-buffer-action))
    (if-let* ((detached-process-id process-id)
               (default-directory (detached-process-working-directory process-id))
               (attach-fun (detached-process-attach-fn process-id)))
      (if (functionp attach-fun)
        (funcall attach-fun process-id)
        (message "Attach function `%s' doesn't exist" attach-fun))
      (message "No running process to attach to"))))

(defun detached-tail-process (process-id)
  "Tail a detached process with PROCESS-ID."
  (interactive (list
                 (if (eq major-mode 'detached-ui-process-mode)
                   (tabulated-list-get-id)
                   (detached-ui-select-process
                     (lambda (process)
                       (detached-process-running-p process))))))
  (if-let ((buffer (detached-process-buffer process-id 'tail)))
    (select-window
      (display-buffer buffer detached-display-buffer-action))
    (if-let* ((detached-process-id process-id)
               (default-directory (detached-process-working-directory process-id))
               (buffer (get-buffer-create (detached--get-buffer-name detached-process-id 'tail))))
      (with-detached-process
        :process-mode 'tail
        :body (progn (make-comint-in-buffer (format "detached-tail-%s" detached-process-id)
                       buffer "detached" nil nil)
                (select-window
                  (display-buffer buffer detached-display-buffer-action))
                (with-current-buffer buffer
                  (goto-char (point-max)))))
      (message "No running process to tail"))))

(defun detached-view-process (process-id &optional compile)
  "View the output of a detached process with PROCESS-ID.

Optionally if COMPILE is t then mimic compilation mode."
  (interactive (list (if (eq major-mode 'detached-ui-process-mode)
                       (tabulated-list-get-id)
                       (detached-ui-select-process))))
  (when-let* ((detached-process-id process-id)
               (detached--process-config (list :process-mode (if compile 'compile 'view)))
               (buffer (get-buffer-create (detached--get-buffer-name detached-process-id
                                            (if compile 'compile 'view)))))
    (with-current-buffer buffer
      (let ((buffer-read-only nil))
        (erase-buffer)
        (if-let ((output (detached-process-output process-id)))
          (insert output)
          (insert-file-contents (detached-process-log process-id)))
        (detached-output-mode)
        (detached--set-buffer-process)
        (detached--enable-in-buffer)
        (setq default-directory (detached-process-working-directory process-id))
        (when compile
          (compilation-minor-mode)
          (setq-local font-lock-defaults '(compilation-mode-font-lock-keywords t))
          (setq-local compile-command (detached-process-command process-id))
          (font-lock-mode)))
      (goto-char (point-max))
      (select-window
        (display-buffer buffer detached-display-buffer-action)))))

(defun detached-compile-process (process-id)
  "View the output of a detached process with PROCESS-ID in compilation mode."
  (interactive (list
                 (if (eq major-mode 'detached-ui-process-mode)
                   (tabulated-list-get-id)
                   (detached-ui-select-process))))
  (when process-id
    (detached-view-process process-id 'compile)))

(defun detached-terminate-process (process-id)
  "Terminate the detached process with PROCESS-ID."
  (interactive (list
                 (if (eq major-mode 'detached-ui-process-mode)
                   (tabulated-list-get-id)
                   (detached-ui-select-process (lambda (process)
                                                 (detached-process-running-p process))))))
  (if-let* ((default-directory (detached-process-working-directory process-id))
             (id process-id)
             (buffer (get-buffer-create (detached--get-buffer-name process-id 'terminate))))
    ;; TODO: Do we need to make sure we are monitoring the directory before issuing a termination?
    (cl-letf* (((getenv "HISTFILE") "")
                (tramp-histfile-override t)
                (comint-input-ring-file-name nil)
                (termination-delay 1.0)
                (comint-exec-hook
                  `(,(lambda ()
                       (run-with-timer termination-delay nil
                         (lambda ()
                           ;; Attach process to shell
                           (detached-debug-message 'info "terminate" "running for process: %s" id)
                           (with-current-buffer buffer
                             (cl-letf* ((dtach-command (detached--process-attach-cmd id :return-type 'string)))
                               (comint-simple-send (get-buffer-process (current-buffer)) dtach-command)
                               (detached-debug-message 'debug "terminate" "attach to process: %s" id)
                               (run-with-timer termination-delay nil
                                 (lambda ()
                                   ;; Send interuption
                                   (detached--terminate-process-send-interrupt id buffer)
                                   ;; Cleanup
                                   (run-with-timer termination-delay nil
                                     (detached--terminate-process-cleanup id buffer))))))))))))
      ;; Start an interactive shell
      (make-comint-in-buffer (format "detached-terminate-%s" id) buffer detached-process-shell nil "-i"))
    (message "No running process to terminate")))

(defun detached--terminate-process-send-interrupt (process-id buffer)
  "Interrupt process with PROCESS-ID in BUFFER."
  (with-current-buffer buffer
    (let ((kill-buffer-query-functions nil))
      (if (detached-process-session-p process-id)
        (call-interactively #'comint-send-eof)
        (call-interactively #'comint-interrupt-subjob))
      (detached-debug-message 'debug "terminate" "send EOF to process: %s" process-id))))

(defun detached--terminate-process-cleanup (process-id buffer)
  "Cleanup after a process with PROCESS-ID has been interrupted."
  (detached-debug-message 'debug "terminate" "send kill buffer for process: %s" process-id)
  (detached-monitor-cleanup-socket process-id)
  (with-current-buffer buffer
    (let ((kill-buffer-query-functions nil))
      (kill-buffer))))

(defun detached-delete-process (process-id)
  "Delete process with PROCESS-ID.

The command does not support deletion of running processes."
  (interactive (list (if (eq major-mode 'detached-ui-process-mode)
                       (tabulated-list-get-id)
                       (detached-ui-select-process))))
  (when process-id
    (if (detached-process-running-p process-id)
      (message "Can't delete a running process")
      ;; TODO: Should trigger deletion of related buffers
      (detached-db-delete-process process-id))))

(defun detached-edit-process-note (process-id)
  "Open a dedicated buffer to update the process with PROCESS-ID's note."
  (interactive (list
                 (if (eq major-mode 'detached-ui-process-mode)
                   (tabulated-list-get-id)
                   (detached-ui-select-process))))
  (let ((detached-process-id process-id))
    ;; NOTE: Process not needed for the rest
    (when-let* ((buffer (get-buffer-create (detached--get-buffer-name detached-process-id 'note)))
                 (detached--process-config (list :process-mode 'note)))
      (let ((note (detached-process-note process-id)))
        (with-current-buffer buffer
          (erase-buffer)
          (insert (or (detached-note-content note) ""))
          (funcall (or (detached-note-major-mode note) detached-note-major-mode))
          (detached-note-mode)
          (detached--enable-in-buffer))
        (select-window
          (display-buffer buffer detached-display-buffer-action))))))

(defun detached-save-process-note ()
  "Save the edited process note."
  (interactive)
  (when-let* ((process-id (detached-buffer-process-id))
               (content (buffer-string)))
    (if (detached-db-process-has-note-p process-id)
      (detached-db-update-process-note
        (list :content content
          :title (detached--note-title-parser content))
        process-id)
      (detached-add-note
        :process-id process-id
        :content content
        :mode major-mode))))

(defun detached-copy-process-output (process-id)
  "Copy process with PROCESS-ID's output to clipboard."
  (interactive (list
                 (if (eq major-mode 'detached-ui-process-mode)
                   (tabulated-list-get-id)
                   (detached-ui-select-process))))
  (when process-id
    (with-temp-buffer
      (insert (detached-process-output process-id))
      (kill-new (buffer-string)))))

(defun detached-copy-process-command (process-id)
  "Copy process with PROCESS-ID's command to clipboard."
  (interactive (list
                 (if (eq major-mode 'detached-ui-process-mode)
                   (tabulated-list-get-id)
                   (detached-ui-select-process))))
  (when process-id
    (kill-new (detached-process-command process-id))))

;;;;; Shell

;;;###autoload
(defun detached-shell (&optional buffer name)
  "Launch a detached `shell'.

Optionally use provided BUFFER and NAME."
  (interactive)
  ;; TODO: Buffer is not used, should it?
  (if detached-shell-enabled
    (let* ((default-directory (if current-prefix-arg
                                (read-directory-name
		                          "Default directory: " default-directory default-directory
		                          t nil)
                                default-directory))
            (name (or name "detached-shell"))
            (detached-display-buffer-action display-comint-buffer-action))
      ;; Attach if there is already a process with the desired name
      (if-let ((process-id
                 (and (not current-prefix-arg)
                   (detached-ui-select-process
                     (lambda (process)
                       (and (detached-process-running-p process)
                         (string= (detached-process-name process) name)))))))
        (detached-attach-process process-id)
        ;; Create new process
        (let* ((buffer-name (format "*%s*" name))
                (buffer (if current-prefix-arg
                          (get-buffer-create (generate-new-buffer-name buffer-name))
                          (get-buffer-create buffer-name))))
          (with-detached-process
            :origin 'shell
            :process-type 'session
            :dtach-type 'session
            :name name
            :command-transformer #'detached-command-list-transformer
            :output-parser-fn #'detached-shell-output-parser
            :body (shell buffer)))))
    (message "`detached-shell-enabled' is nil")))

;;;###autoload
(defun detached-project-shell ()
  "Start a `detached' shell in the current project's root directory.
If a buffer already exists for running a shell in the project's root,
switch to it.  Otherwise, create a new shell buffer.
With \\[universal-argument] prefix arg, create a new inferior shell buffer even
if one already exists."
  (interactive)
  (require 'comint)
  (let* ((default-directory (project-root (project-current t)))
          (buffer-name (project-prefixed-buffer-name "detached-shell"))
          (default-project-shell-name
            (replace-regexp-in-string "^\\*\\(.*\\)\\*$" "\\1" buffer-name)))
    (detached-shell buffer-name default-project-shell-name)))

(defun detached-shell-send-and-exit ()
  "Send input and exit once it is complete."
  (interactive)
  (let ((comint-input-sender
          (lambda (proc string)
            ;; TODO: Understand why this string manipulation gets echoed in the shell
            ;; when in `detached' shell mode.
            (let ((new-string (format "exec sh -c %s" (shell-quote-argument string))))
              (comint-simple-send proc new-string))))
         (detached--process-config (list :process-mode 'exit)))
    (comint-send-input)))

(defun detached-shell-command ()
  "Start a detached process in `shell'."
  (interactive nil shell-mode)
  (if detached-shell-enabled
    (with-detached-process
      :origin 'shell
      :body (let ((comint-input-sender #'detached--shell-input-sender))
              (comint-send-input)))
    (message "`detached-shell-enabled' is nil")))

(defun detached-shell-command-attach (process-id)
  "Attach to a detached process with PROCESS-ID's command in `shell'."
  (interactive (list
                 (detached-ui-select-process
                   (lambda (process)
                     (and (detached-process-running-p process)
                       (detached-process-command-p process)
                       (detached-process-current-host-p process)))))
    shell-mode)
  (if-let* ((detached-process-id process-id)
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
                                   (detached-buffer-process-id)))))

(defun detached-shell-output-parser (process-id)
  "Parse the output of the process with PROCESS-ID and update its inputs."
  (detached-comint-output-parser process-id))

;;;;; Eshell

(defun detached-eshell-command ()
  "Start a detached process in `eshell'."
  (interactive nil eshell-mode)
  (with-detached-process
    :origin 'eshell
    :dispatcher nil
    :body (call-interactively #'eshell-send-input)))

(defun detached-eshell-attach (process-id)
  "Attach to a detached process with PROCESS-ID's command in `eshell'."
  (interactive (list
                 (detached-ui-select-process
                   (lambda (process)
                     (and (detached-process-running-p process)
                       (detached-process-command-p process)
                       (detached-process-current-host-p process)))))
    eshell-mode)
  (if-let* ((detached-process-id process-id)
             (dtach-command (detached--process-attach-cmd process-id :return-type 'string)))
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
                                     (detached-buffer-process-id))))))

;;;;; In buffer commands

(defun detached-copy-output-in-buffer ()
  "Copy process output in buffer."
  (interactive nil detached-mode)
  (if-let* ((process-id (detached-buffer-process-id)))
    (detached-copy-process-output process-id)
    (message "No detached process in current context")))

(defun detached-copy-command-in-buffer ()
  "Copy process command in buffer."
  (interactive nil detached-mode)
  (if-let* ((process-id (detached-buffer-process-id)))
    (detached-copy-process-command process-id)
    (message "No detached process in current context")))

(defun detached-switch-to-view ()
  "Switch to view of the current detached process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (process-id (detached-buffer-process-id)))
    (if (eq 'view (detached-buffer-process-mode))
      (message "Already in view")
      (detached-view-process process-id))
    (message "No detached process in current context")))

(defun detached-switch-to-compile ()
  "Switch to compilation view of the current detached process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (process-id (detached-buffer-process-id)))
    (if (eq 'compile (detached-buffer-process-mode))
      (message "Already in compile")
      (detached-compile-process process-id))
    (message "No detached process in current context")))

(defun detached-switch-to-attach ()
  "Switch to attach of the current detached process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (process-id (detached-buffer-process-id)))
    (if (eq 'attach (detached-buffer-process-mode))
      (message "Already in attach")
      (detached-attach-process process-id))
    (message "No detached process in current context")))

(defun detached-switch-to-tail ()
  "Switch to tail of the current detached process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (process-id (detached-buffer-process-id))
             (is-not-tail (not (eq 'tail (detached-buffer-process-mode)))))
    (detached-tail-process process-id)
    (message "No detached process in current context")))

(defun detached-switch-to-note ()
  "Switch to note of the current detached process."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (process-id (detached-buffer-process-id))
             (is-not-note (not (eq 'note (detached-buffer-process-mode)))))
    (detached-edit-process-note process-id)
    (message "No detached process in current context")))

(defun detached-switch-to-metadata ()
  "Switch to buffer with metadata from PROCESS."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
             (detached-process-id (detached-buffer-process-id)))
    (detached-org-show-process-metadata (detached-db-get-process detached-process-id))
    (message "No detached process in current context")))

;;;;; Async functions

(defun detached-async-shell-command-output (command callback)
  "Run shell COMMAND asynchronously and call CALLBACK with (OUTPUT EXIT-CODE)."
  (let* ((detached--process-config nil)
          (buffer (generate-new-buffer " *detached-async-shell-command*"))
          (process (start-file-process-shell-command
                     "detached-async-shell-command"
                     buffer
                     command)))
    (set-process-sentinel
      process
      (lambda (proc _event)
        (when (memq (process-status proc) '(exit signal))
          (unwind-protect
            (let ((output (with-current-buffer (process-buffer proc)
                            (buffer-string)))
                   (exit-code (process-exit-status proc)))
              (funcall callback output exit-code))
            (when (buffer-live-p (process-buffer proc))
              (kill-buffer (process-buffer proc)))))))
    process))

(defun detached-async-path-exists-p (path callback)
  "Check if PATH exists asynchronously and call CALLBACK with result.
PATH should be a full path (local or remote).
For remote paths (e.g., /ssh:host:/path), the remote connection info
 is extracted.
For local paths, `default-directory' is used as-is.
CALLBACK is called with t if the path exists, nil otherwise."
  (detached-debug-message 'debug "async" "check if path exists for for: %s" path)
  (let* ((detached--process-config nil)
          (parsed-path (file-remote-p path 'localname 'never))
          (default-directory (if parsed-path
                               (file-remote-p path nil 'never)  ; Extract /ssh:host: part
                               default-directory))
          (local-path (or parsed-path path))  ; Use local part for remote, full path for local
          (process (start-file-process
                     "detached-async-path-exists-check"
                     nil
                     "test" "-e" local-path)))
    (set-process-sentinel
      process
      (lambda (proc _event)
        (when (memq (process-status proc) '(exit signal))
          (let ((exit-code (process-exit-status proc)))
            (funcall callback (zerop exit-code))))))
    process))

(defun detached-async-delete-file (file callback)
  "Delete FILE asynchronously and call CALLBACK if successful.
CALLBACK is called with no arguments only if the deletion
succeeds (exit code 0).
Works with local and TRAMP paths."
  (let* ((detached--process-config nil)
          (default-directory (file-name-directory file))
          (process (start-file-process
                     "detached-async-delete-file"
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

(defun detached-async-get-file-content (file callback)
  "Get content of FILE into asynchronously and call CALLBACK.
CALLBACK is called with nil on error.
Works with local and TRAMP paths."
  (let* ((detached--process-config nil)
          (temp-buffer (generate-new-buffer " *detached-async-insert-file*"))
          (process (start-file-process
                     "detached-async-insert-file"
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

(defun detached-async-append-to-file (content file callback)
  "Append CONTENT to FILE asynchronously and call CALLBACK when done.
CALLBACK is called with t on success, or nil on error.
Works with local and TRAMP paths."
  (let* ((detached--process-config nil)
          (temp-buffer (generate-new-buffer " *detached-async-append-file*"))
          (default-directory (file-name-directory file))
          (local-file (if (file-remote-p file)
                        (file-remote-p file 'localname)
                        file))
          ;; Use shell-quote-argument to properly escape all special chars
          (command (format "printf '%%s' %s >> %s"
                     (shell-quote-argument content)
                     (shell-quote-argument local-file)))
          (process (start-file-process-shell-command
                     "detached-async-append-file"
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

(defun detached-async-list-files (directory callback &optional predicate)
  "List files in DIRECTORY asynchronously and call CALLBACK with results.
CALLBACK is called with a list of filenames (strings) in the directory.
PREDICATE is an optional function that takes a filename and returns non-nil
to include it in the results. If nil, all files are included.
Works with local and TRAMP paths."
  (let* ((detached--process-config nil)
          (default-directory (file-name-directory directory))
          (buffer (generate-new-buffer " *detached-async-list-files*"))
          (local-directory-name (if (file-remote-p directory)
                                  (file-remote-p directory 'localname 'never)
                                  directory))
          (process (start-file-process
                     "detached-async-list-files"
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

(defun detached-async-file-modification-time (filename callback)
  "Get modification time of FILENAME asynchronously and call CALLBACK with result."
  (let* ((detached--process-config nil)
          (default-directory (file-name-directory filename))
          (buffer (generate-new-buffer " *detached-file-modification-time*"))
          ;; ls -n is more portable
          (process (start-file-process
                     "detached-async-file-modification-time"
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
                ('metadata 'metadata)
                (_ 'other))))
    (setq detached-buffer-process (list :id detached-process-id :mode mode))))

(cl-defun detached--process-create-cmd (process-id &key (return-type 'list))
  "Return command to create a `detached' process with PROCESS-ID.

  Optionally specify the RETURN-TYPE."
  (with-connection-local-variables
    (let* ((return-string (eq return-type 'string))
            (command  (if (eq (detached-process-log-type process-id) 'terminal)
                        (list detached-dtach-program
                          "-c" (detached-process-socket process-id :relative-path t)
                          "-z" "-r" "none" detached-process-shell "-c"
                          (if return-string
                            (format "\"%s\"" (detached--process-script-cmd process-id return-string))
                            (detached--process-script-cmd process-id return-string)))
                        (list detached-dtach-program
                          "-c" (detached-process-socket process-id :relative-path t)
                          "-z" "-r" "none" detached-process-shell "-c"
                          (if return-string
                            (format "\"%s\"" (detached--process-tee-cmd process-id return-string))
                            (detached--process-tee-cmd process-id return-string))))))
      (if return-string
        (string-join command " ")
        command))))

(defun detached--process-script-cmd (process-id &optional quote)
  "Return script command for creating a process with PROCESS-ID.

  Optionally QUOTE the command."
  (let* ((command (detached-process-first-command process-id)))
    (format "script --quiet --flush --return --log-out %s%s"
      (detached-process-log process-id :relative-path t)
      (if (eq 'command (detached-process-dtach-type process-id))
        (if quote
          (format " --command \\\"%s\\\"" command)
          ;; TODO: Is it only quotes that needs to be escape or more is needed here?
          (format " --command \"%s\"" (string-replace "\"" "\\\"" command)))
        ""))))

(defun detached--process-tee-cmd (process-id &optional quote)
  "Return tee command for creating a process with PROCESS-ID.

  Optionally QUOTE the command."
  (format "{ %s; } 2>&1 | tee %s"
    (if (eq 'command (detached-process-dtach-type process-id))
      (if quote
        (format "%s -c \\\"%s\\\""
          detached-process-shell
          (detached-process-first-command process-id))
        (format "%s -c \"%s\""
          detached-process-shell
          (detached-process-first-command process-id)))
      (detached-process-first-command process-id))
    (detached-process-log process-id :relative-path t)))

(cl-defun detached--process-attach-cmd (process-or-id &key (return-type 'list))
  "Return command to attach to PROCESS-OR-ID.

  Optionally specify the RETURN-TYPE."
  (with-connection-local-variables
    (let* ((socket (detached-process-socket process-or-id :relative-path t))
            (command (list detached-dtach-program "-a" socket)))
      (if (eq 'list return-type)
        command
        (string-join command " ")))))

(defun detached--process-tail-cmd (process-or-id)
  "Return tail command for tailing a PROCESS-OR-ID."
  (let* ((log (detached-process-log process-or-id
                :relative-path t)))
    (if detached-tail-context-limit
      (list detached-tail-program "-F" "-n" (number-to-string detached-tail-context-limit) log)
      (list detached-process-shell "-c" (format "%s %s; %s -F -n 0 %s"
                                          detached-cat-program log
                                          detached-tail-program log)))))

(defun detached--set-process-config (key value)
  "Set KEY to VALUE in process config."
  (setq detached--process-config
    (plist-put detached--process-config key value)))

(defun detached--get-process-config (key)
  "Get value of KEY in process config."
  (plist-get detached--process-config key))

(cl-defun detached--process-file (process-or-id &key extension (relative-path nil))
  "Return path to file with EXTENSION for PROCESS-OR-ID.

Make the path relative to the process host if RELATIVE-PATH is t."
  (let* ((process-id (detached-process-id process-or-id))
          (file (expand-file-name (format "detached_process_%s%s" process-id extension)
                  (detached-process-directory process-id))))
    (if (and relative-path (detached-process-remote-p process-id))
      (string-remove-prefix (file-remote-p (detached-process-directory process-id)) file)
      file)))

(defun detached--get-filename-process (filename)
  "Return FILENAME's process."
  (detached-get-process (file-name-base filename)))

(defun detached--get-process-data (process-or-id key)
  "Retrieve the value for KEY from PROCESS-OR-ID."
  (plist-get
    (if (numberp process-or-id)
      (detached-get-process process-or-id)
      process-or-id)
    key))

(defun detached--get-input-value (input-or-id key)
  "Retrieve the value for the key from INPUT-OR-ID."
  (plist-get
    (if (numberp input-or-id)
      (detached-input input-or-id)
      input-or-id)
    key))

;;;;; Comint

(defun detached--comint-redraw-prompt ()
  "Redraw the prompt if that is the last thing shown in process output."
  (when-let* ((regexp comint-prompt-regexp)
               (process-id detached-process-id)
               (is-attaching (eq 'attach (plist-get detached--process-config :process-mode)))
               (is-session (detached-process-session-p process-id))
               (buffer (current-buffer)))
    (with-temp-buffer
      (insert-file-contents-literally (detached-process-log process-id))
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
               (is-session (detached-process-session-p process-id)))
    (setq comint-process-echoes t)))

(defun detached--comint-save-history-on-kill ()
  "Add hook to save history when killing current buffer."
  (add-hook 'kill-buffer-hook #'detached--comint-save-history 0 t))

(defun detached--comint-save-history ()
  "Save history from current `comint' process."
  (let* ((ring comint-input-ring)
          (index (ring-length ring))
          (count detached--buffer-history-count)
          (partial-history-file comint-input-ring-file-name)
          (process-id (detached-buffer-process-id))
          (process (and detached-buffer-process (detached-get-process process-id))))

    ;; Write partial history to comint history file
    (when (and (or (not process) (not (detached-process-session-p process-id)))
            comint-input-ring-file-name)
      (with-temp-buffer
        (while (> count 0)
          (setq count (1- count))
          (insert (ring-ref ring (+ index count)) comint-input-ring-separator))
        (detached-debug-message 'debug "save-history"
          "partial history: %s to file: %s" (buffer-string) partial-history-file)
        (append-to-file (point-min) (point-max) partial-history-file)))))

(defun detached--comint-set-history ()
  "Set process history if process is a session."
  (when-let* ((process-id detached-process-id)
               (is-session (detached-process-session-p process-id))
               ;; TODO: Create a customizable list of allowed origins
               ;; The reason for this is that we want to avoid
               ;; processes like ob-shell to write to the history even
               ;; though that is a session
               (is-allowed (member (detached-process-origin process-id)
                             '(shell))))
    (detached-db-execute
      "UPDATE processes SET history = CASE WHEN history IS NULL THEN ? ELSE history END WHERE ID = ?;"
      `(,(expand-file-name comint-input-ring-file-name) ,process-id))))

(defun detached--comint-parse-output (output inputs &optional process-terminated)
  "Parse OUTPUT and associate with INPUTS in order.
Returns a list of plists with :input-id, :prompt and :output.
For each input, searches for the command, trying with
detached--shell-exec-cmd as fallback.

If PROCESS-TERMINATED is non-nil, include the last input's output
even if no following prompt is found."
  ;; TODO: Need to investigate if the regexp searches are universally working
  (with-temp-buffer
    (insert output)
    (let* ((results '()))

      ;; Process inputs in order
      (goto-char (point-min))
      (cl-loop for input in inputs
        for is-last-input = (eq input (car (last inputs)))
        do
        (let* ((input-id (plist-get input :id))
                (command (plist-get input :command))
                (start-pos (point))
                (search-regexp (concat "^\\(.+?\\$\\) " (regexp-quote command) "$"))
                found-match
                prompt-text
                output-text)

          ;; Search for the original command
          (when (re-search-forward search-regexp nil t)
            (setq found-match t))

          ;; Search for altered command if not found
          (when (and (not found-match)
                  (fboundp 'detached--shell-exec-cmd))
            (goto-char start-pos)
            (let ((exec-command (detached--shell-exec-cmd command)))
              (setq search-regexp (concat "^\\(.+?\\$\\) " (regexp-quote exec-command) "$"))
              (when (re-search-forward search-regexp nil t)
                (setq found-match t))))

          ;; Extract prompt and output
          (when found-match
            (setq prompt-text (match-string 1))
            (let* ((cmd-line-end (line-end-position))
                    (output-start (1+ cmd-line-end))
                    output-end)

              ;; Find the next prompt (start of next command)
              (goto-char output-start)
              (let ((found-next-prompt (re-search-forward "^\\(.+?\\$\\) " nil t)))
                (cond
                  ;; Extract all data up until next prompt
                  (found-next-prompt
                    (setq output-end (line-beginning-position))
                    (goto-char (line-beginning-position))) ; Stay at next prompt

                  ;; Last input and process terminated extract the rest of the process output
                  ((and is-last-input process-terminated)
                    (setq output-end (point-max)))

                  ;; Last input but process still running - skip this one
                  (t
                    (setq found-match nil)) ; Don't store incomplete output
                  ))

              ;; Extract output text if we should
              (when found-match
                (setq output-text (buffer-substring-no-properties output-start output-end))
                (setq output-text (string-trim output-text))

                ;; Store the result
                (push (list :input-id input-id
                        :prompt prompt-text
                        :output output-text)
                  results))))))
      (nreverse results))))

;;;;; Shell

(defun detached--shell-exec-cmd (command)
  "Alter COMMAND to run with exec."
  ;; TODO: Should make it customizable the shell
  (format "exec sh -c %s" (shell-quote-argument command)))

(defun detached--shell-input-sender (proc string)
  "Create a `detached' process based on STRING and send to PROC."
  (with-connection-local-variables
    (if (eq 'attach (detached--get-process-config :process-mode))
      ;; Attach
      (let* ((dtach-command
               (detached--process-attach-cmd detached-process-id :return-type 'string)))
        (setq string dtach-command))
      ;; Create
      (let* ((process-id (detached-create-process string))
              (dtach-command (detached--process-create-cmd process-id :return-type 'string)))
        (setq detached-process-id process-id)
        (setq string dtach-command)))
    (detached--set-buffer-process)
    (detached-mode)
    (comint-simple-send proc string)))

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

;;;;; Eshell

(defun detached--eshell-parse-arguments (fn &rest args)
  "Override FN parser and ARGS.

  Replace the output with `detached' generated command."
  (if detached--process-config
    (let* ((command (buffer-substring-no-properties
			          eshell-last-output-end (1- (point))))
            (process-id (detached-create-process command))
            (detached-process-id process-id)
            (dtach-command (detached--process-create-cmd process-id :return-type 'list)))
      (detached--set-buffer-process)
      (detached-mode)
      dtach-command)
    (apply fn args)))

;;;;; Other

(defun detached--should-log (level)
  "Return non-nil if LEVEL is equal or more verbose than `detached-debug-level'."
  (let ((levels '((error . 1)
                   (warn . 2)
                   (info . 3)
                   (debug . 4))))
    (<= (or (cdr (assq level levels)) 0)
      (or (cdr (assq detached-debug-level levels)) 0))))

(defun detached--get-buffer-name (process-or-id mode)
  "Get the buffer-name for PROCESS-OR-ID when in MODE."
  (format "detached-process[%s]:%s" mode process-or-id))

(defun detached--file-process-id (filename)
  "Return the process-id from the FILENAME if it matches the expected pattern."
  (let* ((file (file-name-base filename))
          (prefix "detached_process_")
          (regex (concat "^" (regexp-quote prefix) "\\([0-9]+\\)$")))
    (when (string-match regex file)
      (string-to-number (match-string 1 file)))))

(defun detached--note-title-parser (content)
  "Return the title of the content."
  (string-trim
    (replace-regexp-in-string "^[*#]*\\s-*" ""
      (car (split-string content "\n")))))

(defun detached--enable-in-buffer ()
  "Function to conditionally enable `detached-mode' in current buffer."
  (when detached-process-id
    (detached-mode)
    (detached--set-buffer-process)))

(defun detached--disable-in-buffer (process-or-id)
  "Disable detached in PROCESS-OR-ID's attached buffer."
  (when-let* ((disable-modes '(shell-mode eshell-mode))
               (process-id (detached-process-id process-or-id))
               (is-command (detached-process-command-p process-id))
               (attached-buffer (detached-process-buffer process-id 'attach)))
    (with-current-buffer attached-buffer
      (when (memq major-mode disable-modes)
        (setq detached-buffer-process nil)
        (detached-mode -1)))))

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

(defun detached--get-host ()
  "Return the name of the host."
  (or (file-remote-p default-directory 'host)
    (system-name)))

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

(defvar detached-note-mode-map
  (let ((map (make-sparse-keymap)))
    map)
  "Keymap for `detached-note-mode'.")

;;;###autoload
(define-minor-mode detached-note-mode
  "Minor mode for viewing detached process notes."
  :lighter " Detached-Note"
  :keymap (let ((map (make-sparse-keymap)))
            map))

(provide 'detached)

;;; detached.el ends here
