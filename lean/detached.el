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

(declare-function org-babel-comint-wait-for-output "ob-comint")
(declare-function org-babel-comint--prompt-filter "ob-comint")
(declare-function org-babel-get-src-block-info "ob-core")
(declare-function org-babel-initiate-session "ob-core")
(declare-function org-babel-insert-result "ob-core")
(declare-function org-id-uuid "ob-macs")
(declare-function org-trim "org-macs")

(declare-function ring-ref "ring")
(declare-function ring-length "ring")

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

(defvar org-babel-src-block-regexp)
(defvar org-babel-sh-prompt)
(defvar org-babel-comint-async-buffers)
(defvar org-babel-comint-async-chunk-callback)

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
    (:width 40 :padding 4 :function detached-process-annotation :face detached-annotation-face)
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

(defcustom detached-tail-context-limit nil
  "Number of lines to limit context to when tailing.
If the value is nil use all of the context."
  :type 'integer
  :group 'detached)

(defcustom detached-metadata-annotators nil
  "An alist of functions to use for annotating metadata."
  :type 'list
  :group 'detached)

;;;;; Public

(defvar detached-process-id nil
  "The value is the id of the detached process.")

(defvar-local detached-buffer-process nil
  "If non-nil contains the id of the attached process.")

;;;;; Private

(defconst detached--db-schema '("id TEXT PRIMARY KEY"
                                "origin TEXT"
                                "command TEXT"
                                "type TEXT"
                                "log_type TEXT"
                                "dtach_type TEXT"
                                "directory TEXT"
                                "working_directory TEXT"
                                "name TEXT"
                                "annotation TEXT"
                                "attach TEXT"
                                "start_time REAL"
                                "end_time REAL"
                                "status TEXT"
                                "exit_code INTEGER"
                                "history TEXT"
                                "number_of_input INTEGER"
                                "metadata BLOB")
  "The schema of the `detached' database.")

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

;;;;; Faces

(defface detached-failure-face
  '((t :inherit error))
  "Face used to highlight failure in `detached'.")

(defface detached-annotation-face
  '((t :inherit font-lock-comment-face))
  "Face used to highlight annotation in `detached'.")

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
  :annotation - The annotation of the process (string).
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
         (annotation (plist-get args :annotation))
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
           (detached--set-process-config :annotation ,annotation)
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
  :annotation - The annotation of the process (string).
  :attach - The attach function of the process (symbol).
  :command-transformer - The command transformer function.
  :condition - The condition to evaluate the body (t or nil).
  :overrides - The overrides to use in the detached function.
  :body - The body to evaluate."
  (let ((advice-name (intern (concat "detached-" (symbol-name fn))))
        (params (seq-copy args))
        (overrides (or (plist-get args :overrides) (list (quote (_ignore t)))))
        (origin (or (plist-get :origin args) fn)))
    `(progn
       (defun ,advice-name (adviced-fn &rest adviced-args)
         "Advice for function ADVICED-FN."
         (cl-letf* (,@overrides)
           (with-detached-process ,@params
                                  :origin (quote ,origin)
                                  :body (apply adviced-fn adviced-args)))))))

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
             (not (string-match "tramp" (plist-get args :name))))
    (cond ((eq 'attach (detached--get-process-config :process-mode))
           (and detached-process-id
                (let* ((process (detached-get-process detached-process-id))
                       (dtach-command (detached--process-attach-cmd process)))
                  (setq args (plist-put args :command dtach-command)))))
          ((eq 'create (detached--get-process-config :process-mode))
           (let* ((command (funcall (detached--get-process-config :command-transformer) (plist-get args :command)))
                  (process (detached-create-process command 'local))
                  (dtach-command (detached--process-create-cmd process)))
             (setq detached-process-id (detached-process-id process))
             (setq args (plist-put args :command dtach-command))))
          ((eq 'tail (detached--get-process-config :process-mode))
           (and detached-process-id
                (let* ((process (detached-get-process detached-process-id))
                       (tail-command (detached--process-tail-cmd process)))
                  (setq args (plist-put args :command tail-command)))))
          (t (error "Invalid process mode")))
    (when-let ((buffer (get-buffer (plist-get args :buffer))))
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
      ;; TODO: When monitoring the process-directory using
      ;; `file-notify-add-watch' it starts a new process, which
      ;; unintentionally gets detached unless we guard here, is there
      ;; a more robust solution?
      (unless (string= name "gio")
        (cond ((eq 'attach (detached--get-process-config :process-mode))
               (and detached-process-id
                    (let* ((process (detached-get-process detached-process-id))
                           (dtach-command (detached--process-attach-cmd process)))
                      (setq args `(,name ,buffer ,@dtach-command)))))
              ((eq 'create (detached--get-process-config :process-mode))
               (let* ((command (funcall (detached--get-process-config :command-transformer) program-and-args))
                      (process (detached-create-process command 'remote))
                      (dtach-command (detached--process-create-cmd process)))
                 (setq detached-process-id (detached-process-id process))
                 (setq args `(,name ,buffer ,@dtach-command))))
              ((eq 'tail (detached--get-process-config :process-mode))
               (and detached-process-id
                    (let* ((process (detached-get-process detached-process-id))
                           (tail-command (detached--process-tail-cmd process)))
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
         (process-directory (detached--get-process-directory host)))
    (with-connection-local-variables
     (detached--db-add-process :id id
                               :origin (symbol-name (detached--get-process-config :origin))
                               :type (symbol-name (detached--get-process-config :process-type))
                               :log-type (symbol-name (detached--get-process-config :log-type))
                               :dtach-type (symbol-name (detached--get-process-config :dtach-type))
                               :command command
                               :directory (abbreviate-file-name process-directory)
                               :working-directory (abbreviate-file-name working-directory)
                               :name (detached--get-process-config :name)
                               :annotation (detached--get-process-config :annotation)
                               :attach (symbol-name (detached--get-process-config :attach))
                               :start-time (time-to-seconds)
                               :status "initialized"
                               :exit-code 0
                               :number-of-input 0
                               :metadata (prin1-to-string (detached--generate-metadata)))
     ;; Monitor directory where .socket and .log resides
     (unless (file-exists-p process-directory)
       (make-directory process-directory t))
     (detached--monitor-directory process-directory))
    (let ((process (detached-get-process id)))
      (detached--create-process-validator process)
      process)))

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

(defun detached-process-annotation (process)
  "Return annotation running in PROCESS."
  (or (plist-get process :annotation) ""))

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
  "Return metadatafor PROCESS."
  (plist-get process :metadata))

(defun detached-process-project-root (process)
  "Return project root of PROCESS."
  (with-temp-buffer
    (when-let* ((default-directory (detached-process-working-directory process))
                (project (project-current)))
      (project-root project))))

;;;;; Setup

(defun detached-setup ()
  "Setup integration of `detached'."
  ;; Initialize the database
  (detached-db-init)

  ;; Monitor process directories
  (detached--sync-database-with-process-directories)

  ;; Setup
  (detached-setup-core)
  (detached-setup-eshell)
  (detached-setup-async-shell-command)
  (detached-setup-compile)
  (detached-setup-python)
  (detached-setup-org-babel)
  (detached-setup-shell))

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
  ;; Advices
  (advice-add 'async-shell-command :around #'detached-async-shell-command)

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
                                                    (detached-process-command process))))))

  ;; Advices
  (advice-add 'compile :around #'detached-compile)
  (advice-add 'recompile :around #'detached-recompile))

(defun detached-setup-python ()
  "Setup integration with `python'."

  (eval-when-compile
    ;; Detached functions
    (define-detached-function run-python :process-type 'session
                              :command-transformer #'detached-command-list-transformer
                              :name "python repl")

    ;; Attach functions
    (define-detached-attach-function run-python
                                     :body (when-let ((python-process (call-interactively #'run-python)))
                                             (with-current-buffer (process-buffer python-process)
                                               (let ((comint-input-ring-file-name (detached-process-hist process :relative-path t)))
                                                 (comint-read-input-ring t))))
                                     :overrides (((symbol-function #'read-shell-command)
                                                  (lambda (&rest _args)
                                                    ;; Avoid asking and recording the command when attaching
                                                    (detached-process-command process))))))

  ;; Advices
  (advice-add 'run-python :around #'detached-run-python)

  ;; Hooks
  (add-hook 'inferior-python-mode-hook #'detached--enable-in-buffer)
  (add-hook 'inferior-python-mode-hook #'detached--comint-save-history-on-kill))

(defun detached-setup-org-babel ()
  "Setup integration with `org-babel'."

  (eval-when-compile
    ;; Detached functions
    (define-detached-function org-babel-execute:shell
                              :origin 'ob-shell
                              :log-type 'text
                              :process-type 'session
                              :dtach-type 'session
                              :name (format "ob shell file: %s, session: %s"
                                            (file-name-base (buffer-file-name))
                                            (pcase-let* ((`(,_body ,params) adviced-args))
                                              (cdr (assq :session params))))
                              :command-transformer #'detached-command-list-transformer
                              :condition (pcase-let* ((`(,_body ,params) adviced-args))
                                           (equal "t" (cdr (assq :detached params)))))
    (define-detached-function org-babel-execute:python
                              :origin 'ob-python
                              :log-type 'terminal
                              :process-type 'session
                              :dtach-type 'command
                              :name (format "ob python file: %s, session: %s"
                                            (file-name-base (buffer-file-name))
                                            (pcase-let* ((`(,_body ,params) adviced-args))
                                              (cdr (assq :session params))))
                              :command-transformer #'detached-command-list-transformer
                              :condition (pcase-let* ((`(,_body ,params) adviced-args))
                                           (equal "t" (cdr (assq :detached params)))))

    ;; Attach functions
    (define-detached-attach-function ob-shell
                                     :body (pcase-let* ((info (org-babel-get-src-block-info))
                                                        (`(,_lang ,_body ,params) info)
                                                        (session (cdr (assq :session params))))
                                             ;; Update current org file
                                             (detached-org-babel-update-results)

                                             ;; Launch a new session
                                             (when (and (not (string= session "none"))
                                                        (not (org-babel-comint-buffer-livep session)))
                                               (save-window-excursion
                                                 (shell session)))
                                             ;; Configure session buffer
                                             (when-let* ((process (detached-get-process detached-process-id))
                                                         (buffer (detached-process-buffer process)))
                                               (with-current-buffer buffer
                                                 (add-hook 'comint-output-filter-functions #'detached--org-babel-comint-async-filter nil t)
                                                 (setq-local
                                                  org-babel-comint-prompt-regexp-old comint-prompt-regexp
                                                  comint-prompt-regexp
                                                  (concat "^" (regexp-quote org-babel-sh-prompt)
                                                          " *")))))
                                     :overrides (((symbol-function #'org-babel-comint-wait-for-output) #'ignore)))

    (define-detached-attach-function ob-python
                                     :body (pcase-let* ((info (org-babel-get-src-block-info))
                                                        (`(,_lang ,_body ,params) info)
                                                        (python-shell-buffer-name (cdr (assq :session params)))
                                                        (buffer (format "*%s*" python-shell-buffer-name)))
                                             ;; Update current org file
                                             (detached-org-babel-update-results)

                                             ;; Start or setup a python buffer
                                             (run-python)

                                             ;; Make sure to have incomplete output coverted and that initialization has been done
                                             (with-current-buffer buffer
                                               (setq-local org-babel-python--initialized t)
                                               (add-hook 'comint-output-filter-functions #'detached--org-babel-comint-async-filter nil t))

                                             ;; Initialize python session
                                             (org-babel-python-initiate-session python-shell-buffer-name))))

  ;; Advices
  (advice-add 'org-babel-execute:shell :around #'detached-org-babel-execute:shell)
  (advice-add 'org-babel-execute:python :around #'detached-org-babel-execute:python)
  (advice-add 'org-babel-sh-evaluate :around #'detached--org-id-uuid)
  (advice-add 'org-babel-python-async-evaluate-session :around #'detached--org-id-uuid))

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

  ;; Hooks
  (add-hook 'shell-mode-hook #'detached--enable-in-buffer)
  (add-hook 'shell-mode-hook #'detached--comint-no-echo)
  (add-hook 'shell-mode-hook #'detached--comint-redraw-prompt)
  (add-hook 'shell-mode-hook #'detached--comint-save-history-on-kill)
  (add-hook 'shell-mode-hook #'detached--comint-set-history)

  ;; Advices
  (advice-add 'shell-cd :around #'detached--shell-update-working-directory)
  (advice-add 'shell :around #'detached--shell-override-history))

;;;;; Other

(defun detached-db-init ()
  "Initialize the detached database."
  (if (file-exists-p detached-db-file)
      (setq detached--db-connection (sqlite-open detached-db-file))
    (setq detached--db-connection (sqlite-open detached-db-file))
    (sqlite-execute detached--db-connection
                    (format "CREATE TABLE processes (%s);"
                            (string-join detached--db-schema ", ")))))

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
  (setq detached--buffer-history-count (1+ detached--buffer-history-count))

  ;; Update session
  (when-let* ((id (plist-get detached-buffer-process :id))
              (process (detached-get-process id))
              (is-session (detached-process-session-p process)))

    ;; Write history to file
    (let ((comint-input-ring-file-name (detached-process-hist process)))
      (comint-write-input-ring))

    ;; Update process
    (detached--db-update-process-value :id id
                                       :key "number_of_input"
                                       :value (1+ (detached-process-number-of-input process)))))

(defun detached-process-get-metadata-value (process key)
  "Return metadata value for KEY off PROCESS."
  (alist-get key (detached-process-metadata process) 0 0 #'string=))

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
                 (tramp-histfile-override nil)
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
                                            (tramp-histfile-override nil)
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
                                                             (delete-file (detached-process-socket process :relative-path t)))))))))

(defun detached-cleanup-sockets ()
  "Delete sockets which are not possible to connect to.

For unknown reason some sockets exists even if a computer has been
rebooted, this causes them to show up in detached as running
indenfintely.  This function can be called to cleanup such sockets."
  ;; TODO: Understand why sockets sometimes remains
  (interactive)
  (when-let* ((processes (seq-filter #'detached-process-running-p
                                     (detached-get-processes))))
    (seq-do #'detached-maybe-cleanup-socket processes)))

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

(defun detached-annotate-process (process)
  "Annotate PROCESS."
  (interactive (list
                (detached-select-process)))
  (when-let* ((annotation (read-string "Annotation: " (detached-process-annotation process))))
    ;; If empty string send nil to database
    (detached--db-update-process-value :id (detached-process-id process)
                                       :key "annotation"
                                       :value (unless (string-empty-p annotation) annotation))))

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
         :body (shell buffer))))))

(defun detached-shell-command ()
  "Start a detached process in `shell'."
  (interactive nil shell-mode)
  (with-detached-process
   :origin 'shell
   :body (let ((comint-input-sender #'detached--shell-input-sender))
           (comint-send-input))))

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

(defun detached-db-sync-directory (directory)
  "Sync database with DIRECTORY.

Update all processes which resides in DIRECTORY."
  (interactive (list
                (completing-read "Select directory: "
                                 (detached-get-process-directories))))
  (let* ((processes (detached-get-processes))
         (directory-processes
          (seq-filter (lambda (it) (string= directory (plist-get it :directory)))
                      processes)))

    ;; Verify running processes
    (thread-last directory-processes
                 (seq-remove (lambda (it) (string= "terminated" (plist-get it :status))))
                 (seq-remove (lambda (it) (file-exists-p (detached-process-socket it))))
                 (seq-do (lambda (it) (detached--db-update-process-value :id (plist-get it :id) :key "status" :value "terminated"))))

    ;; Delete missing processes
    (thread-last directory-processes
                 (seq-filter (lambda (it) (string= "terminated" (plist-get it :status))))
                 (seq-remove (lambda (it) (file-exists-p (detached-process-log it))))
                 (seq-do (lambda (it) (detached--db-delete-process :id (plist-get it :id)))))))

;;;;; Org

(defun detached-org-babel-update-results ()
  "Update `detached' results in the current buffer."
  (interactive nil org-mode)
  (let ((regexp (rx "detached-process:" (group (regexp ".*?")) ":" (regexp ".*"))))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward regexp nil t)
        (detached--org-babel-update-result (match-string 0))))))

;;;;; Context process

(defun detached-annotate-in-buffer ()
  "Annotate process in buffer."
  (interactive nil detached-mode)
  (if-let* ((detached-display-buffer-action '(display-buffer-same-window))
            (process-id (plist-get detached-buffer-process :id))
            (process (detached-get-process process-id)))
      (detached-annotate-process process)
    (message "No detached process in current context")) )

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
      command)))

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
  (let* ((socket (detached-process-socket process
                                          :relative-path t))
         (command `(,detached-dtach-program "-a" ,socket)))
    (if (eq 'list return-type)
        command
      (string-join command " "))))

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

(defun detached--parse-exit-code (process)
  "Parse PROCESS log and return its exit code.

The default value is 0 if no exit code is found in the log."
  (if (string= "text"(detached-process-log-type process))
      0
    (let ((regexp (rx "[COMMAND_EXIT_CODE=\"" (group (one-or-more digit)) "\"]")))
      (with-temp-buffer
        (insert-file-contents (detached-process-log process))
        (goto-char (point-max))
        (forward-line -1)
        (beginning-of-line)
        (if (search-forward-regexp regexp nil t)
            (string-to-number (match-string 1))
          0)))))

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
  "Save history from current comint process."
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
              (is-session (detached-process-session-p process)))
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
                                       :value (car args)))
  (apply fn args))

(defun detached--shell-override-history (orig-fun &rest args)
  "Disable shell history before calling ORIG-FUN with ARGS.

To avoid having the shell history being cluttered with dtach commands
the `comint-input-ring' is used instead to the record the history."
  (cl-letf (((getenv "HISTFILE") ""))
    (apply (if (called-interactively-p 'any)
               #'funcall-interactively #'funcall)
           orig-fun
           args)))

;;;;; Monitoring

(defun detached--monitor-directory (directory)
  "Monitor the DIRECTORY where a detached processes socket is stored."
  (let ((is-monitored (alist-get directory
                                 detached--monitored-directories
                                 nil nil #'string=)))
    (unless is-monitored
      (push
       `(,directory . ,(file-notify-add-watch directory
                                              '(change)
                                              #'detached--monitor-handler))
       detached--monitored-directories))))

(defun detached--sync-database-with-process-directories ()
  "Synchronize the status of the processes in the database with the directories."
  (let* ((processes (detached-get-processes))
         (process-directories (thread-last processes
                                           (seq-map #'detached-process-directory)
                                           (seq-uniq))))
    (seq-do (lambda (directory)
              (pcase (detached--directory-status directory)
                ('exists (and (detached--monitor-directory directory)
                              (thread-last processes
                                           (seq-filter (lambda (it)
                                                         (string= directory (detached-process-directory it))))
                                           (seq-do #'detached--process-sync-status))))
                ('missing (thread-last processes
                                       (seq-filter (lambda (it)
                                                     (string= directory (detached-process-directory it))))
                                       (seq-do (lambda (it) (detached--db-delete-process :id (plist-get it :id))))))
                ('unreachable (message "`detached' process directory %s unreachable" directory))))
            process-directories)))

(defun detached--process-sync-status (process)
  "Synchronize the status of PROCESS."
  ;; Deduce status
  (let* ((status
          (cond ((file-exists-p (detached-process-socket process)) 'running)
                ((file-exists-p (detached-process-log process)) 'terminated)
                (t 'deleted))))
    ;; Take action
    (cond ((eq 'deleted status) (detached--db-delete-process :id (detached-process-id process)))
          ((eq 'running status) (unless (string= "running" (detached-process-status process))
                                  (detached--db-update-process-value :id (detached-process-id process)
                                                                     :key "status"
                                                                     :value "running")))
          ((eq 'terminated status) (unless (string= "terminated" (detached-process-status process))
                                     (let ((end-time
                                            (time-to-seconds
                                             (file-attribute-modification-time
                                              (file-attributes
                                               (detached-process-log process))))))
                                       (detached--terminated-process process end-time)))))))

(defun detached--directory-status (directory)
  "Return the status of the DIRECTORY."
  (condition-case nil
      (cl-letf* (((symbol-function 'pop-to-buffer) #'ignore)
                 ((symbol-function 'message) #'ignore))
        (if (file-exists-p directory)
            'exists
          'missing))
    (file-error 'unreachable)))

(defun detached--create-process-validator (process)
  "Create a function to validate PROCESS.

It can take some time for a dtach socket to be created.  Therefore all
processes are created with status initialized.  This function creates a
function to verify that a process was started correctly.  If the
process is missing its deleted from the database."
  (run-with-timer detached-dtach-socket-creation-delay
                  nil
                  (lambda ()
                    (if-let* ((log-missing-p (not (file-exists-p (detached-process-log process)))))
                        (detached--db-delete-process :id (detached-process-id process))
                      (when-let ((has-socket (file-exists-p (detached-process-socket process)))
                                 (is-initialized (string= "initialized" (detached-process-status process))))
                        ;; HACK: We don't expect this to happen
                        ;; `file-notify-add-watch' should have caught
                        ;; the .socket creation but for some reason it
                        ;; doesn't sometimes, needs more
                        ;; investigation. This mitigates the issue
                        ;; somewhat.
                        (detached--db-update-process-value :id (detached-process-id process)
                                                           :key "status"
                                                           :value "running"))))))

(defun detached--terminated-process (process &optional end-time)
  "PROCESS has been terminated.

Optionally provide the END-TIME to register in the database."

  ;; Update database
  (detached--db-terminate-process :id (detached-process-id process)
                                  :exit-code (detached--parse-exit-code process)
                                  :end-time (or end-time (time-to-seconds)))
  (setq process (detached-get-process (detached-process-id process)))

  ;; Write history
  ;; TODO: Let's see if there is a need for a more generic solution
  (detached--comint-write-history process)

  ;; Shutdown tail processes
  (detached--terminate-tail-process process)

  ;; Disable in specific buffers
  (detached--disable-in-buffer process)

  ;; Notification
  (funcall detached-notification-function process))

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

(defun detached--monitor-handler (event)
  "Act on EVENT in a detached process directory."
  (pcase-let* ((`(,_ ,action ,file) event))
    ;; Process is terminated
    (when (and (eq action 'deleted)
               (string= "socket" (file-name-extension file)))
      (let ((process (detached-get-process (file-name-base file))))
        (detached--terminated-process process)))

    ;; Process is running
    (when (and (eq action 'created)
               (string= "detached" (file-name-extension file)))
      (detached--db-update-process-value :id (file-name-base file)
                                         :key "status"
                                         :value "running"))

    ;; Process is deleted
    (when (and (eq action 'deleted)
               (string= "detached" (file-name-extension file)))
      (detached--db-delete-process :id (file-name-base file)))))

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
                                         annotation
                                         attach
                                         start-time
                                         end-time
                                         status
                                         exit-code
                                         history
                                         number-of-input
                                         metadata)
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
ANNOTATION is a user defined annotation of the process.
ATTACH is the function to use when attaching to the process.
START-TIME is the time the process started.
END-TIME is the time the process ended.
STATUS is the state of the process.
EXIT-CODE is the exit code of the process.
HISTORY is the history of the process.
NUMBER-OF-INPUT is the number of inputs the process has received.
METADATA is additional information about the process."
  (let ((rows '("id" "origin" "command" "type" "log_type" "dtach_type"
                "directory" "working_directory" "name" "annotation"
                "attach" "start_time" "end_time" "status" "exit_code"
                "history" "number_of_input" "metadata")))
    (sqlite-execute detached--db-connection
                    (format "INSERT INTO processes (%s) VALUES (%s);"
                            (string-join rows ", ")
                            (string-join (make-list (length rows) "?") ", "))
                    `(,id ,origin ,command ,type ,log-type ,dtach-type
                          ,directory ,working-directory ,name ,annotation
                          ,attach ,start-time ,end-time ,status ,exit-code
                          ,history ,number-of-input ,metadata))))

(cl-defun detached--db-delete-process (&key id)
  "Delete the process with ID."
  (sqlite-execute detached--db-connection
                  "DELETE FROM processes WHERE id = ?;"
                  `(,id)))

(cl-defun detached--db-terminate-process (&key id exit-code end-time)
  "Update the process with ID's EXIT-CODE and END-TIME."
  (sqlite-execute detached--db-connection
                  "UPDATE processes SET status = 'terminated', exit_code = ?, end_time = ? WHERE id = ? AND status != 'terminated';"
                  `(,exit-code ,end-time ,id)))

(cl-defun detached--db-update-process-value (&key id key value)
  "Update the value of KEY to VALUE for the process with ID."
  (sqlite-execute detached--db-connection
                  (format "UPDATE processes SET %s = ? WHERE id = ?;"
                          key)
                  `(,value ,id)))

(defun detached-get-process-directories ()
  "Return a list of all process directories."
  (let ((processes (detached-get-processes)))
    (thread-last processes
                 (seq-map (lambda (it) (plist-get it :directory)))
                 (seq-uniq))))

(defun detached--db-process-to-plist (process)
  "Parse a PROCESS list into a property list."
  (pcase-let* ((`(,id ,origin ,command ,type ,log-type ,dtach-type
                      ,directory ,working-directory ,name
                      ,annotation ,attach ,start-time ,end-time
                      ,status ,exit-code ,history ,number-of-input ,metadata)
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
          :annotation ,annotation
          :attach ,attach
          :start-time ,start-time
          :end-time ,end-time
          :status ,status
          :exit-code ,exit-code
          :history ,history
          :number-of-input ,number-of-input
          :metadata ,(read metadata))))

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

;;;;; Org

(defun detached--org-babel-update-result (org-uuid)
  "Update result of PROCESS-ID and ORG-UUID."
  (when-let* ((process (detached--org-uuid-to-process org-uuid))
              (result (detached--org-babel-get-result org-uuid)))
    (save-excursion
      (when (re-search-backward org-babel-src-block-regexp)
        (detached--org-babel-insert-result process
                                           result)))))

(defun detached--org-babel-ended-uuids (output)
  "Return all the ended uuids in OUTPUT."
  (let* ((regexp (rx "end_detached-process:" (group (regexp ".*?")) ":" (regexp ".*")))
         (uuids nil))
    (with-temp-buffer
      (insert output)
      (goto-char (point-min))
      (while (re-search-forward regexp nil t)
        (push (string-remove-prefix "end_" (match-string 0)) uuids)))
    uuids))

(defun detached--org-babel-incomplete-uuids (uuids)
  "From the list of UUIDS return the ones that has incomplete output."
  (thread-last uuids
               (seq-remove (lambda (uuid)
                             (when-let* ((process (detached--org-uuid-to-process uuid))
                                         (buffer (detached-process-buffer process)))
                               (with-current-buffer buffer
                                 ;; Here we first make sure that
                                 ;; org-babel-comint-async-filter has
                                 ;; been setup, otherwise we need to
                                 ;; handle all ended uuids. If its
                                 ;; there we only need to bother with
                                 ;; the ones that have a missing start
                                 ;; header in the comint buffer
                                 (when (member 'org-babel-comint-async-filter comint-output-filter-functions)
                                   (save-excursion
                                     (goto-char (point-min))
                                     (search-forward (concat "start_" uuid) nil t))
                                   uuids)))))))

(defun detached--org-babel-comint-async-filter (output)
  "Search through OUTPUT and act on ended commands."
  (when-let* ((uuids (detached--org-babel-ended-uuids output))
              (incomplete-uuids (detached--org-babel-incomplete-uuids uuids)))
    (seq-do (lambda (uuid)
              (when-let* ((result (detached--org-babel-get-result uuid)))
                (detached--org-babel-buffer-with-uuid uuid)))
            incomplete-uuids)))

(defun detached--org-babel-buffer-with-uuid (uuid)
  "Return the org buffer containing UUID."
  (thread-last (buffer-list)
               (seq-filter (lambda (it)
                             (with-current-buffer it
                               (eq 'org-mode major-mode))))
               (seq-find (lambda (it)
                           (with-current-buffer it
                             (save-excursion
                               (goto-char (point-min))
                               (when (search-forward uuid nil t)
                                 (detached--org-babel-update-result uuid))))))))


(defun detached--org-babel-insert-result (process result)
  "Insert PROCESS's RESULT in the current buffer."
  (let* ((info (org-babel-get-src-block-info))
         (params (nth 2 info))
         (result-params
          (cdr (assq :result-params params)))
         (default-directory (detached-process-working-directory process)))
	(org-babel-insert-result
     result result-params info)))

(defun detached--org-babel-get-result (org-uuid)
  "Return the result of the detached ORG-UUID."
  (when-let* ((process (detached--org-uuid-to-process org-uuid)))
    (let ((begin nil)
          (end nil)
          (result nil))
      (with-temp-buffer
        (insert-file-contents (detached-process-log process))
        (goto-char (point-min))
        ;; Find the start of the identifier
        (when (re-search-forward (concat "start_" org-uuid "\n") nil t)
          (setq begin (match-end 0))
          ;; Find the end of the identifier
          (when (re-search-forward (concat ".*" "end_" org-uuid) nil t)
            ;; Extract the text in between
            (setq end (match-beginning 0))
            (setq result (buffer-substring begin end)))))
      ;; TODO: Implement more generic solution for formatting
      (when-let* ((process (detached--org-uuid-to-process org-uuid))
                  (regexp (pcase (detached-process-origin process)
                            ('ob-shell (progn (require 'ob-shell) org-babel-sh-prompt))
                            ('ob-python "^>>> ")
                            (_ nil))))
        (setq result (org-trim (string-join (mapcar #'org-trim (org-babel-comint--prompt-filter result regexp)) "\n") "\n")))
      result)))

(defun detached--org-uuid-to-process (org-uuid)
  "Take a detached ORG-UUID and return its process."
  (when-let* ((regexp (rx "detached-process:" (group (regexp ".*?")) ":" (regexp ".*")))
              (is-a-match (string-match regexp org-uuid))
              (process-id (match-string 1 org-uuid)))
    (detached-get-process process-id)))

(defun detached--org-id-uuid (fn &rest args)
  "Advice to alter the uuid to use before calling FN with ARGS."
  (pcase-let* ((`(,session ,_body ,_params ,_stdin ,_cdmline) args))
    (if-let ((id (and session
                      (with-current-buffer session
                        (plist-get detached-buffer-process :id)))))
        (cl-letf* ((uuid (org-id-uuid))
                   ((symbol-function #'org-id-uuid)
                    (lambda () (format "detached-process:%s:%s"id uuid))))
          (apply fn args))
      (apply fn args))))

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

(provide 'detached)

;;; detached.el ends here
