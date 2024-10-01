;;; detached --- A package which implements support for detached processes -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'detached-db)
(require 'filenotify)

;;;; Variables

;;;;; Custom

(defcustom detached-dtach-program "dtach"
  "The program to use for detaching processes."
  :type 'string
  :group 'detached)

(defcustom detached-process-directory (expand-file-name "detached" temporary-file-directory)
  "The directory where detached processes are stored."
  :type 'directory
  :group 'detached)

(defcustom detached-process-shell "bash"
  "The shell to use for detached processes."
  :type 'string
  :group 'detached)

;;;;; Public

(defvar detached-process nil ;; TODO: Deprecate
  "The value is t when a detached process should be created.")

(defvar detached-process-config nil
  "The value when non-nil contains the configuration for a detached process.")

(defvar detached-enabled nil
  "The value is t when a `detached' process should be used.")

(defvar detached-process-mode nil
  "The value describes the mode which is either attach or create.")

(defvar detached-process-id nil
  "The value is the id of the detached process.")

(defvar detached-current-process nil
  "The value is a process if one exists in the current scope.")

(defvar detached-command-transformer nil
  "Transformer function of commands.")

(defvar detached-origin nil
  "The value defines the origin which uses `detached'.")

(defvar detached-log-type nil
  "The type of log to record of the `detached' process.  Values are
  either terminal or text.")

(defvar detached-process-type nil
  "The value is the type of `detached' process.")

(defvar detached-dtach-type nil
  "The value is the type used when creating the dtach process.")

(defvar-local detached-attached-process nil
  "If non-nil contains the id of the attached process.")

;;;;; Private

(defvar detached--watched-directories nil
  "The file notification handle for detached process directories.")

(defvar detached--process-type nil
  "Specifying the type of detached process to create.")

;;;; Functions

;;;; Start processes

(defun detached-start-process-shell-command (fn &rest args)
  "Advice around `start-process-shell-command'.

The function will either create or attach to a detached process.  The
advice will alter the command accordingly before calling FN with
ARGS."
  (pcase-let* ((`(,name ,buffer ,command) args)
               (id (detached--create-process-id command))
               (detached--process-type 'command)
               (dtach-command (detached--get-dtach-command id command)))
    (if (not detached-process)
        (apply fn args)
      (detached-watch-directory detached-process-directory)
      (detached-db-add-process :id id
                               :type (symbol-name detached--process-type)
                               :command command
                               :directory detached-process-directory
                               :working-directory default-directory)
      (setq args `(,name ,buffer ,dtach-command))
      (setq detached-process-id id)
      (with-current-buffer buffer
        (setq detached-attached-process id)
        (detached-mode))
      (apply fn args))))

(defalias 'detached-start-file-process-shell-command 'detached-start-process-shell-command
  "Advice around `start-file-process-shell-command'.

The function will either create or attach to a detached process.  The
advice will alter the command accordingly before calling FN with
ARGS.

This function is used by `async-shell-command'.")

(defun detached-make-process (fn &rest args)
  "Advice around `make-process'.

The function will either create or attach to a detached process.  The
advice will alter the command accordingly before calling FN with
ARGS."
  ;; TODO: Make dtach command solution more generic to avoid code duplication here
  (when (and (detached-process-config :enabled)
             (not (file-remote-p default-directory))
             (not detached-current-process)
             (not (string-match "tramp" (plist-get args :name))))
    (if (eq 'attach (detached-process-config :process-mode))
        ;; Attach
        (setq args (plist-put args :command (detached-process-attach-cmd
                                             detached-current-process)))
      ;; Create
      ;; TODO: Use `detached-dtach-type' and `detached-log-typ' to generate a more customized dtach-command
      (let* ((command (funcall (detached-process-config :command-transformer) (plist-get args :command)))
             (id (detached--create-process-id command))
             ;; Using script
             (dtach-command
              `("dtach" "-c"
                ,(expand-file-name (concat id ".socket") detached-process-directory)
                "-z" "-r" "none" "bash" "-c"
                ,(format "script --quiet --flush --return --log-out %s%s"
                         (expand-file-name (concat id ".log") detached-process-directory)
                         (format " --command \"%s\"" command)))))
        (unless (file-exists-p detached-process-directory)
          (make-directory detached-process-directory t))
        (detached-watch-directory detached-process-directory)
        (detached-db-add-process :id id
                                 :type (symbol-name detached--process-type)
                                 :command command
                                 :directory detached-process-directory
                                 :working-directory default-directory)
        (setq args (plist-put args :command dtach-command)))))
  (apply fn args))

(defun detached-start-file-process (fn &rest args)
  "Advice around `start-file-process'.

The function will either create or attach to a detached process.  The
advice will alter the command accordingly before calling FN with
ARGS."
  ;; TODO: The following works for remote `compile'
  ;; TODO: Need to make it work generally
  (when (and detached-enabled
             (file-remote-p default-directory))
    (pcase-let* ((`(,name ,buffer . ,program-and-args) args))
      (let* ((command (funcall detached-command-transformer program-and-args))
             (id (detached--create-process-id command))
             (dtach-command
              `("-c" ,(format "dtach -c dtach.socket bash -c \"%s\"" command))))
        (unless (file-exists-p detached-process-directory)
          (make-directory detached-process-directory t))
        (detached-watch-directory detached-process-directory)
        (detached-db-add-process :id id
                                 :type (symbol-name detached--process-type)
                                 :command "bash"
                                 :directory detached-process-directory
                                 :working-directory default-directory)
        (setq detached-process-id id)
        (setq detached-current-process (detached-db-get-process :id id))
        (with-current-buffer buffer
          (setq detached-attached-process detached-process-id))
        (setq args `(,name ,buffer "/bin/bash" ,@dtach-command)))))
  
  ;; TODO: Consider deprecating this function
  (when (and detached-process nil)
    (pcase-let* ((`(,name ,buffer . ,program-and-args) args))
      (if (eq 'attach detached-process-mode)
          ;; Attach
          (let* ((id (plist-get detached-current-process :id))
                 (dtach-command
                  `("-a"
                    ,(expand-file-name (concat id ".socket") detached-process-directory))))
            (setq args `(,name ,buffer "dtach" ,@dtach-command)))
        ;; Create
        (let* ((command (funcall detached-command-transformer program-and-args))
               (id (detached--create-process-id command))
               ;; For run-python with simple setup
               (dtach-command
                `("-c"
                  ,(expand-file-name (concat id ".socket") detached-process-directory)
                  "-z" "-r" "none" "bash" "-c"
                  ,(format "{ python3 -i; } 2>&1 | tee %s"
                           (expand-file-name (concat id ".log") detached-process-directory))))
               ;; For run-python with script, this seems to work better, even though the logs will get noisy
               (dtach-command
                `("-c"
                  ,(expand-file-name (concat id ".socket") detached-process-directory)
                  "-z" "-r" "none" "bash" "-c"
                  ,(format "script --quiet --flush --return --log-out %s%s"
                           (expand-file-name (concat id ".log") detached-process-directory)
                           (format " --command \"%s\"" "python3 -i"))))
               ;; For org-babel-sh
               (dtach-command
                `("-c"
                  ,(expand-file-name (concat id ".socket") detached-process-directory)
                  "-z" "-r" "none" "bash" "-c"
                  ,(format "{ bash -i; } 2>&1 | tee %s"
                           (expand-file-name (concat id ".log") detached-process-directory))))
               (dtach-command
                (if (eq 'command detached-dtach-type)
                    `("-c"
                      ,(expand-file-name (concat id ".socket") detached-process-directory)
                      "-z" "-r" "none" "bash" "-c"
                      ,(format "script --quiet --flush --return --log-out %s%s"
                               (expand-file-name (concat id ".log") detached-process-directory)
                               (format " --command \"%s\"" command))))))
          (unless (file-exists-p detached-process-directory)
            (make-directory detached-process-directory t))
          (detached-watch-directory detached-process-directory)
          (detached-db-add-process :id id
                                   :type (symbol-name detached--process-type)
                                   :command "bash"
                                   :directory detached-process-directory
                                   :working-directory default-directory)
          (setq detached-process-id id)
          (with-current-buffer buffer
            (setq detached-attached-process detached-process-id))
          (setq args `(,name ,buffer "dtach" ,@dtach-command))))))
  
  (apply fn args))

;;;;; Advice functions

(defun detached-process-config (key)
  "Return the value for KEY."
  (plist-get detached-process-config key))

(defun detached-compile (fn &rest args)
  "Advice to enable `detached' process before calling FN with ARGS."
  (let ((detached-process-config
         `(:enabled t
                    :origin compile
                    :log-type terminal
                    :process-type command
                    :process-mode create
                    :dtach-type command
                    :command-transformer
                    ,(lambda (command)
                       (pcase-let ((`(,shell ,shell-flag ,args) command))
                         args))))
        (detached-process-id nil)
        (detached-current-process nil))
    (apply fn args)))

(defun detached-async-shell-command (fn &rest args)
  "Advice to enable `detached' process before calling FN with ARGS."
  (let ((detached-process-config
         `(:enabled t
                    :origin async-shell-command
                    :log-type terminal
                    :process-type command
                    :process-mode create
                    :dtach-type command
                    :command-transformer
                    ,(lambda (command)
                       (pcase-let ((`(,shell ,shell-flag ,args) command))
                         args)))
         (detached-process-id nil)
         (detached-current-process nil))
        (apply fn args))))

(defun detached-run-python (fn &rest args)
  "Advice to enable `detached' process before calling FN with ARGS."
  (let ((detached-process-config
         `(:enabled t
                    :origin run-python
                    :log-type terminal
                    :process-type session
                    :process-mode create
                    :dtach-type command
                    :command-transformer
                    ,(lambda (command)
                       (string-join command " "))))
        (detached-process-id nil)
        (detached-current-process nil))
    ;; TODO: The log doesn't contain the prompt for the python
    ;; interpreter, can that be solved?
    (apply fn args)))

(defun detached-org-babel-sh (fn &rest args)
  "Advice to enable `detached' process before calling FN with ARGS."
  (pcase-let* ((`(,body ,params) args)
               (detached (equal "t" (cdr (assq :detached params)))))
    (if detached
        (let ((detached-process-config
               `(:enabled t
                          :origin org-babel-sh
                          :log-type text
                          :process-type session
                          :process-mode create
                          :dtach-type session
                          :command-transformer
                          ,(lambda (_command)
                             (concat "bash" " -i"))))
              (detached-process-id nil)
              (detached-current-process nil))
          (apply fn args))
      (apply fn args))))

(defun detached-dired-rsync (fn &rest args)
  "Advice to enable `detached' process before calling FN with ARGS."
  ;; TODO: Move out from package and into config and README
  (let ((detached-process-config
         `(:enabled t
                    :origin dired-rsync
                    :log-type text
                    :process-type session
                    :process-mode create
                    :dtach-type session
                    :command-transformer
                    ,(lambda (command)
                       (pcase-let ((`(,_shell-file-name ,_shell-command-switch ,command) command))
                         command))))
        (detached-process-id nil)
        (detached-current-process nil))
    (apply fn args)))

(defun detached-org-babel-sh-id (fn &rest args)
  "Advice to alter the uuid to use before calling FN with ARGS."
  (pcase-let* ((`(,session ,body ,params ,stdin ,cdmline) args))
    (if-let ((id (and session
                      (with-current-buffer session
                        detached-attached-process))))
        (cl-letf* ((uuid (org-id-uuid))
                   ((symbol-function #'org-id-uuid) (lambda () (format "%s:%s"id uuid))))
          (apply fn args))
      (apply fn args))))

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

;;;;; Getter functions processes

(defun detached-create-process (command)
  "Create a detached process for COMMAND."
  (let* ((id (detached--create-process-id command)))
    ;; TODO: Replace with detached-with-connection-local-variables
    (with-connection-local-variables
     (detached-db-add-process :id id
                              :process-type (detached-process-config :process-type)
                              :origin (detached-process-config :origin)
                              :log-type (detached-process-config :log-type)
                              :dtach-type (detached-process-config :dtach-type)
                              :command command
                              :directory detached-process-directory
                              :working-directory default-directory)
     ;; Monitor directory where .socket and .log resides
     (unless (file-exists-p detached-process-directory)
       (make-directory detached-process-directory t))
     (detached-watch-directory detached-process-directory))
    (detached-db-get-process id)))

(cl-defun detached-process-create-cmd (process &key (return-type list))
  "Return command to create a `detached' PROCESS.

Optionally specify the RETURN-TYPE."
  (let ((command  (if (eq (detached-process-log-type process) 'terminal)
                      `(,detached-dtach-program
                        "-c" ,(detached-process-socket process)
                        "-z" "-r" "none" ,detached-process-shell "-c"
                        ,(detached-process-script process))
                    `(,detached-dtach-program
                      "-c" ,(detached-process-socket process)
                      "-z" "-r" "none" ,detached-process-shell "-c"
                      ,(detached-process-tee process)))))
    (if (eq 'list return-type)
        command
      (string-join command " "))))

(defun detached-process-script-cmd (process)
  "Return script command for creating a PROCESS."
  ;; TODO: Need to support extra escape charachters here as well for m-x shell
  (format "script --quiet --flush --return --log-out %s%s"
          (detached-process-log process :relative-path t)
          (if (eq 'command (detached-process-dtach-type process))
              (format " --command \"%s\"" (detached-process-command process))
            "")))

(defun detached-process-tee-cmd (process)
  "Return tee command for creating a PROCESS."
  ;; TODO: Need to support extra escape charachters here as well for m-x shell
  (format "{ %s; } 2>&1 | tee %s"
          (if (eq 'command (detached-process-dtach-type process))
              (format "%s -c \"%s\""
                      detached-process-shell
                      (detached-process-command process))
            (detached-process-command process))
          (detached-process-log process :relative-path t)))

(defun detached-process-attach-cmd (process)
  "Return command to attach to PROCESS."
  (let* ((socket (detached-process-socket process
                                          :relative-path t)))
    `(,detached-dtach-program "-a" ,socket)))

(cl-defun detached-process-socket (process &key (relative-path nil))
  "Return path to socket for PROCESS.

Make the path relative to the process host if RELATIVE-PATH is t."
  (detached-process--file process :extension ".socket" :relative-path relative-path))

(cl-defun detached-process-log (process &key (relative-path nil))
  "Return path to log for PROCESS.

Make the path relative to the process host if RELATIVE-PATH is t."
  (detached-process--file process :extension ".log" :relative-path relative-path))

(defun detached-process-id (process)
  "Return id for PROCESS."
  (plist-get process :id))

(defun detached-process-remote-p (process)
  "Return t if PROCESS is running on a remote host."
  (file-remote-p
   (detached-process-directory process)))

(defun detached-process-dtach-type (process)
  "Return dtach type for PROCESS."
  (plist-get process :dtach-type))

(cl-defun detached-process-directory (process)
  "Return PROCESS directory."
  (plist-get process :directory))

(defun detached-process-command (process)
  "Return command running in PROCESS."
  (plist-get process :command))

(cl-defun detached-process--file (process &key extension (relative-path nil))
  "Return path to file with EXTENSION for PROCESS.

Make the path relative to the process host if RELATIVE-PATH is t."
  ;; TODO: Move to support section
  (let* ((file (expand-file-name (concat (detached-process-id process) extension)
                                 (detached-process-directory process))))
    (if (and relative-path (detached-process-remote-p process))
        (string-remove-prefix (file-remote-p (detached-process-directory process)) file)
      file)))

;;;;; Other

(defun detached-select-process ()
  "Select a `detached' process."
  (when-let* ((processes (seq-map #'detached-process-id (detached-db-get-processes)))
              (id (completing-read "Select process: " processes)))
    (detached-db-get-process :id id)))

(defun detached-sync-local-directories ()
  "Sync all local `detached' directories."
  (let* ((directories (detached-db-get-process-directories)))
    (thread-last directories
                 (seq-remove (lambda (it) (file-remote-p it)))
                 (seq-do #'detached-db-sync-directory))))

(defun detached-monitor-local-directories ()
  "Monitor all local `detached' directories."
  (let* ((directories (detached-db-get-process-directories)))
    (thread-last directories
                 (seq-remove (lambda (it) (file-remote-p it)))
                 (seq-do #'detached-watch-directory))))

;;;; Commands

(defun detached-org-babel-sh-attach ()
  "Attach to a `detached' org-babel-sh process."
  (interactive)
  (let ((detached-process-config
         `(:enabled t
                    :process-mode attach))
        (detached-current-process (detached-select-process)))
    (cl-letf* (((symbol-function #'org-babel-comint-wait-for-output) #'ignore))
      (org-babel-initiate-session))))

(defun detached-run-python-attach ()
  "Attach to a `detached' python process."
  (interactive)
  (let ((detached-process-config
         `(:enabled t
                    :process-mode attach))
        (detached-current-process (detached-select-process)))
    (call-interactively #'run-python)))

(defun detached-shell-command ()
  "Start a `detached' process of type command."
  (interactive nil 'shell-mode) ;; TODO: Byte compilation complains about this form
  (let* ((comint-input-sender #'detached--shell-input-sender)
         (detached--process-type 'command))
    (comint-send-input)))

(defun detached-shell-session ()
  "Start a `detached' process of type session."
  (interactive nil 'shell-mode)
  (let* ((comint-input-sender #'detached--shell-input-sender)
         (detached--process-type 'session))
    (comint-send-input)))

(defun detached-shell-attach-to-process ()
  "Attach to a `detached' process."
  (interactive nil 'shell-mode)
  (when-let* ((process (detached-select-process))
              (command (detached-process-attach-cmd process)))
    (detached-mode)
    (setq detached-attached-process (detached-process-id process))
    ;; TODO: Make this more stealthy
    (insert command)
    (comint-send-input)))

(defun detached-shell-detach-process ()
  "Detach current `detached' process."
  (interactive nil 'shell-mode)
  (when-let* ((is-attached detached-attached-process)
              (shell-process (get-buffer-process (current-buffer))))
    (comint-simple-send shell-process "\C-\\")
    ;; Disable detached mode
    (detached-mode -1)
    (setq detached-attached-process nil)))

(defun detached-view-process-output ()
  "View the output of a `detached' process."
  (interactive)
  (when-let* ((process (detached-select-process))
              (log (detached-process-log process)))
    ;; TODO: Improve opening of file, add parsing etc.
    (find-file-other-window log)))

(defun detached-tail-process-output ()
  "Tail the output of a `detached' process."
  (interactive)
  (when-let* ((process (detached-select-process))
              (log (detached-process-log process)))
    (find-file-other-window log)
    (auto-revert-tail-mode)))

(defun detached-open-process-directory ()
  "Open the detached process directory.
If multiple exists in the database the user can select which one to open."
  (interactive)
  (when-let ((directories (detached-db-get-process-directories)))
    (if (= (length directories) 1)
        (find-file (car directories))
      (when-let ((directory (completing-read "Select directory: " directories)))
        (find-file directory)))))

(defun detached-db-sync-directory (directory)
  "Sync database with DIRECTORY.

Update all processes which resides in DIRECTORY."
  (interactive (list
                (completing-read "Select directory: "
                                 (detached-db-get-process-directories))))
  (let* ((processes (detached-db-get-processes))
         (directory-processes
          (seq-filter (lambda (it) (string= directory (plist-get it :directory)))
                      processes)))

    ;; Verify running processes
    (thread-last directory-processes
                 (seq-remove (lambda (it) (string= "terminated" (plist-get it :status))))
                 (seq-remove (lambda (it) (file-exists-p (expand-file-name (concat (plist-get it :id) ".socket") (plist-get it :directory)))))
                 (seq-do (lambda (it) (detached-db-update-process-value :id (plist-get it :id) :key "status" :value "terminated"))))

    ;; Delete missing processes
    (thread-last directory-processes
                 (seq-filter (lambda (it) (string= "terminated" (plist-get it :status))))
                 (seq-remove (lambda (it) (file-exists-p (expand-file-name (concat (plist-get it :id) ".log") (plist-get it :directory)))))
                 (seq-do (lambda (it) (detached-db-delete-process :id (plist-get it :id)))))))

;;;; Support functions

(defun detached--get-dtach-command (id command)
  "Get dtach command for ID and COMMAND."
  (let* ((detached-process-socket (expand-file-name (concat id ".socket") detached-process-directory))
         (detached-process-log (expand-file-name (concat id ".log") detached-process-directory)))
    (unless (file-exists-p detached-process-directory)
      (make-directory detached-process-directory t))
    ;; TODO: Split up this function so that the script part is produced by another function.
    (format "dtach -c %s -z -r none %s %s \"script --quiet --flush --return --log-out %s%s\""
            detached-process-socket
            detached-process-shell
            shell-command-switch
            detached-process-log
            (if (eq 'command detached--process-type)
                (format " --command \\\"%s\\\"" command)
              ""))))

(defun detached--create-process-id (command)
  "Return a unique id as a filename generated from COMMAND."
  (let* ((id-prefix (detached--command-to-filename command))
         (revision 0)
         (id (concat id-prefix "_" (number-to-string revision))))
    (while (detached-db-get-process :id id)
      (setq revision (1+ revision))
      (setq id (concat id-prefix "_" (number-to-string revision))))
    id))

(defun detached--command-to-filename (command)
  "Convert COMMAND to a string which can be used as filename."
  ;; TODO: Add variable to control truncation of filename at specific length
  (let ((current-time (format-time-string "%Y%m%dT%H%M%S" (current-time)))
        (filename (downcase command)))
    (setq filename (string-trim filename))
    (setq filename (replace-regexp-in-string " " "_" filename))
    (setq filename (replace-regexp-in-string "[^a-z0-9_]" "" filename))
    (setq filename (concat filename "_" current-time))
    filename))

(defun detached--shell-input-sender (proc string)
  "Create a `detached' process based on STRING and send to PROC."
  (with-connection-local-variables
   (let* ((command (cond ((eq detached--process-type 'command) string)
                         ((eq detached--process-type 'session) detached-process-shell)))
          (id (detached--create-process-id command))
          (dtach-command (detached--get-dtach-command id command)))
     (detached-watch-directory detached-process-directory)
     (detached-db-add-process :id id
                              :type (symbol-name detached--process-type)
                              :command command
                              :directory detached-process-directory
                              :working-directory default-directory)
     (setq detached-attached-process id)
     (detached-mode)
     (comint-simple-send proc dtach-command))))

(defun detached--watch-handler (event)
  "Act on EVENT in a detached process directory."
  (pcase-let* ((`(,_ ,action ,file) event))
    ;; Process is terminated
    (when (and (eq action 'deleted)
               (string= "socket" (file-name-extension file)))
      ;; Update database
      (detached-db-update-process-value :id (file-name-base file)
                                        :key "status"
                                        :value "terminated")
      ;; Update buffers
      (thread-last (buffer-list)
                   (seq-filter (lambda (buffer)
                                 (with-current-buffer buffer detached-attached-process)))
                   (seq-do (lambda (buffer)
                             (with-current-buffer buffer
                               (setq detached-attached-process nil)
                               (detached-mode -1))))))
    ;; Process is running
    (when (and (eq action 'created)
               (string= "log" (file-name-extension file)))
      (detached-db-update-process-value :id (file-name-base file)
                                        :key "status"
                                        :value "running"))

    ;; Process is deleted
    (when (and (eq action 'deleted)
               (string= "log" (file-name-extension file)))
      (detached-db-delete-process :id (file-name-base file)))))

;;;; Modes

;;;; Minor modes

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

;;;; Setup

;;;;; Advices

;;;;; Database

;;;;; Hooks

(add-hook 'shell-command-mode-hook (defun detached-enable-hook ()
                                     "Function to enable `detached-mode' when run as a hook."
                                     ;; TODO: Move out into its own function and re-use it
                                     (detached-mode)
                                     (setq detached-attached-process detached-process-id)))

(add-hook 'shell-mode-hook (defun detached-enable-hook ()
                             "Function to enable `detached-mode' when run as a hook."
                             ;; TODO: Move out into its own function and re-use it
                             (when detached-process
                               (detached-mode)
                               (setq detached-attached-process detached-process-id))))

(defun detached-setup ()
  "Setup integration of `detached'."
  ;; Initialize the database
  (detached-db-init)

  ;; Hooks
  
  ;; Integrate with command
  (advice-add 'async-shell-command :around #'detached-async-shell-command)
  (advice-add 'compile :around #'detached-compile)
  (advice-add 'run-python :around #'detached-run-python)
  (advice-add 'org-babel-execute:shell :around #'detached-org-babel-sh)

  ;; Integrate with low-level functions that create processes
  ;;(advice-add 'start-file-process-shell-command :around #'detached-start-file-process-shell-command) ;; TODO: clash with make-process can be removed?
  (advice-add 'start-file-process :around #'detached-start-file-process) ;; TODO: clash with make-process
  (advice-add 'start-process-shell-command :around #'detached-start-process-shell-command)
  (advice-add 'make-process :around #'detached-make-process)

  ;; Integrate with other necessary functions
  (advice-add 'org-babel-sh-evaluate :around #'detached-org-babel-sh-id)

  ;; Integrate with 3rd party packages
  ;; TODO: Move out from core
  (advice-add 'dired-rsync :around #'detached-dired-rsync))

;; TODO: It works to store the full path
;; (file-remote-p "/ssh:niklas@raspberrypi:" 'host nil)

(provide 'detached)

;;; detached.el ends here
