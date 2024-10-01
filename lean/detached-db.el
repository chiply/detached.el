;;; detached-db --- A package which implements the database for detached processes -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

;;;; Variables

;;;;; Public

(defcustom detached-db-file (expand-file-name "detached.db" user-emacs-directory)
  "The file where the detached database is stored."
  :type 'file
  :group 'detached)

;;;;; Private

(defvar detached-db--schema '("id TEXT PRIMARY KEY"
                              "origin TEXT"
                              "command TEXT"
                              "type TEXT"
                              "log_type TEXT"
                              "dtach_type TEXT"
                              "directory TEXT"
                              "working_directory TEXT"
                              "status TEXT")
  "The schema of the `detached' database.")

(defvar detached-db--connection nil
  "The connection to the detached database.")

;;;; Functions

(defun detached-db-init ()
  "Initialize the detached database."
  (if (file-exists-p detached-db-file)
      (setq detached-db--connection (sqlite-open detached-db-file))
    (setq detached-db--connection (sqlite-open detached-db-file))
    (sqlite-execute detached-db--connection
                    (format "CREATE TABLE processes (%s);"
                            (string-join detached-db--schema ", ")))))

(cl-defun detached-db-add-process (&key id origin command type log-type dtach-type directory working-directory (status "initialized"))
  "Add a process to the detached database.

ID is the ID of the process.
TYPE is the type of the process.
COMMAND is the command of the process.
DIRECTORY is where the process .socket and .log resides.
WORKING-DIRECTORY is the directory where the process runs.
STATUS is the state of the process."
  (sqlite-execute detached-db--connection
                  "INSERT INTO processes (id, origin, command, type, log_type, dtach_type, directory, working_directory, status) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?);"
                  `(,id ,origin ,command ,type ,log-type ,dtach-type ,directory ,working-directory ,status)))

(cl-defun detached-db-get-process (&key id)
  "Get the process with ID."
  (let ((process (sqlite-execute detached-db--connection
                                 "SELECT * FROM processes WHERE id = ?;"
                                 `(,id))))
    (when (listp process)
      (thread-last process
                   (seq-map #'detached-db--process-to-plist)
                   (car)))))

(defun detached-db-get-processes ()
  "Get all the processes in the detached database."
  (let ((processes (sqlite-execute detached-db--connection
                                   "SELECT * FROM processes;")))
    (when (listp processes)
      (thread-last processes
                   (seq-map #'detached-db--process-to-plist)))))

(defun detached-db-delete-process (&key id)
  "Delete the process with ID."
  (sqlite-execute detached-db--connection
                  "DELETE FROM processes WHERE id = ?;"
                  `(,id)))

(cl-defun detached-db-update-process-value (&key id key value)
  "Update the value of KEY to VALUE for the process with ID."
  (sqlite-execute detached-db--connection
                  (format "UPDATE processes SET %s = ? WHERE id = ?;"
                          key)
                  `(,value ,id)))

(defun detached-db-get-process-directories ()
  "Return a list of all process directories."
  (let ((processes (detached-db-get-processes)))
    (thread-last processes
                 (seq-map (lambda (it) (plist-get it :directory)))
                 (seq-uniq))))

;;;; Support functions

(defun detached-db--process-to-plist (process)
  "Parse a PROCESS list into a property list."
  (pcase-let* ((`(,id ,origin ,command ,type ,log-type ,dtach-type ,directory ,working-directory ,status) process))
    `(:id ,id
          :origin ,origin
          :command ,command
          :type ,type
          :log-type ,log-type
          :dtach-type ,dtach-type
          :directory ,directory
          :working-directory ,working-directory
          :status ,status)))

(provide 'detached-db)

;;; detached-db.el ends here
