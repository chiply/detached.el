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

(defvar detached-db--schema '("id INTEGER PRIMARY KEY"
                              "type TEXT"
                              "command TEXT"
                              "working-directory TEXT"
                              "status TEXT")
  "The schema of the detached database.")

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

(cl-defun detached-db-add-process (&key id type command)
  "Add a process to the detached database.

ID is the ID of the process.
TYPE is the type of the process.
COMMAND is the command of the process."
  (sqlite-execute detached-db--connection
                  "INSERT INTO processes (id, type, command) VALUES (?, ?, ?);"
                  `(,id ,type ,command)))

(cl-defun detached-db-get-process (&key id)
  "Get the process with ID."
  (sqlite-execute detached-db--connection
                  "SELECT * FROM processes WHERE id = ?;"
                  `(,id)))

(defun detached-db-get-processes ()
  "Get all the processes in the detached database."
  ;; TODO: Add additional input to control which columns to get.
  (sqlite-execute detached-db--connection
                  "SELECT * FROM processes;"))

(defun detached-db-delete-process (&key id)
  "Delete the process with ID."
  (sqlite-execute detached-db--connection
                  "DELETE FROM processes WHERE id = ?;"
                  `(,id)))

(provide 'detached-db)

;;; detached-db.el ends here
