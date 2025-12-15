;;; detached-db.el --- The database for detached processes -*- lexical-binding: t; -*-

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

;; This packages implements the database for the detached processes.

;;; Code:

;;;; Requirements

;;;; Variables

(defvar detached-db-schema
  '(("processes" . ("id INTEGER PRIMARY KEY"
                     "origin TEXT"
                     "output_id INTEGER"
                     "note_id INTEGER"
                     "metadata_id INTEGER"
                     "FOREIGN KEY (output_id) REFERENCES outputs(id) ON DELETE CASCADE"
                     "FOREIGN KEY (note_id) REFERENCES notes(id) ON DELETE CASCADE"
                     "FOREIGN KEY (metadata_id) REFERENCES metadatas(id) ON DELETE CASCADE"))
     ("inputs" . ("id INTEGER PRIMARY KEY"
                   "content TEXT"
                   "start_time REAL"
                   "process_id INTEGER"
                   "output_id INTEGER"
                   "working_directory TEXT"
                   "FOREIGN KEY (process_id) REFERENCES processes(id) ON DELETE CASCADE"
                   "FOREIGN KEY (output_id) REFERENCES outputs(id) ON DELETE CASCADE"))
     ("outputs" . ("id INTEGER PRIMARY KEY"
                    "content TEXT"))
     ("metadatas" . ("id INTEGER PRIMARY KEY"
                      "content BLOB"
                      "hash TEXT UNIQUE"))
     ("notes" . ("id INTEGER PRIMARY KEY"
                  "title TEXT"
                  "content TEXT"
                  "mode TEXT"))
     ("process_metadatas" . ("process_id INTEGER"
                              "metadata_id INTEGER"
                              "PRIMARY KEY (process_id, metadata_id)"
                              "FOREIGN KEY (process_id) REFERENCES processes(id) ON DELETE CASCADE"
                              "FOREIGN KEY (metadata_id) REFERENCES metadatas(id)"))
     ("input_metadatas" . ("input_id INTEGER"
                            "metadata_id INTEGER"
                            "PRIMARY KEY (input_id, metadata_id)"
                            "FOREIGN KEY (input_id) REFERENCES inputs(id) ON DELETE CASCADE"
                            "FOREIGN KEY (metadata_id) REFERENCES metadatas(id)")))
  "The schema of the database.")

;;;;; Private

(defvar detached-db--connection nil
  "The connection to the detached database.")

;;;; Macros

(defmacro detached-db-transaction (&rest body)
  "Execute BODY within a single SQLite transaction using detached-db--connection."
  `(with-sqlite-transaction detached-db--connection
     ,@body))

;;;; Functions that will move to core

(defun detached-db-delete-process (process-id)
  "Delete the PROCESS and cleanup all relations."
  (detached-db-transaction
    (detached-db-execute "DELETE FROM processes WHERE id = (?);" `(,process-id))))

;;;; Functions

(defun detached-db-init (database-file)
  "Initialize the database with DATABASE-SCHEMA located at the DATABASE-FILE."
  (if (file-exists-p database-file)
    (setq detached-db--connection (sqlite-open database-file))
    (setq detached-db--connection (sqlite-open database-file))
    (mapc (lambda (schema)
            (detached-db-execute
              (format "CREATE TABLE %s (%s);"
                (car schema)
                (string-join (cdr schema) ", "))))
      detached-db-schema))
  (detached-db-execute "PRAGMA foreign_keys = ON;"))

(defun detached-db-insert (table properties)
  "Insert a row into TABLE using a plist PROPERTIES.
The keys in PROPERTIES should use dashes instead of underscores,
and include a `:' at the beginning. The function will translate these
keys into column names matching the database schema.
Returns the ID of the last inserted row."
  (pcase-let* ((`(,columns . ,values) (detached-db--parse-properties properties))
                (placeholders (mapconcat (lambda (_) "?") columns ", "))
                (insert-query (format "INSERT INTO %s (%s) VALUES (%s)"
                                table
                                (string-join columns ", ")
                                placeholders)))
    (detached-db-transaction
      ;; Execute the INSERT query
      (detached-db-execute insert-query values)
      ;; Fetch and return the last inserted row ID
      (caar (detached-db-select "SELECT last_insert_rowid()")))))

(defun detached-db-update (table id properties)
  "Update the row with ID in TABLE using a plist PROPERTIES.
The keys in PROPERTIES should use dashes instead of underscores,
and include a `:' at the beginning. The function will translate these
keys into column names matching the database schema.
Returns the number of rows updated."
  (pcase-let* ((`(,columns . ,values) (detached-db--parse-properties properties))
                (set-clause (mapconcat (lambda (column) (format "%s = ?" column)) columns ", "))
                (update-query (format "UPDATE %s SET %s WHERE id = ?" table set-clause)))
    (detached-db-transaction
      ;; Execute the UPDATE query
      (detached-db-execute update-query (append values (list id))))))

(defun detached-db-insert-process-metadata (metadata process-id)
  "Add METADATA to the metadata table and associate it with the process of PROCESS-ID."
  (let ((metadata-id (detached-db--insert-metadata metadata)))
    (detached-db--insert-process-metadata-relation process-id metadata-id)))

(defun detached-db-get-process-metadata (process-id)
  "Retrieve all metadata associated with PROCESS-ID and parse it as Lisp."
  (let* ((query "SELECT m.content
                   FROM process_metadatas AS om
                   INNER JOIN metadatas AS m ON om.metadata_id = m.id
                   WHERE om.process_id = ?")
          (results (detached-db-select query (list process-id))))
    ;; Deserialize each BLOB content back into Lisp
    (mapcar (lambda (row)
              (read (car row)))
      results)))

(defun detached-db-get (query &optional values)
  "Execute QUERY on the detached database and return the parsed results."
  (detached-db--parse-results
    (sqlite-select detached-db--connection query values 'full)))

(defun detached-db-select (query &optional values return-type)
  "Select QUERY with VALUES."
  (sqlite-select detached-db--connection query values return-type))

(defun detached-db-execute (query &optional values)
  "Execute QUERY on the detached database."
  (sqlite-execute detached-db--connection query values))

(defun detached-db-delete (table id)
  "Delete entry with ID in TABLE."
  (sqlite-execute detached-db--connection
    (format "DELETE FROM %s WHERE id = ?;" table) `(,id)))

;;;; Support functions

(defun detached-db--parse-properties (properties)
  "Parse PROPERTIES plist to generate columns and values for an SQL query.
Returns a cons cell (COLUMNS . VALUES): 
- COLUMNS is a list of column names as strings.
- VALUES is a list of corresponding values."
  (let ((columns (mapcar (lambda (key)
                           (replace-regexp-in-string "-" "_" 
                             (substring (symbol-name key) 1)))
                   (cl-loop for (key _) on properties by #'cddr collect key)))
         (values (cl-loop for (_ value) on properties by #'cddr collect value)))
    (cons columns values)))

(defun detached-db--parse-results (results)
  "Convert sqlite SELECT RESULTS into a list of plists.
  The first row of RESULTS is assumed to contain column names.
  Underscores in column names are converted to dashes."
  (let ((columns (car results))
         (rows (cdr results)))
    (mapcar (lambda (row)
              (cl-loop for col in columns
                for val in row
                append (list (intern (concat ":" (replace-regexp-in-string "_" "-" (downcase col)))) val)))
      rows)))

(defun detached-db--insert-metadata (metadata)
  "Insert METADATA (Lisp data) as a BLOB into the `metadatas` table.
  Ensures unique hash-based deduplication of content. Returns the ID of the row."
  (let* ((serialized-metadata (prin1-to-string metadata)) ; Serialize Lisp data
          (blob (string-to-unibyte serialized-metadata))   ; Convert to BLOB
          (hash (secure-hash 'sha256 blob))               ; Compute SHA-256 hash
          (query-insert "INSERT OR IGNORE INTO metadatas (content, hash) VALUES (?, ?)")
          (query-select "SELECT id FROM metadatas WHERE hash = ?"))
    (detached-db-transaction
      (detached-db-execute query-insert (list blob hash))
      (caar (detached-db-select query-select (list hash))))))

(defun detached-db--insert-process-metadata-relation (process-id metadata-id)
  "Insert a relation between PROCESS-ID and METADATA-ID into the `process_metadatas` table.
    Avoids duplicate relations."
  (let* ((query-insert "INSERT OR IGNORE INTO process_metadatas (process_id, metadata_id) VALUES (?, ?)")
          (query-check "SELECT EXISTS (SELECT 1 FROM process_metadatas WHERE process_id = ? AND metadata_id = ?)"))
    (detached-db-transaction
      ;; Check if the relation already exists
      (if (= 0 (caar (detached-db-select query-check (list process-id metadata-id))))
        ;; Insert the relation if it doesn't exist
        (detached-db-execute query-insert (list process-id metadata-id)))
      ;; Return t to signal success
      t)))

(provide 'detached-db)

;;; detached-db.el ends here
