;;; detached-db.el --- The database for detached processes -*- lexical-binding: t; -*-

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

;; This packages implements the database for the detached processes.

;;; Code:

;;;; Requirements

(require 'sqlite)

;;;; Forward declarations

(declare-function detached-debug-message "detached")

;;;; Variables

(defvar detached-db-schema
  '(("processes" . ("id INTEGER PRIMARY KEY AUTOINCREMENT"
                     "uuid TEXT UNIQUE NOT NULL"
                     "origin TEXT"
                     "type TEXT"
                     "log_type TEXT"
                     "dtach_type TEXT"
                     "directory TEXT"
                     "name TEXT"
                     "attach TEXT" ;; TODO: Rename
                     "output_parser_fn TEXT"
                     "start_time REAL"
                     "end_time REAL"
                     "duration REAL"
                     "status TEXT"
                     "exit_code INTEGER"
                     "history TEXT" ;; TODO: Rename
                     ))
     ("inputs" . ("id INTEGER PRIMARY KEY"
                   "command TEXT"
                   "start_time REAL"
                   "process_id INTEGER"
                   "working_directory TEXT" ;; TODO: Make mandatory
                   "prompt TEXT"
                   "FOREIGN KEY (process_id) REFERENCES processes(id) ON DELETE CASCADE"))
     ("outputs" . ("id INTEGER PRIMARY KEY"
                    "content TEXT"))
     ("metadatas" . ("id INTEGER PRIMARY KEY"
                      "is_displayable BOOLEAN"
                      "content BLOB"
                      "hash TEXT UNIQUE"))
     ("notes" . ("id INTEGER PRIMARY KEY"
                  "process_id INTEGER UNIQUE"
                  "title TEXT"
                  "content TEXT"
                  "mode TEXT"
                  "FOREIGN KEY (process_id) REFERENCES processes(id) ON DELETE CASCADE"))
     ("process_outputs" . ("process_id INTEGER"
                            "output_id INTEGER"
                            "PRIMARY KEY (process_id, output_id)"
                            "FOREIGN KEY (process_id) REFERENCES processes(id) ON DELETE CASCADE"
                            "FOREIGN KEY (output_id) REFERENCES outputs(id)"))
     ("input_outputs" . ("input_id INTEGER"
                          "output_id INTEGER"
                          "PRIMARY KEY (input_id, output_id)"
                          "FOREIGN KEY (input_id) REFERENCES inputs(id) ON DELETE CASCADE"
                          "FOREIGN KEY (output_id) REFERENCES outputs(id)"))
     ("process_metadatas" . ("process_id INTEGER"
                              "metadata_id INTEGER"
                              "PRIMARY KEY (process_id, metadata_id)"
                              "FOREIGN KEY (process_id) REFERENCES processes(id) ON DELETE CASCADE"
                              "FOREIGN KEY (metadata_id) REFERENCES metadatas(id) ON DELETE RESTRICT"))
     ("input_metadatas" . ("input_id INTEGER"
                            "metadata_id INTEGER"
                            "PRIMARY KEY (input_id, metadata_id)"
                            "FOREIGN KEY (input_id) REFERENCES inputs(id) ON DELETE CASCADE"
                            "FOREIGN KEY (metadata_id) REFERENCES metadatas(id) ON DELETE RESTRICT")))
  "The schema of the database.")

;;;;; Private

(defvar detached-db--connection nil
  "The connection to the detached database.")

;;;; Macros

(defmacro detached-db-transaction (&rest body)
  "Execute BODY within a single SQLite transaction using detached-db--connection."
  `(with-sqlite-transaction detached-db--connection
     ,@body))

;;;; Functions

;;;;; Add

(defun detached-db-add-process (process)
  "Add PROCESS to the database and return its id."
  (plist-put process :uuid (detached-db--uuid))
  (let ((id (detached-db-insert "processes" process)))
    (detached-debug-message 'debug "db-add" "added process with id: " id)
    id))

(defun detached-db-add-input (input)
  "Add INPUT to the database and return its id."
  (detached-db-insert "inputs" input))

(defun detached-db-add-note (note)
  "Add NOTE to the database and return its id."
  (detached-db-insert "notes" note))

(defun detached-db-add-process-output (output process-id)
  "Add OUTPUT to the database.

 Connect it to process with PROCESS-ID."
  (let ((output-id (detached-db-insert "outputs" output)))
    (detached-db-insert "process_outputs"
      `(:process-id ,process-id :output-id ,output-id))
    output-id))

(defun detached-db-add-input-output (output input-id)
  "Add OUTPUT to the database.

  Connect it to the input with INPUT-ID."
  (let ((output-id (detached-db-insert "outputs" output)))
    (detached-db-insert "input_outputs"
      `(:input-id ,input-id :output-id ,output-id))
    output-id))

(defun detached-db-add-process-metadata (metadata process-id)
  "Add METADATA to the database.

 Connect it to process with PROCESS-ID."
  (let* ((is-displayable (plist-get metadata :is-displayable))
          (metadata-id (detached-db--add-metadata metadata is-displayable)))
    (detached-db--add-process-metadata-relation process-id metadata-id)
    metadata-id))

(defun detached-db-add-input-metadata (metadata input-id)
  "Add METADATA to the database.

  Connect it to the input with INPUT-ID."
  (let ((metadata-id (detached-db--add-metadata metadata)))
    (detached-db--add-input-metadata-relation input-id metadata-id)
    metadata-id))

;;;;; Delete

(defun detached-db-delete-process (process-id)
  "Delete the process with PROCESS-ID and cleanup all relations."
  (detached-debug-message 'info "db-delete" "delete process with id: " process-id)
  (detached-db-delete "processes" process-id)
  (detached-db--delete-unreferenced-metadata)
  (detached-db--delete-unreferenced-output))

(defun detached-db-delete-process-note (process-id)
  "Delete the process with PROCESS-ID note."
  (let ((note-id
          (detached-db--get-process-note-id process-id)))
    (detached-db-delete "notes" note-id)))

;;;;; Update

(defun detached-db-update-process (properties process-id)
  "Update process with PROCESS-ID PROPERTIES."
  (detached-db-update "processes" process-id properties))

(defun detached-db-update-input (properties input-id)
  "Update input with INPUT-ID PROPERTIES."
  ;; TODO: Add test
  (detached-db-update "inputs" input-id properties))

(defun detached-db-update-process-note (properties process-id)
  "Update process with PROCESS-ID note with PROPERTIES."
  (let ((note-id
          (detached-db--get-process-note-id process-id)))
    (detached-db-update "notes" note-id properties)))

;;;;; Get

(defun detached-db-get-processes (&optional process-ids)
  "Return all processes with full details.
If PROCESS-IDS is provided (a list of integers), only return those processes."
  (if process-ids
    (detached-db--get-processes-query
      (format "WHERE processes.id IN (%s)"
        (mapconcat (lambda (_) "?") process-ids ","))
      process-ids)
    (detached-db--get-processes-query "" nil)))

(defun detached-db-get-process (process-id)
  "Return process with PROCESS-ID."
  (car
    (detached-db-get
      "SELECT p.*, i.command, i.working_directory
         FROM processes AS p
         LEFT JOIN inputs AS i ON i.process_id = p.id
         WHERE p.id = ?
         ORDER BY i.id DESC
         LIMIT 1"
      `(,process-id))))

(defun detached-db-get-process-by-uuid (uuid)
  "Return process with UUID."
  (car
    (detached-db-get
      "SELECT p.*, i.command, i.working_directory
         FROM processes AS p
         LEFT JOIN inputs AS i ON i.process_id = p.id
         WHERE p.uuid = ?
         ORDER BY i.id DESC
         LIMIT 1"
      `(,uuid))))

(defun detached-db-get-process-note (process-id)
  "Return the process with PROCESS-ID note."
  (car
    (detached-db-get "SELECT * FROM notes WHERE process_id = ?"
      `(,process-id))))

(defun detached-db-get-process-metadata (process-id)
  "Retrieve all metadata associated with PROCESS-ID and parse it as Lisp."
  (let* ((query "SELECT m.content
                   FROM process_metadatas AS pm
                   INNER JOIN metadatas AS m ON pm.metadata_id = m.id
                   WHERE pm.process_id = ?")
          (results (detached-db-select query (list process-id))))
    ;; Deserialize each BLOB content back into Lisp
    (mapcar (lambda (row)
              (read (car row)))
      results)))

(defun detached-db-get-process-output (process-id)
  "Return the output for the process with PROCESS-ID."
  (let ((results
          (detached-db-execute "SELECT o.content
                   FROM process_outputs AS po
                   LEFT OUTER JOIN outputs AS o ON po.output_id = o.id
                   WHERE po.process_id = ?"
            `(,process-id))))
    (when (listp results)
      (caar results))))

(defun detached-db-get-process-input (process-id)
  "Return the inputs for the process with PROCESS-ID"
  (detached-db-get "SELECT *
                   FROM inputs
                   WHERE process_id = ?
                   ORDER BY start_time"
    `(,process-id)))

(defun detached-db-get-process-history (process-id)
  "Return a list of the commands run in the process."
  (let ((results
          (detached-db-execute
            "SELECT i.command
             FROM inputs i
             WHERE i.process_id = ?
             ORDER BY i.start_time ASC"
            `(,process-id))))
    (when (listp results)
      (flatten-list results))))

(defun detached-db-get-input-metadata (input-id)
  "Return the metadata for the input with INPUT-ID."
  (let* ((query "SELECT m.content
                   FROM input_metadatas AS im
                   INNER JOIN metadatas AS m ON im.metadata_id = m.id
                   WHERE im.input_id = ?")
          (results (detached-db-select query `(,input-id))))
    ;; Deserialize each BLOB content back into Lisp
    (mapcar (lambda (row)
              (read (car row)))
      results)))

(defun detached-db-get-input-output (input-id)
  "Return the output for the input with INPUT-ID."
  (let ((results
          (detached-db-execute "SELECT o.content
                   FROM input_outputs AS io
                   LEFT OUTER JOIN outputs AS o ON io.output_id = o.id
                   WHERE io.input_id = ?"
            `(,input-id))))
    (when (listp results)
      (caar results))))

(defun detached-db-get-input-number (input-id)
  "Return the number the input INPUT-ID has for the process-id."
  (let ((results
          (detached-db-execute
            "SELECT COUNT(*) AS input_number
           FROM inputs AS i1
           WHERE i1.process_id = (
               SELECT process_id
               FROM inputs
               WHERE id = ?
           )
           AND i1.start_time <= (
               SELECT start_time
               FROM inputs
               WHERE id = ?
           );"
            `(,input-id ,input-id))))
    (when (listp results)
      (caar results))))

(defun detached-db-get-process-id (process-uuid)
  "Return the process ID based on the PROCESS-UUID."
  ;; TODO: Add test
  (let ((results
          (detached-db-execute
            "SELECT id
           FROM processes
           WHERE uuid = ?"
            `(,process-uuid))))
    (when (listp results)
      (caar results))))

(defun detached-db-get-input-id (process-id input-number)
  "Return the input ID based on PROCESS-ID and INPUT-NUMBER."
  (let ((results
          (detached-db-execute
            "SELECT id
           FROM inputs
           WHERE process_id = ?
           ORDER BY start_time ASC
           LIMIT 1 OFFSET ?;"
            `(,process-id ,(1- input-number)))))
    (when (listp results)
      (caar results))))

(defun detached-db-get-input (input-id)
  "Return the input with INPUT-ID."
  (let ((results
          (detached-db-get
            "SELECT *
           FROM inputs
           WHERE id = ?"
            `(,input-id))))
    (when (listp results)
      (car results))))

(defun detached-db-get-running-processes-in-directory (directory)
  "Return all the running processes in DIRECTORY."
  ;; TODO: Add test
  (detached-db-get "SELECT *
                   FROM processes
                   WHERE status = 'running' AND directory = ?"
    `(,directory)))

(defun detached-db-get-running-process-directories ()
  "Return all the process directories with running processes."
  (let ((results
          (detached-db-execute "SELECT DISTINCT directory
                   FROM processes
                   WHERE status = 'running'")))
    (when (listp results)
      (flatten-list results))))

;;;;; General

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

;;;;; Predicates

(defun detached-db-process-terminated-p (process-id)
  "Return t if process with PROCESS-ID status is terminated."
  (let ((query "SELECT CASE WHEN COUNT(1) > 0 THEN 1 ELSE 0 END
                 FROM processes
                 WHERE id = ? AND status = 'terminated';"))
    (let ((result (detached-db-execute query `(,process-id))))
      (eq (caar result) 1))))

(defun detached-db-process-initialized-p (process-id)
  "Return t if process with PROCESS-ID status is initialized."
  (let ((query "SELECT CASE WHEN COUNT(1) > 0 THEN 1 ELSE 0 END
                 FROM processes
                 WHERE id = ? AND status = 'initialized';"))
    (let ((result (detached-db-execute query `(,process-id))))
      (eq (caar result) 1))))

(defun detached-db-process-exist-p (process-id)
  "Return t if a process with PROCESS-ID exists in the database."
  (let ((query "SELECT CASE WHEN COUNT(1) > 0 THEN 1 ELSE 0 END
                 FROM processes
                 WHERE id = ?;"))
    (let ((result (detached-db-execute query `(,process-id))))
      (eq (caar result) 1))))

(defun detached-db-process-has-note-p (process-id)
  "Return t if a process with PROCESS-ID has a note."
  (let ((query "SELECT CASE WHEN COUNT(1) > 0 THEN 1 ELSE 0 END
                 FROM notes
                 WHERE process_id = ?;"))
    (let ((result (detached-db-execute query `(,process-id))))
      (eq (caar result) 1))))

;;;;; Other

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

;;;; Support functions

;;;;; Add

(defun detached-db--add-metadata (metadata &optional is-displayable)
  "Add METADATA (Lisp data) as a BLOB into the `metadatas` table.
  Ensures unique hash-based deduplication of content. Returns the ID of the row."
  (let* ((serialized-metadata (prin1-to-string metadata)) ; Serialize Lisp data
          (blob (string-to-unibyte serialized-metadata))   ; Convert to BLOB
          (hash (secure-hash 'sha256 blob))               ; Compute SHA-256 hash
          (query-insert "INSERT OR IGNORE INTO metadatas (content, hash, is_displayable) VALUES (?, ?, ?)")
          (query-select "SELECT id FROM metadatas WHERE hash = ?"))
    (detached-db-transaction
      (detached-db-execute query-insert (list blob hash is-displayable))
      (caar (detached-db-select query-select (list hash))))))

(defun detached-db--add-process-metadata-relation (process-id metadata-id)
  "Add a relation between PROCESS-ID and METADATA-ID.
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

(defun detached-db--add-input-metadata-relation (input-id metadata-id)
  "Add a relation between INPUT-ID and METADATA-ID.
    Avoids duplicate relations."
  (let* ((query-insert "INSERT OR IGNORE INTO input_metadatas (input_id, metadata_id) VALUES (?, ?)")
          (query-check "SELECT EXISTS (SELECT 1 FROM input_metadatas WHERE input_id = ? AND metadata_id = ?)"))
    (detached-db-transaction
      ;; Check if the relation already exists
      (if (= 0 (caar (detached-db-select query-check (list input-id metadata-id))))
        ;; Insert the relation if it doesn't exist
        (detached-db-execute query-insert (list input-id metadata-id)))
      ;; Return t to signal success
      t)))

;;;;; Delete

(defun detached-db--delete-unreferenced-metadata ()
  "Delete all metadata that are not referenced by any process or input."
  (detached-db-execute
    "DELETE FROM metadatas
     WHERE id NOT IN (SELECT metadata_id FROM process_metadatas)
       AND id NOT IN (SELECT metadata_id FROM input_metadatas);"))

(defun detached-db--delete-unreferenced-output ()
  "Delete all output that are not referenced by any process or input."
  (detached-db-execute
    "DELETE FROM outputs
     WHERE id NOT IN (SELECT output_id FROM process_outputs)
       AND id NOT IN (SELECT output_id FROM input_outputs);"))

;;;;; Get

(defun detached-db--get-processes-query (where-clause params)
  "Internal function to execute process query with WHERE-CLAUSE and PARAMS."
  (let ((metadata-parser
          (lambda (it)
            (plist-put it :metadata
              (seq-map #'read
                (json-parse-string
                  (plist-get it :metadata)))))))
    (seq-map
      metadata-parser
      (detached-db-get
        (format
          "SELECT
         processes.id, processes.origin, processes.status,
         processes.name, processes.directory,
         processes.start_time, processes.end_time, processes.duration,
         processes.exit_code, processes.attach, processes.type,
         (SELECT COUNT(*)
          FROM inputs
          WHERE inputs.process_id = processes.id) AS input_count,
         (SELECT notes.title
          FROM notes
          WHERE notes.process_id = processes.id) AS note_title,
         (SELECT json_group_array(metadatas.content)
          FROM input_metadatas
          JOIN metadatas ON input_metadatas.metadata_id = metadatas.id
          WHERE input_metadatas.input_id = (
            SELECT id
            FROM inputs
            WHERE inputs.process_id = processes.id
            ORDER BY inputs.id
            LIMIT 1
          )
          AND metadatas.is_displayable = 1) AS metadata,
         latest_input.command,
         latest_input.working_directory
     FROM processes
     LEFT JOIN (
       SELECT process_id, command, working_directory,
              ROW_NUMBER() OVER (PARTITION BY process_id ORDER BY id DESC) AS rn
       FROM inputs
     ) AS latest_input ON latest_input.process_id = processes.id AND latest_input.rn = 1
     %s
     ORDER BY
       CASE WHEN end_time IS NULL THEN 0 ELSE 1 END,
       CASE WHEN end_time IS NULL THEN start_time ELSE end_time END DESC"
          where-clause)
        params))))

(defun detached-db--get-process-note-id (process-id)
  "Return the note-id for the process with PROCESS-ID.
If the process doesn't have a note, return nil."
  (let* ((query "SELECT id 
                 FROM notes
                 WHERE process_id = ?")
          (result (detached-db-execute query `(,process-id))))
    (if (and result (> (length result) 0))
      (elt (elt result 0) 0)
      nil)))

;;;;; Other

(defun detached-db--uuid ()
  "Generate and return a UUID by calling the `uuidgen` command synchronously.
This function always runs on the localhost and never on a remote machine."
  (with-temp-buffer
    (let ((exit-code (call-process detached-uuidgen-program nil t)))
      (if (zerop exit-code)
        (string-trim (buffer-string))  ; Extract UUID and remove surrounding whitespace
        (error "Failed to generate UUID using uuidgen")))))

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

(provide 'detached-db)

;;; detached-db.el ends here
