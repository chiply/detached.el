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
                     "directory TEXT"
                     "name TEXT"))
     ("inputs" . ("id INTEGER PRIMARY KEY"
                   "command TEXT"
                   "process_id INTEGER"
                   "start_time REAL"
                   "end_time REAL"
                   "working_directory TEXT"
                   "type TEXT"
                   "prompt TEXT"
                   "status TEXT"
                   "exit_code INTEGER"
                   "FOREIGN KEY (process_id) REFERENCES processes(id) ON DELETE CASCADE"))
     ("outputs" . ("id INTEGER PRIMARY KEY"
                    "content TEXT"
                    "hash TEXT UNIQUE"))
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
     ("persistent_history" . ("id INTEGER PRIMARY KEY"
                               "process_id INTEGER UNIQUE"
                               "file TEXT"
                               "content TEXT"
                               "FOREIGN KEY (process_id) REFERENCES processes(id) ON DELETE CASCADE"))
     ("input_outputs" . ("input_id INTEGER"
                          "output_id INTEGER"
                          "PRIMARY KEY (input_id, output_id)"
                          "FOREIGN KEY (input_id) REFERENCES inputs(id) ON DELETE CASCADE"
                          "FOREIGN KEY (output_id) REFERENCES outputs(id)"))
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
  (setq process (plist-put process :uuid (detached-db--uuid)))
  (let ((id (detached-db-insert "processes" process)))
    (detached-debug-message 'debug "db-add" "added process with id: %s" id)
    id))

(defun detached-db-add-input (input)
  "Add INPUT to the database and return its id."
  (detached-db-insert "inputs" input))

(defun detached-db-add-note (note)
  "Add NOTE to the database and return its id."
  (detached-db-insert "notes" note))

(defun detached-db-add-process-persistent-history (history)
  "Add HISTORY to the database and return its id."
  (detached-db-insert "persistent_history" history))

(defun detached-db-add-input-output (output input-id)
  "Add OUTPUT to the database.

  Connect it to input INPUT-ID."
  (let ((output-id (detached-db--add-output output)))
    (detached-db--add-input-output-relation input-id output-id)
    output-id))

(defun detached-db-add-input-metadata (metadata input-id)
  "Add METADATA to the database.

  Connect it to input INPUT-ID."
  (let ((metadata-id (detached-db--add-metadata metadata)))
    (detached-db--add-input-metadata-relation input-id metadata-id)
    metadata-id))

;;;;; Delete

(defun detached-db-delete-process (process-id)
  "Delete process PROCESS-ID and cleanup all relations."
  (detached-debug-message 'info "db-delete" "delete process with id: " process-id)
  (detached-db-delete "processes" process-id)
  (detached-db--delete-unreferenced-metadata)
  (detached-db--delete-unreferenced-output))

(defun detached-db-delete-process-note (process-id)
  "Delete process PROCESS-ID note."
  (let ((note-id
          (detached-db--get-process-note-id process-id)))
    (detached-db-delete "notes" note-id)))

;;;;; Update

(defun detached-db-update-process (properties process-id)
  "Update process PROCESS-ID PROPERTIES."
  (detached-db-update "processes" process-id properties))

(defun detached-db-update-input (properties input-id)
  "Update input INPUT-ID PROPERTIES."
  (detached-db-update "inputs" input-id properties))

(defun detached-db-update-process-note (properties process-id)
  "Update process PROCESS-ID note with PROPERTIES."
  (let ((note-id
          (detached-db--get-process-note-id process-id)))
    (detached-db-update "notes" note-id properties)))

;;;;; Get

;;;;;;; Process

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
  "Return process PROCESS-ID."
  (car (detached-db-get-processes (list process-id))))

(defun detached-db-get-process-note (process-id)
  "Return process PROCESS-ID note."
  (car
    (detached-db-get
      "SELECT * FROM notes WHERE process_id = ?"
      `(,process-id))))

(defun detached-db-get-process-persistent-history (process-id)
  "Return the persistent-history for process PROCESS-ID."
  (car
    (detached-db-get
      "SELECT * FROM persistent_history WHERE process_id = ?"
      `(,process-id))))

(defun detached-db-get-process-output (process-id)
  "Return the output for process PROCESS-ID.
Uses the output from the first input of the process."
  (let ((results
          (detached-db-execute "SELECT o.content
                   FROM input_outputs AS io
                   LEFT OUTER JOIN outputs AS o ON io.output_id = o.id
                   WHERE io.input_id = (
                     SELECT id FROM inputs
                     WHERE process_id = ?
                     ORDER BY id ASC
                     LIMIT 1
                   )"
            `(,process-id))))
    (when (listp results)
      (caar results))))

(defun detached-db-get-process-inputs (process-id)
  "Return the inputs for process PROCESS-ID.
Each input includes input_number and uuid
\(process_uuid:process_id:input_id:input_number)."
  (detached-db-get "SELECT
                       i.*,
                       (SELECT COUNT(*)
                        FROM inputs AS i2
                        WHERE i2.process_id = i.process_id AND i2.type = 'command'
                        AND i2.id <= i.id) AS input_number,
                       (p.uuid || ':' || i.process_id || ':' || i.id || ':' ||
                        (SELECT COUNT(*)
                         FROM inputs AS i2
                         WHERE i2.process_id = i.process_id AND i2.type = 'command'
                         AND i2.id <= i.id)) AS uuid
                   FROM inputs AS i
                   JOIN processes AS p ON i.process_id = p.id
                   WHERE i.process_id = ? AND i.type = 'command'
                   ORDER BY i.id"
    `(,process-id)))

(defun detached-db-get-process-history (process-id)
  "Return a list of the commands run in the process."
  (let ((results
          (detached-db-execute
            "SELECT i.command
             FROM inputs i
             WHERE i.process_id = ? AND type = 'command'
             ORDER BY i.start_time ASC"
            `(,process-id))))
    (when (listp results)
      (flatten-list results))))

(defun detached-db-get-process-session-command (process-id)
  "Return the session command for process PROCESS-ID."
  (let ((results
          (detached-db-execute
            "SELECT i.command
             FROM inputs i
             WHERE i.process_id = ? AND type = 'session'
             LIMIT 1"
            `(,process-id))))
    (when (listp results)
      (caar results))))

(defun detached-db-get-process-inputs-without-output (process-id)
  "Return input IDs for PROCESS-ID that are not associated with any output.
Returns a list of input IDs ordered by their row ID."
  (detached-db-get "SELECT
                       i.*,
                       (SELECT COUNT(*)
                        FROM inputs AS i2
                        WHERE i2.process_id = i.process_id AND i2.type = 'command'
                        AND i2.id <= i.id) AS input_number,
                       (p.uuid || ':' || i.process_id || ':' || i.id || ':' ||
                        (SELECT COUNT(*)
                         FROM inputs AS i2
                         WHERE i2.process_id = i.process_id AND i2.type = 'command'
                         AND i2.id <= i.id)) AS uuid
                   FROM inputs AS i
                   LEFT JOIN input_outputs AS io ON i.id = io.input_id
                   JOIN processes AS p ON i.process_id = p.id
                   WHERE i.process_id = ? AND i.type = 'command'
                   AND io.output_id IS NULL
                   ORDER BY i.id"
    `(,process-id)))

(defun detached-db-process-uuid (process-id)
  "Return the UUID of process with PROCESS-ID."
  (detached-db--get-process-property "uuid" process-id))

(defun detached-db-process-origin (process-id)
  "Return the origin of process with PROCESS-ID."
  (detached-db--get-process-property "origin" process-id))

(defun detached-db-process-directory (process-id)
  "Return the directory of process with PROCESS-ID."
  (detached-db--get-process-property "directory" process-id))

(defun detached-db-process-name (process-id)
  "Return the name of process with PROCESS-ID."
  (detached-db--get-process-property "name" process-id))

(defun detached-db-process-type (process-id)
  "Return the type of the first input for process with PROCESS-ID."
  (detached-db--get-process-first-input-property "type" process-id))

(defun detached-db-process-status (process-id)
  "Return the status of the first input for process with PROCESS-ID."
  (detached-db--get-process-first-input-property "status" process-id))

(defun detached-db-process-start-time (process-id)
  "Return the start time of the first input for process with PROCESS-ID."
  (detached-db--get-process-first-input-property "start_time" process-id))

(defun detached-db-process-end-time (process-id)
  "Return the end time of the first input for process with PROCESS-ID."
  (detached-db--get-process-first-input-property "end_time" process-id))

(defun detached-db-process-exit-code (process-id)
  "Return the exit code of the first input for process with PROCESS-ID."
  (detached-db--get-process-first-input-property "exit_code" process-id))

(defun detached-db-process-first-input-id (process-id)
  "Return the ID of the first input for process with PROCESS-ID."
  (detached-db--get-process-first-input-property "id" process-id))

(defun detached-db-process-metadata (process-id)
  "Return the metadata of the process with PROCESS-ID."
  (when-let ((input-id (detached-db-process-first-input-id process-id)))
    (detached-db-get-input-metadata input-id)))

(defun detached-db-process-command (process-id)
  "Return the command of the last input for process with PROCESS-ID."
  (detached-db--get-process-last-input-property "command" process-id))

(defun detached-db-process-working-directory (process-id)
  "Return the working directory of the last input for process with PROCESS-ID."
  (detached-db--get-process-last-input-property "working_directory" process-id))

(defun detached-db-process-note-title (process-id)
  "Return the note title for process with PROCESS-ID."
  (detached-db--get-process-note-property "title" process-id))

(defun detached-db-process-input-count (process-id)
  "Return the count of command inputs for process with PROCESS-ID."
  (caar
    (detached-db-select
      "SELECT COUNT(*) FROM inputs WHERE inputs.process_id = ? AND inputs.type = 'command'"
      (list process-id))))

;;;;;;; Input

(defun detached-db-get-input (input-id)
  "Return input INPUT-ID."
  (let ((results
          (detached-db-get
            "SELECT
                i.*,
                (SELECT COUNT(*)
                 FROM inputs AS i2
                 WHERE i2.process_id = i.process_id AND i2.type = 'command'
                 AND i2.id <= i.id) AS number,
                (p.uuid || ':' || i.process_id || ':' || i.id || ':' ||
                 (SELECT COUNT(*)
                  FROM inputs AS i2
                  WHERE i2.process_id = i.process_id AND i2.type = 'command'
                  AND i2.id <= i.id)) AS uuid
            FROM inputs AS i
            JOIN processes AS p ON i.process_id = p.id
            WHERE i.id = ?"
            `(,input-id))))
    (when (listp results)
      (car results))))

(defun detached-db-get-input-metadata (input-id)
  "Return the metadata for input INPUT-ID."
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
  "Return the output for input INPUT-ID."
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
           WHERE process_id = ? AND type = 'command'
           ORDER BY start_time ASC
           LIMIT 1 OFFSET ?;"
            `(,process-id ,(1- input-number)))))
    (when (listp results)
      (caar results))))

(defun detached-db-input-command (input-id)
  "Return the command for input with INPUT-ID."
  (detached-db--get-input-property "command" input-id))

(defun detached-db-input-process-id (input-id)
  "Return the process ID for input with INPUT-ID."
  (detached-db--get-input-property "process_id" input-id))

(defun detached-db-input-start-time (input-id)
  "Return the start time for input with INPUT-ID."
  (detached-db--get-input-property "start_time" input-id))

(defun detached-db-input-end-time (input-id)
  "Return the end time for input with INPUT-ID."
  (detached-db--get-input-property "end_time" input-id))

(defun detached-db-input-working-directory (input-id)
  "Return the working directory for input with INPUT-ID."
  (detached-db--get-input-property "working_directory" input-id))

(defun detached-db-input-type (input-id)
  "Return the type for input with INPUT-ID."
  (detached-db--get-input-property "type" input-id))

(defun detached-db-input-prompt (input-id)
  "Return the prompt for input with INPUT-ID."
  (detached-db--get-input-property "prompt" input-id))

(defun detached-db-input-status (input-id)
  "Return the status for input with INPUT-ID."
  (detached-db--get-input-property "status" input-id))

(defun detached-db-input-exit-code (input-id)
  "Return the exit code for input with INPUT-ID."
  (detached-db--get-input-property "exit_code" input-id))

(defun detached-db-input-origin (input-id)
  "Return the origin for input with INPUT-ID."
  (detached-db--get-input-process-property "origin" input-id))

(defun detached-db-input-number (input-id)
  "Return the sequential number of the command input with INPUT-ID within its process."
  (caar
    (detached-db-select
      "SELECT
           (SELECT COUNT(*)
            FROM inputs AS i2
            WHERE i2.process_id = i.process_id AND i2.type = 'command'
            AND i2.id <= i.id) AS number
            FROM inputs AS i
            JOIN processes AS p ON i.process_id = p.id
            WHERE i.id = ?"
      (list input-id))))

(defun detached-db-input-uuid (input-id)
  "Return the UUID of input with INPUT-ID."
  (caar
    (detached-db-select
      "SELECT (p.uuid || ':' || i.process_id || ':' || i.id || ':' ||
              (SELECT COUNT(*)
               FROM inputs AS i2
               WHERE i2.process_id = i.process_id AND i2.type = 'command'
               AND i2.id <= i.id)) AS uuid
               FROM inputs AS i
               JOIN processes AS p ON i.process_id = p.id
               WHERE i.id = ?"
      (list input-id))))

;;;;; General

(defun detached-db-insert (table properties)
  "Insert a row into TABLE using a plist PROPERTIES.
The keys in PROPERTIES should use dashes instead of underscores,
and include a `:' at the beginning. Translate these
keys into column names matching the database schema.
Return ID of the last inserted row."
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
and include a `:' at the beginning. Translate these
keys into column names matching the database schema.
Return number of rows updated."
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
  "Return t if the first input to PROCESS-ID has status \\='terminated\\='."
  (let ((query "SELECT status
                FROM inputs
                WHERE process_id = ?
                ORDER BY id ASC
                LIMIT 1;"))
    (let ((result (detached-db-execute query `(,process-id))))
      (and result
        (string= (caar result) "terminated")))))

(defun detached-db-process-initialized-p (process-id)
  "Return t if the first input to PROCESS-ID has status \\='initialized\\='."
  (let ((query "SELECT status
                FROM inputs
                WHERE process_id = ?
                ORDER BY id ASC
                LIMIT 1;"))
    (let ((result (detached-db-execute query `(,process-id))))
      (and result
        (string= (caar result) "initialized")))))

(defun detached-db-process-exist-p (process-id)
  "Return t if a process PROCESS-ID exists in the database."
  (let ((query "SELECT CASE WHEN COUNT(1) > 0 THEN 1 ELSE 0 END
                 FROM processes
                 WHERE id = ?;"))
    (let ((result (detached-db-execute query `(,process-id))))
      (eq (caar result) 1))))

(defun detached-db-process-has-note-p (process-id)
  "Return t if a process PROCESS-ID has a note."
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

;;;;; Get

(defun detached-db--get-process-property (property process-id)
  "Return the PROPERTY of PROCESS-ID."
  (caar
    (detached-db-select
      (format "SELECT %s FROM processes WHERE id = ?" property)
      (list process-id))))

(defun detached-db--get-process-first-input-property (property process-id)
  "Return the PROPERTY of the first input for PROCESS-ID."
  (caar
    (detached-db-select
      (format "SELECT %s FROM inputs WHERE inputs.process_id = ? ORDER BY inputs.id ASC LIMIT 1" property)
      (list process-id))))

(defun detached-db--get-process-last-input-property (property process-id)
  "Return the PROPERTY of the last input for PROCESS-ID."
  (caar
    (detached-db-select
      (format "SELECT %s FROM inputs WHERE inputs.process_id = ? ORDER BY inputs.id DESC LIMIT 1" property)
      (list process-id))))

(defun detached-db--get-process-note-property (property process-id)
  "Return the PROPERTY of the note for PROCESS-ID."
  (caar
    (detached-db-select
      (format "SELECT %s FROM notes WHERE notes.process_id = ?" property)
      (list process-id))))

(defun detached-db--get-input-property (property input-id)
  "Return the PROPERTY of INPUT-ID."
  (caar
    (detached-db-select
      (format "SELECT %s FROM inputs WHERE id = ?" property)
      (list input-id))))

(defun detached-db--get-input-process-property (property input-id)
  "Return the process PROPERTY of INPUT-ID."
  (caar
    (detached-db-select
      (format "SELECT %s
               FROM processes AS p
               JOIN inputs AS i ON i.process_id = p.id
               WHERE i.id = ?"
        property)
      (list input-id))))

(defun detached-db--get-processes-query (where-clause params)
  "Internal function to execute process query with WHERE-CLAUSE and PARAMS."
  (detached-db-get
    (format
      "SELECT
         processes.id, processes.uuid, processes.origin,
         processes.directory,
         processes.name,
         (SELECT type FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id ASC LIMIT 1) AS type,
         (SELECT status FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id ASC LIMIT 1) AS status,
         (SELECT start_time FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id ASC LIMIT 1) AS start_time,
         (SELECT end_time FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id ASC LIMIT 1) AS end_time,
         (SELECT exit_code FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id ASC LIMIT 1) AS exit_code,
         (SELECT id FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id ASC LIMIT 1) AS first_input_id,
         (SELECT COUNT(*)
          FROM inputs
          WHERE inputs.process_id = processes.id AND inputs.type = 'command') AS input_count,
         (SELECT notes.title
          FROM notes
          WHERE notes.process_id = processes.id) AS note_title,
         (SELECT command FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id DESC LIMIT 1) AS command,
         (SELECT working_directory FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id DESC LIMIT 1) AS working_directory
     FROM processes
     %s
     ORDER BY
       CASE WHEN (SELECT end_time FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id ASC LIMIT 1) IS NULL THEN 0 ELSE 1 END,
       CASE WHEN (SELECT end_time FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id ASC LIMIT 1) IS NULL
            THEN (SELECT start_time FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id ASC LIMIT 1)
            ELSE (SELECT end_time FROM inputs WHERE inputs.process_id = processes.id ORDER BY inputs.id ASC LIMIT 1) END DESC"
      where-clause)
    params))

(defun detached-db--get-process-note-id (process-id)
  "Return the note-id for process PROCESS-ID.
If the process doesn't have a note, return nil."
  (let* ((query "SELECT id
                 FROM notes
                 WHERE process_id = ?")
          (result (detached-db-execute query `(,process-id))))
    (if (and result (> (length result) 0))
      (elt (elt result 0) 0)
      nil)))

;;;;; Add

(defun detached-db--add-output (output)
  "Add OUTPUT into the `outputs` table.
  Ensures unique hash-based deduplication of content. Return ID of the row."
  (let* ((hash (secure-hash 'sha256 output))               ; Compute SHA-256 hash
          (query-insert "INSERT OR IGNORE INTO outputs (content, hash) VALUES (?, ?)")
          (query-select "SELECT id FROM outputs WHERE hash = ?"))
    (detached-db-transaction
      (detached-db-execute query-insert (list output hash))
      (caar (detached-db-select query-select (list hash))))))

(defun detached-db--add-input-output-relation (input-id output-id)
  "Add a relation between INPUT-ID and OUTPUT-ID.
    Avoids duplicate relations."
  (let* ((query-insert "INSERT OR IGNORE INTO input_outputs (input_id, output_id) VALUES (?, ?)")
          (query-check "SELECT EXISTS (SELECT 1 FROM input_outputs WHERE input_id = ? AND output_id = ?)"))
    (detached-db-transaction
      ;; Check if the relation already exists
      (if (= 0 (caar (detached-db-select query-check (list input-id output-id))))
        ;; Insert the relation if it doesn't exist
        (detached-db-execute query-insert (list input-id output-id)))
      ;; Return t to signal success
      t)))

(defun detached-db--add-metadata (metadata &optional is-displayable)
  "Add METADATA (Lisp data) as a BLOB into the `metadatas` table.
  Ensures unique hash-based deduplication of content. Return ID of the row."
  (let* ((serialized-metadata (prin1-to-string metadata)) ; Serialize Lisp data
          (blob (string-to-unibyte serialized-metadata))   ; Convert to BLOB
          (hash (secure-hash 'sha256 blob))               ; Compute SHA-256 hash
          (query-insert "INSERT OR IGNORE INTO metadatas (content, hash, is_displayable) VALUES (?, ?, ?)")
          (query-select "SELECT id FROM metadatas WHERE hash = ?"))
    (detached-db-transaction
      (detached-db-execute query-insert (list blob hash is-displayable))
      (caar (detached-db-select query-select (list hash))))))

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
     WHERE id NOT IN (SELECT metadata_id FROM input_metadatas);"))

(defun detached-db--delete-unreferenced-output ()
  "Delete all output that are not referenced by any input."
  (detached-db-execute
    "DELETE FROM outputs
     WHERE id NOT IN (SELECT output_id FROM input_outputs);"))

;;;;; Other

(defun detached-db--uuid ()
  "Generate and return a UUID by calling the `uuidgen` command synchronously.
Always runs on the localhost and never on a remote machine."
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
