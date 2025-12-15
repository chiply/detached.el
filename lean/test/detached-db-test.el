;;; detached-db-test.el --- Tests for detached-db.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached-db)

;;;; Support

(defmacro detached-db-test-with-temp-database (&rest body)
  "Initialize a `detached' database and evaluate BODY."
  `(let* ((temp-directory (make-temp-file "detached-db-test" t))
		   (db-file (expand-file-name "detached.db" temp-directory))
           (detached-db--connection nil))
	 (unwind-protect
	   (progn
		 (detached-db-init db-file)
		 ,@body)
	   (delete-directory temp-directory t))))

;;;; Tests

;;;;; Database

(ert-deftest detached-db-test-init ()
  "Test `detached-db-init'."
  (detached-db-test-with-temp-database
    (should (sqlitep detached-db--connection))
    (should (= 1 (caar (detached-db-select "PRAGMA foreign_keys;"))))))

(ert-deftest detached-db-test-insert ()
  "Test `detached-db-insert'."
  (detached-db-test-with-temp-database
    (let ((process1 '(:origin "shell"))
           (process2 '(:origin "shell")))
      ;; Insert
      (should (equal 1 (detached-db-insert "processes" process1)))
      (should (equal 2 (detached-db-insert "processes" process2)))

      ;; Expect the same content back but with ids now
      (should
        (equal `((:id 1 :origin "shell") (:id 2 :origin "shell"))
          (detached-db-get "SELECT id, origin FROM processes;"))))))

(ert-deftest detached-db-test-update ()
  "Test `detached-db-insert'."
  (detached-db-test-with-temp-database
    (let ((process1 '(:origin "shell")))
      ;; Insert and update
      (detached-db-insert "processes" process1)
      (detached-db-update "processes" 1 `(:origin "compile"))

      ;; Expect the updated content back
      (should
        (equal `((:id 1 :origin "compile"))
          (detached-db-get "SELECT id, origin FROM processes;"))))))

(ert-deftest detached-db-test-insert-process-metadata ()
  "Test `detached-db-insert-process-metadata.'"
  (let ((commit1 `(:name "git-commit" :value "3069770a561fb542fb4ab695611701a956624070"))
         (commit2 `(:name "git-commit" :value "ac79149051adda203f030d0a4685ed1f1cbf5bdd"))
         (fun `(:name "fun" :value (lambda () (message "`detached' test")))))
    
    (detached-db-test-with-temp-database
      ;; Add a process
      (detached-db-insert "processes" '(:origin "shell"))

      ;; Add metadata
      (should (detached-db-insert-process-metadata commit1 1))
      (should (detached-db-insert-process-metadata commit1 1))
      (should (detached-db-insert-process-metadata commit2 1))
      (should (detached-db-insert-process-metadata fun 1))

      ;; Retrieve all metadata for process (notice how it deduplicates commit1)
      (should (equal `(,commit1 ,commit2 ,fun) (detached-db-get-process-metadata 1))))))

(ert-deftest detached-db-test-delete ()
  "Test `detached-db-delete'."
  (detached-db-test-with-temp-database
    (let ((process1 '(:origin "shell"))
           (process2 '(:origin "compile")))
      ;; Insert two processes
      (detached-db-insert "processes" process1)
      (detached-db-insert "processes" process2)

      ;; Delete first process
      (should (detached-db-delete "processes" 1))

      ;; Expect only the second process to remain
      (should
        (equal `((:id 2 :origin "compile"))
          (detached-db-get "SELECT id, origin FROM processes;"))))))

(ert-deftest detached-db-test-transaction ()
  "Test database transaction with multiple operations."
  (detached-db-test-with-temp-database
    (let ((process1 '(:origin "shell"))
           (process2 '(:origin "compile")))
      
      (detached-db-transaction
        ;; Insert within a transaction
        (detached-db-insert "processes" process1)
        (detached-db-insert "processes" process2))

      ;; Verify both processes have been inserted
      (should
        (equal `((:id 1 :origin "shell") (:id 2 :origin "compile"))
          (detached-db-get "SELECT id, origin FROM processes;"))))))

(ert-deftest detached-db-test-delete-process ()
  "Test creating two processes and their dependencies, and cascading delete."
  (detached-db-test-with-temp-database
    ;; Step 1: Insert base foreign key data
    (let* ((output1 '(:content "Output for Process 1"))
            (output2 '(:content "Output for Process 2"))
            (note1 '(:title "Note 1" :content "Note for Process 1" :mode "manual"))
            (note2 '(:title "Note 2" :content "Note for Process 2" :mode "manual"))
            (metadata1 '(:content "Metadata 1" :hash "hash1"))
            (metadata2 '(:content "Metadata 2" :hash "hash2"))
            (input1 '(:content "Input 1" :process-id 1))
            (input2 '(:content "Input 2" :process-id 2))
            (output1-id (detached-db-insert "outputs" output1))
            (output2-id (detached-db-insert "outputs" output2))
            (note1-id (detached-db-insert "notes" note1))
            (note2-id (detached-db-insert "notes" note2))
            (metadata1-id (detached-db-insert "metadatas" metadata1))
            (metadata2-id (detached-db-insert "metadatas" metadata2))
            (process1 `(:origin "shell"
                         :output-id ,output1-id
                         :note-id ,note1-id
                         :metadata-id ,metadata1-id))
            (process2 `(:origin "compile"
                         :output-id ,output2-id
                         :note-id ,note2-id
                         :metadata-id ,metadata2-id))
            (process1-id (detached-db-insert "processes" process1))
            (process2-id (detached-db-insert "processes" process2))
            (input1-id (detached-db-insert "inputs" input1))
            (input2-id (detached-db-insert "inputs" input2)))
      
      ;; Step 2: Test cascading delete
      ;; Delete process1 and ensure its dependencies are also deleted, leaving process2 unaffected.
      (detached-db-delete "processes" process1-id)
      (should (null (detached-db-get "SELECT * FROM processes WHERE ID = (?);" `(,process1-id))))
      (should (null (detached-db-get "SELECT * FROM inputs WHERE ID = (?);" `(,input1-id))))
      (message "%s" (detached-db-execute "PRAGMA foreign_key_list(processes);"))
      ;; (detached-db-get "SELECT sqlite_version();")
      ;; (should (null (detached-db-get "SELECT * FROM notes WHERE ID = (?);" `(,note1-id))))
      ;; (should (null (detached-db-get "SELECT * FROM outputs WHERE ID = (?);" `(,output1-id))))
      ;; (should (null (detached-db-get "SELECT * FROM metadatas WHERE ID = (?);" `(,metadata1-id))))

      
      )))

(provide 'detached-db-test)

;;; detached-db-test.el ends here
