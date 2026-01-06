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

;;;;; Init

(ert-deftest detached-db-test-init ()
  "Test `detached-db-init'."
  (detached-db-test-with-temp-database
    (should (sqlitep detached-db--connection))
    (should (= 1 (caar (detached-db-select "PRAGMA foreign_keys;"))))))

;;;;; General

(ert-deftest detached-db-test-insert ()
  "Test `detached-db-insert'."
  (detached-db-test-with-temp-database
    (let ((process1 '(:origin "shell" :uuid "1"))
           (process2 '(:origin "shell" :uuid "2")))
      ;; Insert
      (should (equal 1 (detached-db-insert "processes" process1)))
      (should (equal 2 (detached-db-insert "processes" process2)))

      ;; Expect the same content back but with ids now
      (should
        (equal `((:id 1 :origin "shell") (:id 2 :origin "shell"))
          (detached-db-get "SELECT id, origin FROM processes;"))))))

(ert-deftest detached-db-test-transaction ()
  "Test database transaction with multiple operations."
  (detached-db-test-with-temp-database
    (let ((process1 '(:origin "shell" :uuid "1"))
           (process2 '(:origin "compile" :uuid "2")))
      
      (detached-db-transaction
        ;; Insert within a transaction
        (detached-db-insert "processes" process1)
        (detached-db-insert "processes" process2))

      ;; Verify both processes have been inserted
      (should
        (equal `((:id 1 :origin "shell") (:id 2 :origin "compile"))
          (detached-db-get "SELECT id, origin FROM processes;"))))))

(ert-deftest detached-db-test-process-auto-increment ()
  "Test that auto increment is enabled for processes."
  (detached-db-test-with-temp-database
    (let ((process1-id (detached-db-add-process '(:origin "shell")))
           (process2-id (detached-db-add-process '(:origin "compile"))))
      (should (= 2 process2-id))
      (detached-db-delete-process process2-id)
      (should (= 3 (detached-db-add-process '(:origin "compile")))))))

;;;;; Add

(ert-deftest detached-db-test-add-note ()
  "Test that adding a note works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (note1 `(:title "Test 1" :content "Testing 1" :process-id ,process1-id))
            (note2 `(:title "Test 2" :content "Testing 2" :process-id ,process1-id))
            (expected-note `(:id 1 :process-id ,process1-id :title "Test 1" :content "Testing 1" :mode nil)))
      (detached-db-add-note note1)
      (should (equal (detached-db-get-process-note process1-id) expected-note))
      ;; Test that adding a second note fails when referencing the same process
      (should-error (detached-db-add-note note2)
        :type 'sqlite-error))))

(ert-deftest detached-db-test-add-process-metadata ()
  "Test that adding process metadata works."
  (detached-db-test-with-temp-database
    (let* (;; Add processes
            (process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "compile")))

            ;; Define metadata
            (commit1 `(:key "git-commit" :value "3069770a561fb542fb4ab695611701a956624070"))
            (commit2 `(:key "git-commit" :value "ac79149051adda203f030d0a4685ed1f1cbf5bdd"))
            (fun `(:key "fun" :value (lambda () (message "`detached' test")))))

      ;; Add metadata
      (should (detached-db-add-process-metadata commit1 process1-id))
      (should (detached-db-add-process-metadata commit1 process1-id))
      (should (detached-db-add-process-metadata commit2 process1-id))
      (should (detached-db-add-process-metadata fun process1-id))

      ;; Retrieve all metadata for process
      ;; (notice how it deduplicates commit1)
      (should (equal `(,commit1 ,commit2 ,fun) (detached-db-get-process-metadata process1-id)))

      ;; Should not get any metdata for process2
      (should (null (detached-db-get-process-metadata process2-id))))))

;;;;; Get

(ert-deftest detached-db-test-get-process-output ()
  "Test that getting a process output works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "shell")))
            (output1 `(:content "The output of the process")))
      (detached-db-add-process-output output1 process1-id)
      (should (equal (detached-db-get-process-output process1-id)
                "The output of the process"))
      (should (null (detached-db-get-process-output process2-id))))))

(ert-deftest detached-db-test-get-input-output ()
  "Test that getting a input output works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process `(:origin "shell")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :start-time 1)))
            (input2-id (detached-db-add-input `(:process-id ,process1-id :start-time 2)))
            (output1 `(:content "The output of the input1")))
      (detached-db-add-input-output output1 input1-id)
      (should (equal (detached-db-get-input-output input1-id)
                "The output of the input1"))
      (should (null (detached-db-get-input-output input2-id))))))

(ert-deftest detached-db-test-get-input-number ()
  "Test that getting a input number works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process `(:origin "shell")))
            (process2-id (detached-db-add-process `(:origin "compile")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :start-time 1)))
            (input2-id (detached-db-add-input `(:process-id ,process2-id :start-time 2)))
            (input3-id (detached-db-add-input `(:process-id ,process2-id :start-time 3)))
            (input4-id (detached-db-add-input `(:process-id ,process1-id :start-time 4))))

      ;; Test that getting the number works
      (should (= 1 (detached-db-get-input-number input2-id)))
      (should (= 2 (detached-db-get-input-number input4-id)))
      (should (= 1 (detached-db-get-input-number input1-id)))
      (should (= 2 (detached-db-get-input-number input3-id)))

      ;; Test that going back to input-id works
      (should (= 1 (detached-db-get-input-id process1-id 1)))
      (should (= 2 (detached-db-get-input-id process2-id 1)))
      (should (= 3 (detached-db-get-input-id process2-id 2)))
      (should (= 4 (detached-db-get-input-id process1-id 2))))))

(ert-deftest detached-db-test-get-process-input ()
  "Test that getting all input for a process works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "compile")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :start-time 2 :command "ls")))
            (input2-id (detached-db-add-input `(:process-id ,process1-id :start-time 1 :command "ls -la")))
            (input3-id (detached-db-add-input `(:process-id ,process2-id :start-time 0 :command "ls -lh"))))
      ;; Verify that ids are order by the start time
      (should (equal '(2 1)
                (thread-last (detached-db-get-process-input process1-id)
                  (seq-map (lambda (it) (plist-get it :id))))))
      (should (equal '(3)
                (thread-last (detached-db-get-process-input process2-id)
                  (seq-map (lambda (it) (plist-get it :id)))))))))

(ert-deftest detached-db-test-get-input ()
  "Test that getting input works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :start-time 2 :command "ls"))))
      (should (detached-db-get-input input1-id))
      (should (not (detached-db-get-input 2))))))

(ert-deftest detached-db-test-get-process-history ()
  "Test that getting history for a process works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :start-time 2 :command "ls")))
            (input2-id (detached-db-add-input `(:process-id ,process1-id :start-time 1 :command "ls -la")))
            (input3-id (detached-db-add-input `(:process-id ,process1-id :start-time 0 :command "ls -lh"))))
      (should (equal '("ls -lh" "ls -la" "ls")
                (detached-db-get-process-history process1-id))))))

(ert-deftest detached-db-test-get-note ()
  "Test that getting a note works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (note1 `(:title "Test 1" :content "Testing 1" :process-id ,process1-id))
            (note-id1 (detached-db-add-note note1))
            (expected-note `(:id 1 :process-id ,process1-id :title "Test 1" :content "Testing 1" :mode nil)))
      (should (equal (detached-db-get-process-note process1-id) expected-note))
      (should (null (detached-db-get-process-note 2))))))

(ert-deftest detached-db-test-get-process ()
  "Test that getting a process with an id works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell" :status "running")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :working-directory "/tmp" :command "ls")))
            (process1 (detached-db-get-process process1-id))
            (process2-id 2)
            (process2 (detached-db-get-process process2-id)))
      (should process1)
      ;; TODO: What should I do with these properties now when I changed the tables structure
      ;; Do I need them in the query or not?
      ;; (should (equal "ls" (detached-process-command process1)))
      ;; (should (equal "/tmp" (detached-process-working-directory process1)))
      (should (not (detached-db-get-process process2-id))))))

(ert-deftest detached-db-test-get-process-by-uuid ()
  "Test that getting a process with an uuid works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-insert "processes" '(:origin "shell" :status "running" :uuid "123"))))
      (detached-db-execute "SELECT * FROM processes")
      (should (detached-db-get-process-by-uuid "123"))
      (should (not (detached-db-get-process "456"))))))

(ert-deftest detached-db-test-get-input-metadata ()
  "Test that getting input metadata works."
  (detached-db-test-with-temp-database
    (let* (;; Add process
            (process1-id (detached-db-add-process '(:origin "shell")))
            ;; Add inputs
            (input1-id (detached-db-add-input `(:process-id ,process1-id :command "ls")))
            (input2-id (detached-db-add-input `(:process-id ,process1-id :command "ls -lah")))

            ;; Define metadata
            (commit1 `(:key "git-commit" :value "3069770a561fb542fb4ab695611701a956624070"))
            (commit2 `(:key "git-commit" :value "ac79149051adda203f030d0a4685ed1f1cbf5bdd"))
            (fun `(:key "fun" :value (lambda () (message "`detached' test")))))

      ;; Add metadata
      (should (detached-db-add-input-metadata commit1 input1-id))
      (should (detached-db-add-input-metadata commit1 input1-id))
      (should (detached-db-add-input-metadata commit2 input1-id))
      (should (detached-db-add-input-metadata fun input1-id))

      ;; Retrieve all metadata for input
      ;; (notice how it deduplicates commit1)
      (should (equal `(,commit1 ,commit2 ,fun) (detached-db-get-input-metadata input1-id)))

      ;; Should not get any metdata for input2
      (should (null (detached-db-get-input-metadata input2-id))))))

(ert-deftest detached-db-test-get-processes ()
  "Test that getting processes works as expected."
  (detached-db-test-with-temp-database
    (let* (
            ;; Add processes
            (process1-id
              (detached-db-add-process
                '(:origin "shell"
                   :status "running"
                   :name "process1"
                   :directory "/tmp/detached"
                   :start_time 1
                   :end_time 3
                   :duration 2
                   :exit-code 0)))
            (process2-id
              (detached-db-add-process
                '(:origin "compile"
                   :status "terminated"
                   :name "process2"
                   :directory "/tmp/detached"
                   :start_time 5
                   :end_time 6
                   :duration 1
                   :exit-code 128)))

            ;; Add inputs
            (input1-id
              (detached-db-add-input
                `(:command "cd /home" :process-id ,process1-id :working-directory "/tmp")))
            (input2-id
              (detached-db-add-input
                `(:command "ls -la" :process-id ,process2-id :working-directory "/home")))

            ;; Add notes
            (note1-id
              (detached-db-add-note `(:process-id ,process1-id :title "Checking out home")))
            (note2-id
              (detached-db-add-note `(:process-id ,process2-id :title "Compiling")))

            ;; Add process metadatas
            (process1-metadata1-id
              (detached-db-add-process-metadata '(:git-commit "99a7f77f6f0292decea91782fd69778c75566219" :is-displayable t) process1-id))
            (process1-metadata2-id
              (detached-db-add-process-metadata '(:git-clean-directory nil :is-displayable t) process1-id))
            (process2-metadata3-id
              (detached-db-add-process-metadata '(:git-commit "a4814b389dc465d3a05c83ec0fabe3fb3fb50718" :is-displayable t) process2-id )))

      ;; Test
      (let* ((processes (detached-db-get-processes))
              ;; Sorting by end-time of the processes
              (process2 (seq-elt processes 0))
              (process1 (seq-elt processes 1)))
        (should (equal process1
                  '(:id 1 :origin "shell" :status "running" :name "process1" :directory
                     "/tmp/detached" :start-time 1.0 :end-time 3.0 :duration 2.0
                     :exit-code 0 :attach nil :type nil :input-count 1 :note-title
                     "Checking out home" :metadata nil
                     :command "cd /home" :working-directory "/tmp")))
        (should (equal process2
                  '(:id 2 :origin "compile" :status "terminated" :name "process2"
                     :directory "/tmp/detached" :start-time 5.0 :end-time 6.0 :duration 1.0
                     :exit-code 128 :attach nil :type nil :input-count 1 :note-title "Compiling" :metadata nil
                     :command "ls -la" :working-directory "/home")))))))

(ert-deftest detached-db-test-get-running-process-directories ()
  "Test that getting the running process directories works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell" :directory "/tmp" :status "running")))
            (process2-id (detached-db-add-process '(:origin "shell" :directory "/home" :status "terminated")))
            (process3-id (detached-db-add-process '(:origin "shell" :directory "/usr" :status "running"))))
      (should (equal '("/tmp" "/usr") (detached-db-get-running-process-directories)))))

  (detached-db-test-with-temp-database
    (should (null (detached-db-get-running-process-directories)))))

;;;;; Delete

(ert-deftest detached-db-test-delete-note ()
  "Test that deleting a note works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "shell"))) 
            (note-id1 (detached-db-add-note `(:title "Test 1" :content "Testing 1" :process-id ,process1-id)))
            (note-id2 (detached-db-add-note `(:title "Test 2" :content "Testing 2" :process-id ,process2-id))))
      (should (equal 2 (length (detached-db-get "SELECT * FROM notes"))))
      (detached-db-delete-process-note process1-id)
      (should (null (detached-db-get "SELECT * FROM notes WHERE id = (?);" `(,note-id1))))
      (should (not (null (detached-db-get "SELECT * FROM notes WHERE id = (?);" `(,note-id2))))))))

(ert-deftest detached-db-test-delete ()
  "Test `detached-db-delete'."
  (detached-db-test-with-temp-database
    (let (
           ;; Insert two processes
           (process1-id (detached-db-add-process '(:origin "shell")))
           (process2-id (detached-db-add-process '(:origin "compile"))))
      
      ;; Delete first process
      (should (detached-db-delete-process process1-id))

      ;; Expect only the second process to remain
      (should
        (equal `((:id ,process2-id :origin "compile"))
          (detached-db-get "SELECT id, origin FROM processes;"))))))

(ert-deftest detached-db-test-delete-process ()
  "Test that deleting a process removes all data related to it."
  (detached-db-test-with-temp-database
    (let* (
            ;; Step 1: Insert into database
            ;; Add processes
            (process1-id
              (detached-db-add-process '(:origin "shell")))
            (process2-id
              (detached-db-add-process '(:origin "compile")))

            ;; Add inputs
            (input1-id
              (detached-db-add-input
                `(:command "Input 1" :process-id ,process1-id :working-directory "/tmp")))
            (input2-id
              (detached-db-add-input
                `(:command "Input 2" :process-id ,process2-id :working-directory "/tmp")))
            
            ;; Add outputs
            (output1-id
              (detached-db-add-process-output '(:content "Output for Process 1") process1-id))
            (output2-id
              (detached-db-add-process-output '(:content "Output for Process 2") process2-id))
            (output3-id
              (detached-db-add-input-output '(:content "Output for Input 1") input1-id))
            (output4-id
              (detached-db-add-input-output '(:content "Output for Input 2") input2-id))
            
            ;; Add notes
            (note1-id
              (detached-db-add-note `(:process-id ,process1-id :title "Note 1")))
            (note2-id
              (detached-db-add-note `(:process-id ,process2-id :title "Note 2")))
            
            ;; Add process metadatas
            ;; Metadata1 process1 exclusive
            ;; Metadata2 shared between processes
            ;; Metadata3 process2 exclusive
            (process1-metadata1-id
              (detached-db-add-process-metadata '(:content "Metadata 1" :hash "hash1") process1-id))
            (process1-metadata2-id
              (detached-db-add-process-metadata '(:content "Metadata 2" :hash "hash2") process1-id))
            (process2-metadata2-id
              (detached-db-add-process-metadata '(:content "Metadata 2" :hash "hash2") process2-id))
            (process2-metadata3-id
              (detached-db-add-process-metadata '(:content "Metadata 3" :hash "hash3") process2-id))

            ;; Add input metadatas
            ;; Metadata4 input1 exclusive
            ;; Metadata5 shared between inputs
            ;; Metadata6 input2 exclusive
            (input1-metadata1-id
              (detached-db-add-input-metadata '(:content "Metadata 1" :hash "hash1") input1-id))
            (input1-metadata2-id
              (detached-db-add-input-metadata '(:content "Metadata 2" :hash "hash2") input1-id))
            (input2-metadata2-id
              (detached-db-add-input-metadata '(:content "Metadata 2" :hash "hash2") input2-id))
            (input2-metadata3-id
              (detached-db-add-input-metadata '(:content "Metadata 3" :hash "hash3") input1-id)))

      ;; Step 2: Test cascading delete
      ;; Delete process1 and ensure its dependencies are also deleted, leaving process2 unaffected.
      (detached-db-delete-process process1-id)
      (should (null (detached-db-get-process process1-id)))
      (should (null (detached-db-get "SELECT * FROM inputs WHERE id = (?);" `(,input1-id))))
      (should (null (detached-db-get "SELECT * FROM notes WHERE id = (?);" `(,note1-id))))
      (should (null (detached-db-get "SELECT * FROM outputs WHERE id = (?);" `(,output1-id))))
      (should (null (detached-db-get "SELECT * FROM outputs WHERE id = (?);" `(,output3-id))))
      (should (null (detached-db-get "SELECT * FROM metadatas WHERE id = (?);" `(,process1-metadata1-id))))
      (should (detached-db-get "SELECT * FROM metadatas WHERE id = (?);" `(,process1-metadata2-id)))
      (should (null (detached-db-get "SELECT * FROM metadatas WHERE id = (?);" `(,input1-metadata1-id))))
      (should (detached-db-get "SELECT * FROM metadatas WHERE id = (?);" `(,input1-metadata2-id)))
      ;; Verify no effect on process2
      (should (not (null (detached-db-get-process process2-id))))
      (should (not (null (detached-db-get "SELECT * FROM inputs WHERE id = (?);" `(,input2-id)))))
      (should (not (null (detached-db-get "SELECT * FROM notes WHERE id = (?);" `(,note2-id)))))
      (should (not (null (detached-db-get "SELECT * FROM outputs WHERE id = (?);" `(,output2-id)))))
      (should (not (null (detached-db-get "SELECT * FROM outputs WHERE id = (?);" `(,output4-id)))))
      (should (not (null (detached-db-get "SELECT * FROM metadatas WHERE id = (?);" `(,process2-metadata2-id)))))
      (should (not (null (detached-db-get "SELECT * FROM metadatas WHERE id = (?);" `(,process2-metadata3-id)))))
      (should (not (null (detached-db-get "SELECT * FROM metadatas WHERE id = (?);" `(,input2-metadata2-id)))))
      (should (not (null (detached-db-get "SELECT * FROM metadatas WHERE id = (?);" `(,input2-metadata3-id))))))))

;;;;; Update

(ert-deftest detached-db-test-process-update ()
  "Test that updating a process is working."
  (detached-db-test-with-temp-database
    (let ((process1-id (detached-db-add-process '(:origin "shell"))))
      ;; Update
      (detached-db-update-process `(:origin "compile") process1-id)

      ;; Expect the updated content back
      (should
        (equal `(:id 1 :origin "compile")
          (car (detached-db-get "SELECT id, origin FROM processes;")))))))

(ert-deftest detached-db-test-update-note ()
  "Test that updating a note works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (note-id1 (detached-db-add-note `(:title "Test 1" :content "Before" :process-id ,process1-id))))
      (should (equal "Before"
                (plist-get (detached-db-get-process-note process1-id) :content)))
      (detached-db-update-process-note `(:content "After") process1-id)
      (should (equal "After"
                (plist-get (detached-db-get-process-note process1-id) :content))))))

;;;;; Predicate

(ert-deftest detached-db-test-process-terminated-p ()
  "Test that detecting a terminated process works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell" :status "running")))
            (process2-id (detached-db-add-process '(:origin "shell" :status "terminated"))))
      (should (detached-db-process-terminated-p process2-id))
      (should (not (detached-db-process-terminated-p process1-id))))))

(ert-deftest detached-db-test-process-initialized-p ()
  "Test that detecting an initialized process works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell" :status "running")))
            (process2-id (detached-db-add-process '(:origin "shell" :status "initialized"))))
      (should (detached-db-process-initialized-p process2-id))
      (should (not (detached-db-process-initialized-p process1-id))))))

(ert-deftest detached-db-test-process-exist-p ()
  "Test that checking if a process with an id exist works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell" :status "running")))
            (process2-id 2))
      (should (detached-db-process-exist-p process1-id))
      (should (not (detached-db-process-exist-p process2-id))))))

(provide 'detached-db-test)

;;; detached-db-test.el ends here
