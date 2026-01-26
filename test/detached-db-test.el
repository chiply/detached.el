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

(ert-deftest detached-db-add-output ()
  "Test that adding output works."
  (detached-db-test-with-temp-database
    ;; Ensure deduplication works
    (should (eq 1 (detached-db--add-output "Foo")))
    (should (eq 2 (detached-db--add-output "Bar")))
    (should (eq 1 (detached-db--add-output "Foo")))))

;;;;; Get

(ert-deftest detached-db-get-process-persistent-history ()
  "Test that getting the history of a process works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "compile")))
            (history-id (detached-db-add-process-persistent-history
                          (list :process-id process1-id
                            :file "~/.bash_history"
                            :content "ls\nls-la"))))
      (should (detached-db-get-process-persistent-history process1-id))
      (should (not (detached-db-get-process-persistent-history process2-id))))))

(ert-deftest detached-db-test-get-process-output ()
  "Test that getting a process output works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "shell")))
            (output1 "The output of the process"))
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
            (output1 "The output of the input1"))
      (detached-db-add-input-output output1 input1-id)
      (should (equal (detached-db-get-input-output input1-id)
                "The output of the input1"))
      (should (null (detached-db-get-input-output input2-id))))))

(ert-deftest detached-db-test-get-input-number ()
  "Test that getting a input number works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process `(:origin "shell")))
            (process2-id (detached-db-add-process `(:origin "compile")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :start-time 1 :type "session")))
            (input2-id (detached-db-add-input `(:process-id ,process2-id :start-time 2 :type "command")))
            (input3-id (detached-db-add-input `(:process-id ,process2-id :start-time 3 :type "command")))
            (input4-id (detached-db-add-input `(:process-id ,process1-id :start-time 4 :type "command"))))

      ;; Test that getting the number works
      (should (= 1 (detached-db-get-input-number input2-id)))
      (should (= 2 (detached-db-get-input-number input4-id)))
      (should (= 1 (detached-db-get-input-number input1-id)))
      (should (= 2 (detached-db-get-input-number input3-id)))

      ;; Test that going back to input-id works
      (should (= 4 (detached-db-get-input-id process1-id 1)))
      (should (= 2 (detached-db-get-input-id process2-id 1)))
      (should (= 3 (detached-db-get-input-id process2-id 2)))
      (should (null (detached-db-get-input-id process1-id 2))))))

(ert-deftest detached-db-test-get-process-inputs ()
  "Test that getting all inputs for a process works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "compile")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :type "command" :start-time 2 :command "ls")))
            (input2-id (detached-db-add-input `(:process-id ,process1-id :type "command" :start-time 1 :command "ls -la")))
            (input3-id (detached-db-add-input `(:process-id ,process2-id :type "command" :start-time 0 :command "ls -lh"))))
      ;; Verify that ids are ordered correctly
      (should (equal '(1 2)
                (thread-last (detached-db-get-process-inputs process1-id)
                  (seq-map (lambda (it) (plist-get it :id))))))
      (should (equal '(3)
                (thread-last (detached-db-get-process-inputs process2-id)
                  (seq-map (lambda (it) (plist-get it :id)))))))))

(ert-deftest detached-db-test-get-process-inputs-without-output ()
  "Test that getting inputs without output works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id
                                                 :type "command"
                                                 :command "ls"
                                                 :start-time 1)))
            (input2-id (detached-db-add-input `(:process-id ,process1-id
                                                 :type "command"
                                                 :command "pwd"
                                                 :start-time 2)))
            (input3-id (detached-db-add-input `(:process-id ,process1-id
                                                 :type "command"
                                                 :command "whoami"
                                                 :start-time 3))))

      ;; Initially, all inputs should be without output
      (let ((inputs-without-output (detached-db-get-process-inputs-without-output process1-id)))
        (should (= 3 (length inputs-without-output)))
        (should (equal '(1 2 3)
                  (mapcar (lambda (it) (plist-get it :id)) inputs-without-output))))

      ;; Add output to input2
      (detached-db-add-input-output "output for input2" input2-id)

      ;; Now only input1 and input3 should be without output
      (let ((inputs-without-output (detached-db-get-process-inputs-without-output process1-id)))
        (should (= 2 (length inputs-without-output)))
        (should (equal '(1 3)
                  (mapcar (lambda (it) (plist-get it :id)) inputs-without-output))))

      ;; Add output to all remaining inputs
      (detached-db-add-input-output "output for input1" input1-id)
      (detached-db-add-input-output "output for input3" input3-id)

      ;; Now no inputs should be without output
      (should (null (detached-db-get-process-inputs-without-output process1-id))))))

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
            (input0-id (detached-db-add-input `(:process-id ,process1-id :type "session" :start-time 2 :command "bash -i")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :type "command" :start-time 2 :command "ls")))
            (input2-id (detached-db-add-input `(:process-id ,process1-id :type "command" :start-time 1 :command "ls -la")))
            (input3-id (detached-db-add-input `(:process-id ,process1-id :type "command" :start-time 0 :command "ls -lh"))))
      (should (equal '("ls -lh" "ls -la" "ls")
                (detached-db-get-process-history process1-id))))))

(ert-deftest detached-db-test-get-process-session-command ()
  "Test that getting the session command for a process works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "shell")))
            (session-cmd "bash -i")
            (input1-id (detached-db-add-input `(:process-id ,process1-id
                                                 :type "session"
                                                 :command ,session-cmd)))
            (input2-id (detached-db-add-input `(:process-id ,process1-id
                                                 :type "command"
                                                 :command "ls"))))
      ;; Should return the session command
      (should (equal session-cmd (detached-db-get-process-session-command process1-id)))

      ;; Process without session command should return nil
      (should (null (detached-db-get-process-session-command process2-id))))))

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
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :working-directory "/tmp" :command "ls" :status "running")))
            (input2-id (detached-db-add-input `(:process-id ,process1-id :working-directory "/home/user" :command "ls -la")))
            (process1 (detached-db-get-process process1-id))
            (process2-id 2)
            (process2 (detached-db-get-process process2-id)))
      (should process1)
      (should (equal "ls -la" (detached-process-command process1)))
      (should (equal "/home/user" (detached-process-working-directory process1)))
      (should (not (detached-db-get-process process2-id))))))

(ert-deftest detached-db-test-get-process-id ()
  "Test that getting process ID by UUID works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process1 (detached-db-get-process process1-id))
            (uuid (plist-get process1 :uuid)))
      ;; Verify UUID was generated
      (should uuid)
      (should (stringp uuid))

      ;; Test retrieval by UUID
      (should (equal process1-id (detached-db-get-process-id uuid)))

      ;; Test non-existent UUID
      (should (null (detached-db-get-process-id "non-existent-uuid"))))))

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
                   :name "process1"
                   :directory "/tmp/detached")))
            (process2-id
              (detached-db-add-process
                '(:origin "compile"
                   :name "process2"
                   :directory "/tmp/detached")))

            ;; Add inputs with status and timing info
            (input1-id
              (detached-db-add-input
                `(:command "cd /home"
                   :type "command"
                   :process-id ,process1-id
                   :working-directory "/tmp"
                   :status "running"
                   :start-time 1.0
                   :end-time 3.0
                   :exit-code 0)))
            (input2-id
              (detached-db-add-input
                `(:command "ls -la"
                   :type "command"
                   :process-id ,process2-id
                   :working-directory "/home"
                   :status "terminated"
                   :start-time 5.0
                   :end-time 6.0
                   :exit-code 128)))

            ;; Add notes
            (note1-id
              (detached-db-add-note `(:process-id ,process1-id :title "Checking out home")))
            (note2-id
              (detached-db-add-note `(:process-id ,process2-id :title "Compiling"))))

      ;; Test
      (let* ((processes (detached-db-get-processes))
              ;; Sorting by end-time of the processes
              (process2 (seq-elt processes 0))
              (process1 (seq-elt processes 1)))
        ;; Check process1 (check all fields except UUID which is auto-generated)
        (should (equal (plist-get process1 :id) 1))
        (should (stringp (plist-get process1 :uuid)))  ; UUID should be a string
        (should (equal (plist-get process1 :origin) "shell"))
        (should (equal (plist-get process1 :type) "command"))
        (should (equal (plist-get process1 :log-type) nil))
        (should (equal (plist-get process1 :dtach-type) nil))
        (should (equal (plist-get process1 :name) "process1"))
        (should (equal (plist-get process1 :directory) "/tmp/detached"))
        (should (equal (plist-get process1 :attach-fn) nil))
        (should (equal (plist-get process1 :output-parser-fn) nil))
        (should (equal (plist-get process1 :status) "running"))
        (should (equal (plist-get process1 :start-time) 1.0))
        (should (equal (plist-get process1 :end-time) 3.0))
        (should (equal (plist-get process1 :exit-code) 0))
        (should (equal (plist-get process1 :input-count) 1))
        (should (equal (plist-get process1 :note-title) "Checking out home"))
        (should (equal (plist-get process1 :metadata) nil))
        (should (equal (plist-get process1 :command) "cd /home"))
        (should (equal (plist-get process1 :working-directory) "/tmp"))

        ;; Check process2
        (should (equal (plist-get process2 :id) 2))
        (should (stringp (plist-get process2 :uuid)))  ; UUID should be a string
        (should (equal (plist-get process2 :origin) "compile"))
        (should (equal (plist-get process2 :type) "command"))
        (should (equal (plist-get process2 :log-type) nil))
        (should (equal (plist-get process2 :dtach-type) nil))
        (should (equal (plist-get process2 :name) "process2"))
        (should (equal (plist-get process2 :directory) "/tmp/detached"))
        (should (equal (plist-get process2 :attach-fn) nil))
        (should (equal (plist-get process2 :output-parser-fn) nil))
        (should (equal (plist-get process2 :status) "terminated"))
        (should (equal (plist-get process2 :start-time) 5.0))
        (should (equal (plist-get process2 :end-time) 6.0))
        (should (equal (plist-get process2 :exit-code) 128))
        (should (equal (plist-get process2 :input-count) 1))
        (should (equal (plist-get process2 :note-title) "Compiling"))
        (should (equal (plist-get process2 :metadata) nil))
        (should (equal (plist-get process2 :command) "ls -la"))
        (should (equal (plist-get process2 :working-directory) "/home"))))))

(ert-deftest detached-db-test-get-processes-with-filter ()
  "Test getting processes with ID filter."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell" :name "proc1")))
            (process2-id (detached-db-add-process '(:origin "compile" :name "proc2")))
            (process3-id (detached-db-add-process '(:origin "shell" :name "proc3")))
            ;; Add at least one input to each process so they can be queried
            (input1-id (detached-db-add-input `(:process-id ,process1-id :command "cmd1")))
            (input2-id (detached-db-add-input `(:process-id ,process2-id :command "cmd2")))
            (input3-id (detached-db-add-input `(:process-id ,process3-id :command "cmd3"))))

      ;; Get all processes
      (should (= 3 (length (detached-db-get-processes))))

      ;; Get specific processes
      (let ((filtered (detached-db-get-processes (list process1-id process3-id))))
        (should (= 2 (length filtered)))
        (should (member process1-id (mapcar (lambda (p) (plist-get p :id)) filtered)))
        (should (member process3-id (mapcar (lambda (p) (plist-get p :id)) filtered)))
        (should (not (member process2-id (mapcar (lambda (p) (plist-get p :id)) filtered))))))))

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
              (detached-db-add-process-output "Output for Process 1" process1-id))
            (output2-id
              (detached-db-add-process-output "Output for Process 2" process2-id))
            (output3-id
              (detached-db-add-input-output "Output for Input 1" input1-id))
            (output4-id
              (detached-db-add-input-output "Output for Input 2" input2-id))

            ;; Add notes
            (note1-id
              (detached-db-add-note `(:process-id ,process1-id :title "Note 1")))
            (note2-id
              (detached-db-add-note `(:process-id ,process2-id :title "Note 2")))

            ;; Add input metadatas
            ;; Metadata1 input1 exclusive
            ;; Metadata2 shared between inputs
            ;; Metadata3 input2 exclusive
            (input1-metadata1-id
              (detached-db-add-input-metadata '(:content "Metadata 1" :hash "hash1") input1-id))
            (input1-metadata2-id
              (detached-db-add-input-metadata '(:content "Metadata 2" :hash "hash2") input1-id))
            (input2-metadata2-id
              (detached-db-add-input-metadata '(:content "Metadata 2" :hash "hash2") input2-id))
            (input2-metadata3-id
              (detached-db-add-input-metadata '(:content "Metadata 3" :hash "hash3") input2-id)))

      ;; Step 2: Test cascading delete
      ;; Delete process1 and ensure its dependencies are also deleted, leaving process2 unaffected.
      (detached-db-delete-process process1-id)
      (should (null (detached-db-get-process process1-id)))
      (should (null (detached-db-get "SELECT * FROM inputs WHERE id = (?);" `(,input1-id))))
      (should (null (detached-db-get "SELECT * FROM notes WHERE id = (?);" `(,note1-id))))
      (should (null (detached-db-get "SELECT * FROM outputs WHERE id = (?);" `(,output1-id))))
      (should (null (detached-db-get "SELECT * FROM outputs WHERE id = (?);" `(,output3-id))))
      (should (null (detached-db-get "SELECT * FROM metadatas WHERE id = (?);" `(,input1-metadata1-id))))
      (should (detached-db-get "SELECT * FROM metadatas WHERE id = (?);" `(,input1-metadata2-id)))
      ;; Verify no effect on process2
      (should (not (null (detached-db-get-process process2-id))))
      (should (not (null (detached-db-get "SELECT * FROM inputs WHERE id = (?);" `(,input2-id)))))
      (should (not (null (detached-db-get "SELECT * FROM notes WHERE id = (?);" `(,note2-id)))))
      (should (not (null (detached-db-get "SELECT * FROM outputs WHERE id = (?);" `(,output2-id)))))
      (should (not (null (detached-db-get "SELECT * FROM outputs WHERE id = (?);" `(,output4-id)))))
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

(ert-deftest detached-db-test-update-input ()
  "Test that updating an input works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id
                                                 :command "ls"
                                                 :status "running"
                                                 :working-directory "/tmp"))))
      ;; Verify initial state
      (let ((input (detached-db-get-input input1-id)))
        (should (equal "ls" (plist-get input :command)))
        (should (equal "running" (plist-get input :status))))

      ;; Update the input
      (detached-db-update-input `(:status "completed" :exit-code 0) input1-id)

      ;; Verify updated state
      (let ((updated-input (detached-db-get-input input1-id)))
        (should (equal "completed" (plist-get updated-input :status)))
        (should (equal 0 (plist-get updated-input :exit-code)))
        ;; Command should remain unchanged
        (should (equal "ls" (plist-get updated-input :command)))))))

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
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "shell")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :status "running" :command "cmd1")))
            (input2-id (detached-db-add-input `(:process-id ,process2-id :status "terminated" :command "cmd2"))))
      (should (detached-db-process-terminated-p process2-id))
      (should (not (detached-db-process-terminated-p process1-id))))))

(ert-deftest detached-db-test-process-initialized-p ()
  "Test that detecting an initialized process works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "shell")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :status "running" :command "cmd1")))
            (input2-id (detached-db-add-input `(:process-id ,process2-id :status "initialized" :command "cmd2"))))
      (should (detached-db-process-initialized-p process2-id))
      (should (not (detached-db-process-initialized-p process1-id))))))

(ert-deftest detached-db-test-process-exist-p ()
  "Test that checking if a process with an id exist works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id 2))
      (should (detached-db-process-exist-p process1-id))
      (should (not (detached-db-process-exist-p process2-id))))))

(ert-deftest detached-db-test-process-has-note-p ()
  "Test that checking if a process has a note works."
  (detached-db-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell")))
            (process2-id (detached-db-add-process '(:origin "compile"))))

      ;; Initially, neither process has a note
      (should (not (detached-db-process-has-note-p process1-id)))
      (should (not (detached-db-process-has-note-p process2-id)))

      ;; Add note to process1
      (detached-db-add-note `(:process-id ,process1-id :title "Test Note"))

      ;; Now process1 should have a note, but not process2
      (should (detached-db-process-has-note-p process1-id))
      (should (not (detached-db-process-has-note-p process2-id)))

      ;; Test with non-existent process ID
      (should (not (detached-db-process-has-note-p 999))))))

(provide 'detached-db-test)

;;; detached-db-test.el ends here
