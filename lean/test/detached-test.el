;;; detached-test.el --- Tests for detached.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached)

;;;; Support

(defmacro detached-db-test--with-temp-database (&rest body)
  "Initialize a `detached' database and evaluate BODY."
  `(let* ((temp-directory (make-temp-file "detached-db-test" t))
		   (detached-db-file (expand-file-name "detached.db" temp-directory))
           (detached--db-connection nil))
	 (unwind-protect
	   (progn
		 (detached-db-init)
		 ,@body)
	   (delete-directory temp-directory t))))

(cl-defun detached-db-test--create-process (&key id type command directory working-directory status exit-code)
  "Create a process property list as the one returned from the database."
  `(:id ,id
     :origin "test"
     :command ,(or command "ls")
     :type ,(or type "command")
     :log-type "terminal"
     :dtach-type "command"
     :directory ,(or directory "/tmp/detached")
     :working-directory ,(or working-directory "~/")
     :name "test"
     :annotation "this is a test"
     :attach "compile"
     :start-time 0.0
     :end-time 1.1
     :status ,(or status "running")
     :exit-code ,(or exit-code 0)
     :history "~/.bash_history"
     :number-of-input 0
     :metadata nil))

(defun detached-db-test--add-process (process)
  "Add PROCESS to the database."
  (detached--db-add-process :id (plist-get process :id)
    :origin (plist-get process :origin)
    :command (plist-get process :command)
    :type (plist-get process :type)
    :log-type (plist-get process :log-type)
    :dtach-type (plist-get process :dtach-type)
    :directory (plist-get process :directory)
    :working-directory (plist-get process :working-directory)
    :status (plist-get process :status)
    :name (plist-get process :name)
    :annotation (plist-get process :annotation)
    :attach (plist-get process :attach)
    :start-time (plist-get process :start-time)
    :end-time (plist-get process :end-time)
    :exit-code (plist-get process :exit-code)
    :history (plist-get process :history)
    :number-of-input (plist-get process :number-of-input)
    :metadata (prin1-to-string (plist-get process :metadata))))

;;;; Tests

;;;;; Database

(ert-deftest detached-db-init-test ()
  "Test `detached-db-init'."
  (detached-db-test--with-temp-database
    (should (sqlitep detached--db-connection))))

(ert-deftest detached--db-add-metadata-test ()
  "Test adding a metadata to the `detached' database."
  (detached-db-test--with-temp-database
    (let* ((test-metadata '((key1 . "value1") (key2 . "value2")))
            ;; Add metadata to the database.
            (id (detached--db-add-metadata test-metadata)))
      ;; Retrieve metadata from the database.
      (let ((retrieved-content (detached--db-get-metadata id)))
        ;; Assert that the retrieved content matches the expected content.
        (should (equal `(:id 0 :content ,test-metadata)
                  retrieved-content))))))

(ert-deftest detached--db-add-note-test ()
  "Test adding a note to the `detached' database."
  (detached-db-test--with-temp-database
    (let* ((md-note-id (detached--db-add-note "This is a markdown note." 'markdown-mode))
            (org-note-id (detached--db-add-note "This is an org note." 'org-mode))
            (results-md (detached--db-get-note md-note-id))
            (results-org (detached--db-get-note org-note-id)))
      (should (equal `(:id 0 :content "This is a markdown note." :mode markdown-mode)
                results-md))
      (should (equal `(:id 1 :content "This is an org note." :mode org-mode)
                results-org)))))

(ert-deftest detached--db-add-process-test ()
  "Test `detached--db-add-process'."
  (detached-db-test--with-temp-database
    (let ((process1 (detached-db-test--create-process :id "foo_0" :type "command" :command "ls"))
           (process2 (detached-db-test--create-process :id "bar_0" :type "session" :command "bash")))
      ;; Add proccesses
      (detached-db-test--add-process process1)
      (detached-db-test--add-process process2)
      ;; Get processes
      (setq test (detached-get-process "foo_0"))
      (setq test2 process1)
      (should (equal (detached-get-process "foo_0") process1))
      (should (equal (detached-get-process "bar_0") process2)))))

(ert-deftest detached-get-processes-test ()
  "Test `detached-get-processes'."
  (detached-db-test--with-temp-database
    (let ((process1 (detached-db-test--create-process :id "foo_0" :type "command" :command "ls"))
           (process2 (detached-db-test--create-process :id "bar_0" :type "session" :command "bash")))
      ;; Add proccesses
      (detached-db-test--add-process process1)
      (detached-db-test--add-process process2)
      ;; Get processes
      (should (equal (detached-get-processes) `(,process1 ,process2))))))

(ert-deftest detached--db-delete-process-test ()
  "Test `detached--db-delete-process'."
  (detached-db-test--with-temp-database
    (let ((process1 (detached-db-test--create-process :id "foo_0" :type "command" :command "ls"))
           (process2 (detached-db-test--create-process :id "bar_0" :type "session" :command "bash")))
      ;; Add proccesses
      (detached-db-test--add-process process1)
      (detached-db-test--add-process process2)
      ;; Delete process
      (detached--db-delete-process :id "foo_0")
      ;; Get processes
      (should (equal (detached-get-processes) `(,process2))))))

(ert-deftest detached--db-update-process-value-test ()
  "Test `detached--db-update-process-value'."
  (detached-db-test--with-temp-database
    (let ((process (detached-db-test--create-process :id "foo_0" :type "command" :command "ls"))
           (updated-process (detached-db-test--create-process :id "foo_0" :type "session" :command "ls")))
      ;; Add proccess
      (detached-db-test--add-process process)
      ;; Update process
      (detached--db-update-process-value :id "foo_0" :key "type" :value "session")
      ;; Get processes
      (should (equal (detached-get-processes) `(,updated-process))))))

;;;;; Other

(ert-deftest detached-get-process-directory-test ()
  "Test function `detached--get-process-directory'."
  (let ((default-directory "/tmp")
         (detached-process-directory "/tmp/test/detached"))
    (detached--get-process-directory 'local))
  (let ((default-directory "/ssh:remote:/tmp/test/detached")
         (detached-process-directory "/tmp/test/detached2"))
    (should (string= (detached--get-process-directory 'local) "/tmp/test/detached2"))
    (should (string= (detached--get-process-directory 'remote) "/ssh:remote:/tmp/test/detached2"))))

(ert-deftest detached-get-process-working-directory-test ()
  "Test function `detached--get-process-working-directory'."
  (let ((default-directory "/tmp/test"))
    (should (string= (detached--get-process-working-directory 'local) "/tmp/test")))
  (let ((default-directory "/ssh:remote:/tmp/test")
         (detached-process-directory "/tmp/detached"))
    (should (string= (detached--get-process-working-directory 'remote) "/ssh:remote:/tmp/test"))
    (should (string= (detached--get-process-working-directory 'local) "/tmp/detached"))))

(ert-deftest detached-process-directory-test ()
  "Test function `detached-process-directory'."
  (let* ((process `(:directory "/tmp/foo")))
    (should (string= (detached-process-directory process) "/tmp/foo"))))

(ert-deftest detached-process-remote-p-test ()
  "Test function `detached-process-remote-p'."
  (let* ((process `(:directory "/tmp/foo"))
          (remote-process `(:directory "/ssh:remote:/tmp/foo")))
    (should (not (detached-process-remote-p process)))
    (should (detached-process-remote-p remote-process))))

(ert-deftest detached-process-id-test ()
  "Test function `detached-process-id'."
  (let* ((process `(:id 1)))
    (should (eq (detached-process-id process) 1))))

(ert-deftest detached-process-socket-test ()
  "Test function `detached-process-socket'."
  (let* ((process `(:id "1" :directory "/tmp/foo"))
          (remote-process `(:id "2" :directory "/ssh:remote:/tmp/foo")))
    (should (string= (detached-process-socket remote-process :relative-path t) "/tmp/foo/2.socket"))
    (should (string= (detached-process-socket process :relative-path t) "/tmp/foo/1.socket"))
    (should (string= (detached-process-socket process) "/tmp/foo/1.socket"))
    (should (string= (detached-process-socket remote-process) "/ssh:remote:/tmp/foo/2.socket"))))

(ert-deftest detached-process-log-test ()
  "Test function `detached-process-log'."
  (let* ((process `(:id "1" :directory "/tmp/foo"))
          (remote-process `(:id "2" :directory "/ssh:remote:/tmp/foo")))
    (should (string= (detached-process-log remote-process :relative-path t) "/tmp/foo/2.detached"))
    (should (string= (detached-process-log process :relative-path t) "/tmp/foo/1.detached"))
    (should (string= (detached-process-log process) "/tmp/foo/1.detached"))
    (should (string= (detached-process-log remote-process) "/ssh:remote:/tmp/foo/2.detached"))))

(ert-deftest detached-process-attach-cmd-test ()
  "Test function `detached--process-attach-cmd'."
  (let* ((detached-dtach-program "dtach")
          (process `(:id "1" :directory "/tmp/foo"))
          (remote-process `(:id "2" :directory "/ssh:remote:/tmp/bar")))
    (should (equal (detached--process-attach-cmd process)
              `("dtach" "-a" "/tmp/foo/1.socket")))
    (should (equal (detached--process-attach-cmd remote-process)
              `("dtach" "-a" "/tmp/bar/2.socket")))))

(ert-deftest detached-process-config-test ()
  "Test function `detached-process-config'."
  (let ((detached--process-config nil))
    (detached--set-process-config :origin 'test)
    (detached--set-process-config :log-type 'terminal)
    (should (equal (detached--get-process-config :origin) 'test))
    (should (equal (detached--get-process-config :log-type) 'terminal))))

(ert-deftest detached-process-script-cmd-test ()
  "Test function `detached--process-script-cmd'."
  (let* ((command-process `(:id "1" :directory "/ssh:remote:/tmp/bar" :command "foo" :dtach-type "command"))
          (session-process `(:id "2" :directory "/ssh:remote:/tmp/bar" :command "bar" :dtach-type "session")))
    (should (equal (detached--process-script-cmd command-process)
              "script --quiet --flush --return --log-out /tmp/bar/1.detached --command \"foo\""))
    (should (equal (detached--process-script-cmd session-process)
              "script --quiet --flush --return --log-out /tmp/bar/2.detached"))))

(ert-deftest detached-process-tee-cmd-test ()
  "Test function `detached--process-tee-cmd'."
  (let* ((detached-process-shell "bash")
          (command-process `(:id "1" :directory "/ssh:remote:/tmp/bar" :command "foo" :dtach-type "command"))
          (session-process `(:id "2" :directory "/ssh:remote:/tmp/bar" :command "bar" :dtach-type "session")))
    (should (equal (detached--process-tee-cmd command-process)
              "{ bash -c \"foo\"; } 2>&1 | tee /tmp/bar/1.detached"))
    (should (equal (detached--process-tee-cmd session-process)
              "{ bar; } 2>&1 | tee /tmp/bar/2.detached"))))

(ert-deftest detached-process-create-cmd-test ()
  "Test function `detached--process-create-cmd'."
  (cl-letf* (((symbol-function #'detached--process-script-cmd)
               (lambda (&rest _input) "script"))
              ((symbol-function #'detached--process-tee-cmd)
                (lambda (&rest _input) "tee"))
              (detached-dtach-program "dtach")
              (detached-process-shell "bash")
              (terminal-log-process `(:id "1" :directory "/ssh:remote:/tmp/foo" :log-type "terminal"))
              (text-log-process `(:id "2" :directory "/ssh:remote:/tmp/foo" :log-type "text")))
    ;; Terminal process log
    (should (equal `("dtach" "-c" "/tmp/foo/1.socket" "-z" "-r" "none" "bash" "-c" "script")
              (detached--process-create-cmd terminal-log-process)))
    (should (string= "dtach -c /tmp/foo/1.socket -z -r none bash -c \"script\""
              (detached--process-create-cmd terminal-log-process :return-type 'string)))

    ;; Text process log
    (should (equal `("dtach" "-c" "/tmp/foo/2.socket" "-z" "-r" "none" "bash" "-c" "tee")
              (detached--process-create-cmd text-log-process)))
    (should (string= "dtach -c /tmp/foo/2.socket -z -r none bash -c \"tee\""
              (detached--process-create-cmd text-log-process :return-type 'string)))))

(provide 'detached-test)

;;; detached-test.el ends here
