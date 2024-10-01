;;; detached-db-test.el --- Tests for detached-db.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached-db)

;;;; Support

(defmacro detached-db-test--with-temp-database (&rest body)
  "Initialize a `detached' database and evaluate BODY."
  `(let* ((temp-directory (make-temp-file "detached-db-test" t))
		  (detached-db-file (expand-file-name "detached.db" temp-directory))
          (detached-db--connection nil))
	 (unwind-protect
		 (progn
		   (detached-db-init)
		   ,@body)
	   (delete-directory temp-directory t))))

(cl-defun detached-db-test--create-process (&key id type command directory working-directory status)
  "Create a process property list as the one returned from the database."
  `(:id ,id
        :origin "test"
        :command ,(or command "ls")
        :type ,(or type "command")
        :log-type "terminal"
        :dtach-type "command"
        :directory ,(or directory "/tmp/detached")
        :working-directory ,(or working-directory "~/")
        :status ,(or status "running")))

(defun detached-db-test--add-process (process)
  "Add PROCESS to the database."
  (detached-db-add-process :id (plist-get process :id)
                           :origin (plist-get process :origin)
                           :command (plist-get process :command)
                           :type (plist-get process :type)
                           :log-type (plist-get process :log-type)
                           :dtach-type (plist-get process :dtach-type)
                           :directory (plist-get process :directory)
                           :working-directory (plist-get process :working-directory)
                           :status (plist-get process :status)))

;;;; Tests

(ert-deftest detached-db-init-test ()
  "Test `detached-db-init'."
  (detached-db-test--with-temp-database
   (should (sqlitep detached-db--connection))))

(ert-deftest detached-db-add-process-test ()
  "Test `detached-db-add-process'."
  (detached-db-test--with-temp-database
   (let ((process1 (detached-db-test--create-process :id "foo_0" :type "command" :command "ls"))
         (process2 (detached-db-test--create-process :id "bar_0" :type "session" :command "bash")))
     ;; Add proccesses
     (detached-db-test--add-process process1)
     (detached-db-test--add-process process2)
     ;; Get processes
     (should (equal (detached-db-get-process :id "foo_0") process1))
     (should (equal (detached-db-get-process :id "bar_0") process2)))))

(ert-deftest detached-db-get-processes-test ()
  "Test `detached-db-get-processes'."
  (detached-db-test--with-temp-database
   (let ((process1 (detached-db-test--create-process :id "foo_0" :type "command" :command "ls"))
         (process2 (detached-db-test--create-process :id "bar_0" :type "session" :command "bash")))
     ;; Add proccesses
     (detached-db-test--add-process process1)
     (detached-db-test--add-process process2)
     ;; Get processes
     (should (equal (detached-db-get-processes) `(,process1 ,process2))))))

(ert-deftest detached-db-delete-process-test ()
  "Test `detached-db-delete-process'."
  (detached-db-test--with-temp-database
   (let ((process1 (detached-db-test--create-process :id "foo_0" :type "command" :command "ls"))
         (process2 (detached-db-test--create-process :id "bar_0" :type "session" :command "bash")))
     ;; Add proccesses
     (detached-db-test--add-process process1)
     (detached-db-test--add-process process2)
     ;; Delete process
     (detached-db-delete-process :id "foo_0")
     ;; Get processes
     (should (equal (detached-db-get-processes) `(,process2))))))

(ert-deftest detached-db-update-process-value-test ()
  "Test `detached-db-update-process-value'."
  (detached-db-test--with-temp-database
   (let ((process (detached-db-test--create-process :id "foo_0" :type "command" :command "ls"))
         (updated-process (detached-db-test--create-process :id "foo_0" :type "session" :command "ls")))
     ;; Add proccess
     (detached-db-test--add-process process)
     ;; Update process
     (detached-db-update-process-value :id "foo_0" :key "type" :value "session")
     ;; Get processes
     (should (equal (detached-db-get-processes) `(,updated-process))))))

(provide 'detached-db-test)

;;; detached-db-test.el ends here
