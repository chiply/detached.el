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

;;;; Tests

(ert-deftest detached-db-init-test ()
  "Test `detached-db-init'."
  (detached-db-test--with-temp-database
   (should (sqlitep detached-db--connection))))

(ert-deftest detached-db-add-process-test ()
  "Test `detached-db-add-process'."
  (detached-db-test--with-temp-database
   ;; Add proccesses
   (detached-db-add-process :id "foo_0" :type "command" :command "ls")
   (detached-db-add-process :id "bar_0" :type "session" :command "bash")
   ;; Get processes
   (should (equal (detached-db-get-process :id "foo_0") '(("foo_0" "command" "ls" "unknown"))))
   (should (equal (detached-db-get-process :id "bar_0") '(("bar_0" "session" "bash" "unknown"))))))

(ert-deftest detached-db-get-processes-test ()
  "Test `detached-db-get-processes'."
  (detached-db-test--with-temp-database
   ;; Add proccesses
   (detached-db-add-process :id "foo_0" :type "command" :command "ls")
   (detached-db-add-process :id "bar_0" :type "session" :command "bash")
   ;; Get processes
   (should (equal (detached-db-get-processes) '(("foo_0" "command" "ls" "unknown")
                                                ("bar_0" "session" "bash" "unknown"))))))

(ert-deftest detached-db-delete-process-test ()
  "Test `detached-db-delete-process'."
  (detached-db-test--with-temp-database
   ;; Add proccesses
   (detached-db-add-process :id "foo_0" :type "command" :command "ls")
   (detached-db-add-process :id "bar_0" :type "session" :command "bash")
   ;; Delete process
   (detached-db-delete-process :id "foo_0")
   ;; Get processes
   (should (equal (detached-db-get-processes) '(("bar_0" "session" "bash" "unknown"))))))

(ert-deftest detached-db-update-process-value-test ()
  "Test `detached-db-update-process-value'."
  (detached-db-test--with-temp-database
   ;; Add proccesses
   (detached-db-add-process :id "foo_0" :type "command" :command "ls")
   ;; Update process value
   (detached-db-update-process-value :id "foo_0" :key "type" :value "session")
   ;; Get processes
   (should (equal (detached-db-get-process :id "foo_0") '(("foo_0" "session" "ls" "unknown"))))))

(provide 'detached-db-test)

;;; detached-db-test.el ends here
