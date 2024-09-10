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
          (detached-db--schema '("id INTEGER PRIMARY KEY"
                                 "type TEXT"
                                 "command TEXT")))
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
   (detached-db-add-process :id 1 :type "command" :command "ls")
   (detached-db-add-process :id 2 :type "session" :command "bash")
   ;; Get processes
   (should (equal (detached-db-get-process :id 1) '((1 "command" "ls"))))
   (should (equal (detached-db-get-process :id 2) '((2 "session" "bash"))))))

(ert-deftest detached-db-get-processes-test ()
  "Test `detached-db-get-processes'."
  (detached-db-test--with-temp-database
   ;; Add proccesses
   (detached-db-add-process :id 1 :type "command" :command "ls")
   (detached-db-add-process :id 2 :type "session" :command "bash")
   ;; Get processes
   (should (equal (detached-db-get-processes) '((1 "command" "ls")
                                                (2 "session" "bash"))))))

(ert-deftest detached-db-delete-process-test ()
  "Test `detached-db-delete-process'."
  (detached-db-test--with-temp-database
   ;; Add proccesses
   (detached-db-add-process :id 1 :type "command" :command "ls")
   (detached-db-add-process :id 2 :type "session" :command "bash")
   ;; Delete process
   (detached-db-delete-process :id 1)
   ;; Get processes
   (should (equal (detached-db-get-processes) '((2 "session" "bash"))))))

(provide 'detached-db-test)

;;; detached-db-test.el ends here
