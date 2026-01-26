;;; detached-monitor-test.el --- Tests for detached-monitor.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached-monitor)

;;;; Support

(defmacro detached-monitor-test-with-temp-database (&rest body)
  "Initialize a `detached' database and evaluate BODY."
  `(let* ((temp-directory (make-temp-file "detached-test" t))
		   (db-file (expand-file-name "detached.db" temp-directory))
           (detached-db--connection nil))
	 (unwind-protect
	   (progn
		 (detached-db-init db-file)
		 ,@body)
	   (delete-directory temp-directory t))))

;;;; Tests

(ert-deftest detached-monitor-test-get-running-process-directories ()
  "Test that getting the running process directories works."
  (detached-monitor-test-with-temp-database
    (let* ((process1-id (detached-db-add-process '(:origin "shell" :directory "/tmp")))
            (input1-id (detached-db-add-input `(:process-id ,process1-id :status "running")))
            (process2-id (detached-db-add-process '(:origin "shell" :directory "/home")))
            (input3-id (detached-db-add-input `(:process-id ,process2-id :status "terminated")))
            (process3-id (detached-db-add-process '(:origin "shell" :directory "/usr")))
            (input3-id (detached-db-add-input `(:process-id ,process3-id :status "running"))))
      (should (equal '("/tmp" "/usr") (detached-monitor--get-running-process-directories)))))

  (detached-monitor-test-with-temp-database
    (should (null (detached-monitor--get-running-process-directories)))))

(provide 'detached-monitor-test)

;;; detached-monitor-test.el ends here
