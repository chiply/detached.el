;;; detached-org-test.el --- Tests for detached-org.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached-org)
(require 'detached-db-test)

;;;; Tests

(ert-deftest detached-org-test-uuid ()
  "Test that `detached-org-uuid' creates the correct UUID."
  (detached-db-test-with-temp-database
    (let* ((process-id (detached-db-add-process))
            (process-uuid (detached-process-uuid process-id))
            (input-id (detached-db-add-input `(:process-id ,process-id))))
      (should (equal (concat "detached-process:" process-uuid ":" (number-to-string input-id))
                (detached-org-uuid process-id input-id))))))

(provide 'detached-org-test)

;;; detached-org-test.el ends here
