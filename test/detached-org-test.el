;;; detached-org-test.el --- Tests for detached-org.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached-org)

;;;; Tests

(ert-deftest detached-org-test-uuid ()
  "Test that `detached-org-uuid' creates the correct UUID."
  (cl-letf* ((uuid "abc123")
              (number 3)
              ;; Mock accessor functions
              ((symbol-function #'detached-input-process-id)
                (lambda (_) nil))
              ((symbol-function #'detached-process-uuid)
                (lambda (_) uuid))
              ((symbol-function #'detached-input-number)
                (lambda (_) number)))
    (should (equal (format "detached-process:%s:%s" uuid number)
              (detached-org-uuid 1 1)))))

(provide 'detached-org-test)

;;; detached-org-test.el ends here
