;;; detached-python-test.el --- Tests for detached-python.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached-python)

;;;; Helper functions

(defun detached-python-test-resource (filename)
  "Return the full path to a test resource FILENAME.
Try multiple locations in order:
1. Absolute path if FILENAME is absolute
2. Project root + test/resources/
3. Test file directory + resources/
4. Error if not found"
  (let* ((current-file (or load-file-name buffer-file-name))
          (project-root (when current-file
                          (locate-dominating-file current-file "detached.el")))
          (candidates (list
                        ;; 1. If filename is already absolute, try it directly
                        (when (file-name-absolute-p filename) filename)
                        ;; 2. Project root + test/resources/
                        (when project-root
                          (expand-file-name (concat "test/resources/" filename) 
                            project-root))
                        ;; 3. test + resources/
                        (expand-file-name (concat "test/resources/" filename))
                        ;; Fallback: resources/
                        (expand-file-name (concat "resources/" filename)))))
    (or (seq-find #'file-exists-p (delq nil candidates))
      (error "Test resource not found: %s. Tried: %s" 
        filename 
        (string-join (delq nil candidates) ", ")))))


;;;; Tests

(ert-deftest detached-python-test-shell-parsing ()
  "Verify that parsing the fences works."
  (let* ((log (detached-python-test-resource "python_output.log"))
          (output
            (with-temp-buffer
              (insert-file-contents-literally log)
              (buffer-string))))
    ;; All outputs
    (should (eq 4 (seq-length (detached-python-start-fence-parser output))))
    (should (eq 3 (seq-length (detached-python-end-fence-parser output))))

    ;; Filtered outputs
    (should (eq 2 (seq-length (detached-python-start-fence-parser output
                                '((:uuid "5d0c1ec1-18fe-4a4a-88bb-ab348b27eaab:22:73:1" :id 73)
                                   (:uuid "5d0c1ec1-18fe-4a4a-88bb-ab348b27eaab:22:76:4" :id 76))))))
    (should (eq 1 (seq-length (detached-python-end-fence-parser output
                                '((:uuid "5d0c1ec1-18fe-4a4a-88bb-ab348b27eaab:22:73:1" :id 73)
                                   (:uuid "5d0c1ec1-18fe-4a4a-88bb-ab348b27eaab:22:76:4" :id 76))))))))

(ert-deftest detached-test-python-output-parsing ()
  "Verify that parsing the output of a specific input works."
  (let* ((log (detached-python-test-resource "python_output.log"))
          (output
            (with-temp-buffer
              (insert-file-contents log)
              (buffer-string)))
          (result (detached-python-extract-fenced-output output
                    '((:uuid "5d0c1ec1-18fe-4a4a-88bb-ab348b27eaab:22:73:1" :id 73)))))
    (should (equal '((:input-id 73 :output "first command\n"))
              result))))

(ert-deftest detached-test-python-filter-output ()
  "Verify that removing fences and echoes in output works."
  (let* ((log (detached-test-resource "python_complete_input.log"))
          (output
            (with-temp-buffer
              (insert-file-contents-literally log)
              (buffer-string))))
    (should (string= "first command\n" (detached--python-filter-fences output)))))

(provide 'detached-python-test)

;;; detached-python-test.el ends here
