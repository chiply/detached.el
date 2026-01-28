;;; detached-ob-test.el --- Tests for detached-ob.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached-ob)

;;;; Helper functions

(defun detached-ob-test-resource (filename)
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

;;;;; ob-shell

(ert-deftest detached-ob-shell-test-shell-parsing ()
  "Verify that parsing the fences works."
  (let* ((log (detached-ob-test-resource "ob_shell_output.log"))
          (output
            (with-temp-buffer
              (insert-file-contents-literally log)
              (buffer-string))))
    ;; All outputs
    (should (eq 4 (seq-length (detached-ob-shell-start-fence-parser output))))
    (should (eq 3 (seq-length (detached-ob-shell-end-fence-parser output))))

    ;; Filtered outputs
    (should (eq 2 (seq-length
                    (detached-ob-shell-start-fence-parser output
                      '((:uuid "fa13d143-1919-496f-a244-a56c5e5bf4c7:24:85:1" :id 83)
                         (:uuid "fa13d143-1919-496f-a244-a56c5e5bf4c7:24:88:4" :id 88))))))
    (should (eq 1 (seq-length
                    (detached-ob-shell-end-fence-parser output
                      '((:uuid "fa13d143-1919-496f-a244-a56c5e5bf4c7:24:85:1" :id 83)
                         (:uuid "fa13d143-1919-496f-a244-a56c5e5bf4c7:24:88:4" :id 88))))))))

(ert-deftest detached-test-ob-shell-output-parsing ()
  "Verify that parsing the output of a specific input works."
  (let* ((log (detached-ob-test-resource "ob_shell_output.log"))
          (output
            (with-temp-buffer
              (insert-file-contents log)
              (buffer-string)))
          (result (detached-ob-shell-extract-fenced-output output
                    '((:uuid "fa13d143-1919-496f-a244-a56c5e5bf4c7:24:85:1" :id 85)))))
    (should result)))

(ert-deftest detached-test-ob-shell-incomplete-output ()
  "Verify that parsing the output for incomplete output works."
  (let* ((log (detached-ob-test-resource "ob_shell_incomplete_output.log"))
          (output
            (with-temp-buffer
              (insert-file-contents log)
              (buffer-string)))
          (results (detached-ob-shell-end-fence-parser output)))
    (detached-ob--handle-incomplete-results results
      #'detached-ob-shell-start-fence-parser
      #'detached-ob-shell-extract-fenced-output)
    (detached-ob-shell-end-fence-parser output)))

;;;;; ob-python

(ert-deftest detached-ob-python-test-shell-parsing ()
  "Verify that parsing the fences works."
  (let* ((log (detached-ob-test-resource "ob_python_output.log"))
          (output
            (with-temp-buffer
              (insert-file-contents-literally log)
              (buffer-string))))
    ;; All outputs
    (should (eq 4 (seq-length (detached-ob-python-start-fence-parser output))))
    (should (eq 3 (seq-length (detached-ob-python-end-fence-parser output))))

    ;; Filtered outputs
    (should (eq 2 (seq-length
                    (detached-ob-python-start-fence-parser output
                      '((:uuid "2a8cf23e-7b06-4e8f-80c7-b2c2aa710de6:25:90:1" :id 90)
                         (:uuid "2a8cf23e-7b06-4e8f-80c7-b2c2aa710de6:25:96:7" :id 96))))))
    (should (eq 1 (seq-length
                    (detached-ob-python-end-fence-parser output
                      '((:uuid "2a8cf23e-7b06-4e8f-80c7-b2c2aa710de6:25:90:1" :id 90)
                         (:uuid "2a8cf23e-7b06-4e8f-80c7-b2c2aa710de6:25:96:7" :id 96))))))))

(ert-deftest detached-test-ob-python-output-parsing ()
  "Verify that parsing the output of a specific input works."
  (let* ((log (detached-ob-test-resource "ob_python_output.log"))
          (output
            (with-temp-buffer
              (insert-file-contents log)
              (buffer-string)))
          (result (detached-ob-python-extract-fenced-output output
                    '((:uuid "2a8cf23e-7b06-4e8f-80c7-b2c2aa710de6:25:94:5" :id 94)))))
    (should (string= "third command\n" (plist-get (car result) :output)))))

(provide 'detached-ob-test)

;;; detached-ob-test.el ends here
