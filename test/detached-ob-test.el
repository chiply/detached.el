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

(ert-deftest detached-ob-test-shell-parsing ()
  "Verify that parsing the fences works."
  (let* ((log (detached-ob-test-resource "ob_shell_output.log"))
          (output
            (with-temp-buffer
              (insert-file-contents-literally log)
              (buffer-string))))
    ;; All outputs
    (should (eq 2 (seq-length (detached-ob-shell-start-fence-parser output))))
    (should (eq 2 (seq-length (detached-ob-shell-end-fence-parser output))))

    ;; Filtered outputs
    (should (eq 1 (seq-length (detached-ob-shell-start-fence-parser output
                                '((:uuid "39351513-60eb-45aa-86c7-8f2960521bde:1"))))))
    (should (eq 1 (seq-length (detached-ob-shell-end-fence-parser output
                                '((:uuid "39351513-60eb-45aa-86c7-8f2960521bde:2"))))))))

(provide 'detached-ob-test)

;;; detached-ob-test.el ends here
