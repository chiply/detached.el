;;; detached-org-test.el --- Tests for detached-org.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached-org)

;;;; Helper functions

(defun detached-org-test-resource (filename)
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

(defun detached-org-test--load-test-output ()
  "Load the test output file for testing filter functions."
  (with-temp-buffer
    (insert-file-contents (detached-org-test-resource "org_result_output.log"))
    (buffer-string)))

;;;; Tests

(ert-deftest detached-org-test-uuid ()
  "Test that `detached-org-uuid' creates the correct UUID."
  (cl-letf* ((uuid "abc123")
              (number 3))
    (should (equal (format "detached-process:%s:%s" uuid number)
              (detached-org-uuid `(:uuid "abc123:3"))))))

;;;; Filter Result Tests - Keep/Remove Mode (Priority 1)

(ert-deftest detached-org-test-filter-keep ()
  "Test filtering with :detached-keep parameter to keep matching lines."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-keep . "ERROR:")))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should have 3 ERROR lines
    (should (equal (length lines) 3))
    (should (string-match-p "ERROR: Something went wrong" (nth 0 lines)))
    (should (string-match-p "ERROR: Failed to connect" (nth 1 lines)))
    (should (string-match-p "ERROR: Network timeout" (nth 2 lines)))))

(ert-deftest detached-org-test-filter-keep-multiple-patterns ()
  "Test filtering with :detached-keep matching multiple patterns."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-keep . "\\(ERROR\\|WARNING\\):")))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should have 3 ERROR + 2 WARNING = 5 lines
    (should (equal (length lines) 5))
    (should (cl-every (lambda (line)
                        (or (string-match-p "ERROR:" line)
                          (string-match-p "WARNING:" line)))
              lines))))

(ert-deftest detached-org-test-filter-remove ()
  "Test filtering with :detached-remove parameter to remove matching lines."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-remove . "ERROR:")))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should have 25 - 3 = 22 lines (removed 3 ERROR lines)
    (should (equal (length lines) 22))
    (should (cl-notany (lambda (line) (string-match-p "ERROR:" line)) lines))))

(ert-deftest detached-org-test-filter-remove-multiple-patterns ()
  "Test filtering with :detached-remove removing multiple patterns."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-remove . "\\(ERROR\\|WARNING\\|DEBUG\\):")))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should have 25 - 3 ERROR - 2 WARNING - 1 DEBUG = 19 lines
    (should (equal (length lines) 19))
    (should (cl-notany (lambda (line)
                          (or (string-match-p "ERROR:" line)
                            (string-match-p "WARNING:" line)
                            (string-match-p "DEBUG:" line)))
              lines))))

(ert-deftest detached-org-test-filter-keep-precedence-over-remove ()
  "Test that :detached-keep takes precedence over :detached-remove."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-keep . "ERROR:")
                          (:detached-remove . "Line")))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should use :detached-keep only, ignoring :detached-remove
    (should (equal (length lines) 3))
    (should (cl-every (lambda (line) (string-match-p "ERROR:" line)) lines))))

(ert-deftest detached-org-test-filter-keep-no-matches ()
  "Test :detached-keep when no lines match the regexp."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-keep . "NONEXISTENT")))
          (result (detached-org--filter-result test-output header-args)))
    ;; Should return empty string
    (should (equal result ""))))

(ert-deftest detached-org-test-filter-remove-no-matches ()
  "Test :detached-remove when no lines match the regexp."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-remove . "NONEXISTENT")))
          (result (detached-org--filter-result test-output header-args))
          ;; When filtering is applied, trailing newlines are normalized
          (expected (string-trim-right test-output)))
    ;; Should return all lines (without trailing newline since we used split-string)
    (should (equal result expected))))

;;;; Filter Result Tests - Start/End Mode (Priority 2)

(ert-deftest detached-org-test-filter-start ()
  "Test filtering with :detached-start parameter."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-start . 10)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    (should (equal (length lines) 16))
    (should (string-match-p "Line 10:" (nth 0 lines)))
    (should (string-match-p "Line 25:" (nth 15 lines)))))

(ert-deftest detached-org-test-filter-end ()
  "Test filtering with :detached-end parameter."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-end . 10)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    (should (equal (length lines) 10))
    (should (string-match-p "Line 1:" (nth 0 lines)))
    (should (string-match-p "Line 10:" (nth 9 lines)))))

(ert-deftest detached-org-test-filter-start-and-end ()
  "Test filtering with both :detached-start and :detached-end parameters."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-start . 10)
                          (:detached-end . 15)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    (should (equal (length lines) 6))
    (should (string-match-p "Line 10:" (nth 0 lines)))
    (should (string-match-p "Line 15:" (nth 5 lines)))))

(ert-deftest detached-org-test-filter-start-beyond-end ()
  "Test filtering with start beyond end of output."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-start . 100)))
          (result (detached-org--filter-result test-output header-args)))
    ;; Should return empty string if start is beyond end
    (should (equal result ""))))

(ert-deftest detached-org-test-filter-end-beyond-total ()
  "Test filtering with end beyond total lines."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-start . 20)
                          (:detached-end . 100)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should return from line 20 to end (lines 20-25 = 6 lines)
    (should (equal (length lines) 6))
    (should (string-match-p "Line 20:" (nth 0 lines)))
    (should (string-match-p "Line 25:" (nth 5 lines)))))

;;;; Filter Result Tests - Tail/Head Mode (Priority 3)

(ert-deftest detached-org-test-filter-tail ()
  "Test filtering with :detached-tail parameter."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-tail . 5)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    (should (equal (length lines) 5))
    (should (string-match-p "DEBUG: Variable x = 42" (nth 0 lines)))
    (should (string-match-p "Line 25:" (nth 4 lines)))))

(ert-deftest detached-org-test-filter-head ()
  "Test filtering with :detached-head parameter."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-head . 5)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    (should (equal (length lines) 5))
    (should (string-match-p "Line 1:" (nth 0 lines)))
    (should (string-match-p "Line 5:" (nth 4 lines)))))

(ert-deftest detached-org-test-filter-head-and-tail ()
  "Test filtering with both :detached-head and :detached-tail parameters."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-head . 3)
                          (:detached-tail . 3)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should have 3 head lines + separator + 3 tail lines = 7 lines
    (should (equal (length lines) 7))
    (should (string-match-p "Line 1:" (nth 0 lines)))
    (should (string-match-p "Line 2:" (nth 1 lines)))
    (should (string-match-p "Line 3:" (nth 2 lines)))
    (should (string-match-p "\\.\\.\\." (nth 3 lines)))
    (should (string-match-p "ERROR: Network timeout" (nth 4 lines)))
    (should (string-match-p "Line 24:" (nth 5 lines)))
    (should (string-match-p "Line 25:" (nth 6 lines)))))

(ert-deftest detached-org-test-filter-head-and-tail-no-gap ()
  "Test filtering with head and tail that cover all lines (no gap)."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-head . 15)
                          (:detached-tail . 15)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should have all 25 lines without separator
    (should (equal (length lines) 25))
    (should-not (string-match-p "\\.\\.\\." result))
    (should (string-match-p "Line 1:" (nth 0 lines)))
    (should (string-match-p "Line 25:" (nth 24 lines)))))

(ert-deftest detached-org-test-filter-head-and-tail-small-gap ()
  "Test filtering with head and tail with small gap."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-head . 10)
                          (:detached-tail . 10)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should have 10 head lines + separator + 10 tail lines = 21 lines
    (should (equal (length lines) 21))
    (should (string-match-p "Line 1:" (nth 0 lines)))
    (should (string-match-p "Line 10:" (nth 9 lines)))
    (should (string-match-p "\\.\\.\\." (nth 10 lines)))
    (should (string-match-p "Line 16:" (nth 11 lines)))
    (should (string-match-p "Line 25:" (nth 20 lines)))))

(ert-deftest detached-org-test-filter-tail-single-line ()
  "Test filtering with tail parameter requesting single line."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-tail . 1)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    (should (equal (length lines) 1))
    (should (string-match-p "Line 25:" (nth 0 lines)))))

(ert-deftest detached-org-test-filter-head-single-line ()
  "Test filtering with head parameter requesting single line."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-head . 1)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    (should (equal (length lines) 1))
    (should (string-match-p "Line 1:" (nth 0 lines)))))

(ert-deftest detached-org-test-filter-out-of-bounds-tail ()
  "Test filtering with tail parameter larger than total lines."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-tail . 100)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should return all lines
    (should (equal (length lines) 25))
    (should (string-match-p "Line 1:" (nth 0 lines)))
    (should (string-match-p "Line 25:" (nth 24 lines)))))

(ert-deftest detached-org-test-filter-out-of-bounds-head ()
  "Test filtering with head parameter larger than total lines."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-head . 100)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should return all lines
    (should (equal (length lines) 25))
    (should (string-match-p "Line 1:" (nth 0 lines)))
    (should (string-match-p "Line 25:" (nth 24 lines)))))

;;;; Filter Priority Tests

(ert-deftest detached-org-test-filter-priority-keep-over-start-end ()
  "Test that keep/remove mode takes priority over start/end mode."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-keep . "ERROR:")
                          (:detached-start . 1)
                          (:detached-end . 10)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should use keep mode only, ignoring start/end
    ;; There's only 1 ERROR in lines 1-10
    (should (equal (length lines) 3))
    (should (cl-every (lambda (line) (string-match-p "ERROR:" line)) lines))))

(ert-deftest detached-org-test-filter-priority-keep-over-tail-head ()
  "Test that keep/remove mode takes priority over tail/head mode."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-keep . "WARNING:")
                          (:detached-tail . 5)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should use keep mode only, ignoring tail
    (should (equal (length lines) 2))
    (should (cl-every (lambda (line) (string-match-p "WARNING:" line)) lines))))

(ert-deftest detached-org-test-filter-priority-start-end-over-tail-head ()
  "Test that start/end mode takes priority over tail/head mode."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '((:detached-start . 5)
                          (:detached-end . 15)
                          (:detached-tail . 3)))
          (result (detached-org--filter-result test-output header-args))
          (lines (split-string result "\n" t)))
    ;; Should use start/end mode only, ignoring tail
    (should (equal (length lines) 11))
    (should (string-match-p "Line 5:" (nth 0 lines)))
    (should (string-match-p "Line 15:" (nth 10 lines)))))

(ert-deftest detached-org-test-filter-no-params ()
  "Test filtering with no parameters returns full output."
  (let* ((test-output (detached-org-test--load-test-output))
          (header-args '())
          (result (detached-org--filter-result test-output header-args)))
    (should (equal result test-output))))

(provide 'detached-org-test)

;;; detached-org-test.el ends here
