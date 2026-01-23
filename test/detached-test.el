;;; detached-test.el --- Tests for detached.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached)

;;;; Support

;;;; Support

(defmacro detached-test-with-temp-database (&rest body)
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

;;;;; Other

(ert-deftest detached-get-process-directory-test ()
  "Test function `detached--get-process-directory'."
  (let ((default-directory "/tmp")
         (detached-process-directory "/tmp/test/detached"))
    (detached--get-process-directory 'local))
  (let ((default-directory "/ssh:remote:/tmp/test/detached")
         (detached-process-directory "/tmp/test/detached2"))
    (should (string= (detached--get-process-directory 'local) "/tmp/test/detached2"))
    (should (string= (detached--get-process-directory 'remote) "/ssh:remote:/tmp/test/detached2"))))

(ert-deftest detached-get-process-working-directory-test ()
  "Test function `detached--get-process-working-directory'."
  (let ((default-directory "/tmp/test"))
    (should (string= (detached--get-process-working-directory 'local) "/tmp/test")))
  (let ((default-directory "/ssh:remote:/tmp/test")
         (detached-process-directory "/tmp/detached"))
    (should (string= (detached--get-process-working-directory 'remote) "/ssh:remote:/tmp/test"))
    (should (string= (detached--get-process-working-directory 'local) "/tmp/detached"))))

(ert-deftest detached-process-directory-test ()
  "Test function `detached-process-directory'."
  (let* ((process `(:directory "/tmp/foo")))
    (should (string= (detached-process-directory process) "/tmp/foo"))))

(ert-deftest detached-process-remote-p-test ()
  "Test function `detached-process-remote-p'."
  (let* ((process `(:directory "/tmp/foo"))
          (remote-process `(:directory "/ssh:remote:/tmp/foo")))
    (should (not (detached-process-remote-p process)))
    (should (detached-process-remote-p remote-process))))

(ert-deftest detached-process-id-test ()
  "Test function `detached-process-id'."
  (let* ((process `(:id 1)))
    (should (eq (detached-process-id process) 1))))

(ert-deftest detached-process-socket-test ()
  "Test function `detached-process-socket'."
  (detached-test-with-temp-database
    (let* ((process-id (detached-add-process :origin 'test :directory "/tmp/foo"))
            (remote-process-id (detached-add-process :origin 'test :directory "/ssh:remote:/tmp/foo")))
      (should (string= (detached-process-socket remote-process-id :relative-path t) "/tmp/foo/detached_process_2.socket"))
      (should (string= (detached-process-socket process-id :relative-path t) "/tmp/foo/detached_process_1.socket"))
      (should (string= (detached-process-socket process-id) "/tmp/foo/detached_process_1.socket"))
      (should (string= (detached-process-socket remote-process-id) "/ssh:remote:/tmp/foo/detached_process_2.socket")))))

(ert-deftest detached-process-log-test ()
  "Test function `detached-process-log'."
  (detached-test-with-temp-database
    (let* ((process-id (detached-add-process :origin 'test :directory "/tmp/foo"))
            (remote-process-id (detached-add-process :origin 'test :directory "/ssh:remote:/tmp/foo")))
      (should (string= (detached-process-log remote-process-id :relative-path t) "/tmp/foo/detached_process_2.detached"))
      (should (string= (detached-process-log process-id :relative-path t) "/tmp/foo/detached_process_1.detached"))
      (should (string= (detached-process-log process-id) "/tmp/foo/detached_process_1.detached"))
      (should (string= (detached-process-log remote-process-id) "/ssh:remote:/tmp/foo/detached_process_2.detached")))))

(ert-deftest detached-process-attach-cmd-test ()
  "Test function `detached--process-attach-cmd'."
  (detached-test-with-temp-database
    (let* ((detached-dtach-program "dtach")
            (process-id
              (detached-add-process :origin 'test
                :directory "/tmp/foo"
                :dtach-type 'command))
            (remote-process-id
              (detached-add-process :origin 'test
                :directory "/ssh:remote:/tmp/bar"
                :dtach-type 'session)))
      (should (equal (detached--process-attach-cmd process-id)
                `("dtach" "-a" "/tmp/foo/detached_process_1.socket")))
      (should (equal (detached--process-attach-cmd remote-process-id)
                `("dtach" "-a" "/tmp/bar/detached_process_2.socket"))))))

(ert-deftest detached-process-config-test ()
  "Test function `detached-process-config'."
  (let ((detached--process-config nil))
    (detached--set-process-config :origin 'test)
    (detached--set-process-config :log-type 'terminal)
    (should (equal (detached--get-process-config :origin) 'test))
    (should (equal (detached--get-process-config :log-type) 'terminal))))

(ert-deftest detached-process-script-cmd-test ()
  "Test function `detached--process-script-cmd'."
  (detached-test-with-temp-database
    (let* ((command-process-id
             (detached-add-process :origin 'test
               :directory "/ssh:remote:/tmp/bar"
               :dtach-type 'command))
            (_ (detached-add-input :command "foo"
                 :process-id command-process-id
                 :working-directory "/tmp"))
            (session-process-id
              (detached-add-process :origin 'test
                :directory "/ssh:remote:/tmp/bar"
                :dtach-type 'session))
            (_ (detached-add-input :command "bar"
                 :process-id session-process-id
                 :working-directory "/tmp")))
      (should (equal (detached--process-script-cmd command-process-id)
                "script --quiet --flush --return --log-out /tmp/bar/detached_process_1.detached --command \"foo\""))
      (should (equal (detached--process-script-cmd session-process-id)
                "script --quiet --flush --return --log-out /tmp/bar/detached_process_2.detached")))))

(ert-deftest detached-process-tee-cmd-test ()
  "Test function `detached--process-tee-cmd'."
  (detached-test-with-temp-database
    (let* ((detached-process-shell "bash")
            (command-process-id
              (detached-add-process :origin 'test
                :directory "/ssh:remote:/tmp/bar"
                :dtach-type 'command))
            (_ (detached-add-input :command "foo"
                 :process-id command-process-id
                 :working-directory "/tmp"))
            (session-process-id
              (detached-add-process :origin 'test
                :directory "/ssh:remote:/tmp/bar"
                :dtach-type 'session))
            (_ (detached-add-input :command "bar"
                 :process-id session-process-id
                 :working-directory "/tmp")))
      (should (equal (detached--process-tee-cmd command-process-id)
                "{ bash -c \"foo\"; } 2>&1 | tee /tmp/bar/detached_process_1.detached"))
      (should (equal (detached--process-tee-cmd session-process-id)
                "{ bar; } 2>&1 | tee /tmp/bar/detached_process_2.detached")))))

(ert-deftest detached-test-with-input ()
  "Test function `detached-with-input'."
  (detached-test-with-temp-database
    (let ((process-id (detached-add-process :origin 'test :directory "/tmp")))
      ;; Add succesful input
      (should (eq 1
                (detached-with-input process-id
                  (let ((success t))
                    success))))
      ;; Add input that fails and that is correctly removed
      (should (null
                (detached-with-input process-id
                  (error "some error"))))
      ;; Add succesful input
      (should (eq 2
                (detached-with-input process-id
                  (let ((success t))
                    success)))))))

(ert-deftest detached-process-create-cmd-test ()
  "Test function `detached--process-create-cmd'."
  (detached-test-with-temp-database
    (cl-letf* (
                ;; Mock functions
                ((symbol-function #'detached--process-script-cmd)
                  (lambda (&rest _input) "script"))
                ((symbol-function #'detached--process-tee-cmd)
                  (lambda (&rest _input) "tee"))
                (detached-dtach-program "dtach")
                (detached-process-shell "bash")
                ;; Create processes
                (terminal-log-process-id
                  (detached-add-process :origin 'test
                    :directory "/ssh:remote:/tmp/foo"
                    :log-type 'terminal))
                (text-log-process-id
                  (detached-add-process :origin 'test
                    :directory "/ssh:remote:/tmp/foo"
                    :log-type 'text )))

      ;; Terminal process log
      (should (equal '("dtach" "-c" "/tmp/foo/detached_process_1.socket" "-z" "-r" "none" "bash" "-c" "script")
                (detached--process-create-cmd terminal-log-process-id)))
      (should (string= "dtach -c /tmp/foo/detached_process_1.socket -z -r none bash -c \"script\""
                (detached--process-create-cmd terminal-log-process-id :return-type 'string)))

      ;; Text process log
      (should (equal '("dtach" "-c" "/tmp/foo/detached_process_2.socket" "-z" "-r" "none" "bash" "-c" "tee")
                (detached--process-create-cmd text-log-process-id)))
      (should (string= "dtach -c /tmp/foo/detached_process_2.socket -z -r none bash -c \"tee\""
                (detached--process-create-cmd text-log-process-id :return-type 'string))))))


;;;; Parsing

(defun detached-test-resource (filename)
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

(ert-deftest detached-test-shell-parsing ()
  "Verify that parsing the fences works."
  (let* ((log (detached-test-resource "shell_output.log"))
          (output
            (with-temp-buffer
              (insert-file-contents-literally log)
              (buffer-string))))

    ;; Outputs only
    (should (= 4 (seq-length (detached-shell-start-fence-parser output))))
    (should (= 3 (seq-length (detached-shell-end-fence-parser output))))

    ;; With inputs (to search for specific UUIDs in the fences)
    (should (= 2 (seq-length (detached-shell-start-fence-parser output
                               '((:uuid "f8ec0fa8-3fbe-4fa4-8417-70eb69559b32:2")
                                  (:uuid "f8ec0fa8-3fbe-4fa4-8417-70eb69559b32:3"))))))

    (should (= 1 (seq-length (detached-shell-end-fence-parser output
                               '((:uuid "f8ec0fa8-3fbe-4fa4-8417-70eb69559b32:4")
                                  (:uuid "f8ec0fa8-3fbe-4fa4-8417-70eb69559b32:5"))))))))

(ert-deftest detached-test-shell-output-parsing ()
  "Verify that parsing the output of a specific input works."
  (let* ((log (detached-test-resource "shell_complete_input.log"))
          (output
            (with-temp-buffer
              (insert-file-contents-literally log)
              (buffer-string)))
          (result (detached-shell-extract-fenced-output output
                    '((:uuid "f8ec0fa8-3fbe-4fa4-8417-70eb69559b32:2" :id 10)))))
    (should (equal '((:input-id 10 :output "first command\n"))
              result))))

(ert-deftest detached-test-shell-filter-output ()
  "Verify that removing fences and echoes in output works."
  (let* ((log (detached-test-resource "shell_complete_input.log"))
          (output
            (with-temp-buffer
              (insert-file-contents-literally log)
              (buffer-string))))
    (should (string= "niklas@gnubook:~$ first command\n"
              (detached--shell-filter-fences output)))))

;;;;; ob-shell

(ert-deftest detached-test-ob-shell-parsing ()
  "Verify that parsing the fences works."
  (let* ((log (detached-test-resource "ob_shell_output.log"))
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

(provide 'detached-test)

;;; detached-test.el ends here
