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


;; Fences

(ert-deftest detached-filter-test-basic-ls ()
  "Test basic ls output with start and end fences."
  (let ((detached--filter-state 'normal)
         (shell-prompt-pattern "^[^#$%>\n]*[#$%>] "))
    (let ((output "user@computer:/tmp$ ls
start_detached-process:c5128222-192c-4288-a5ee-f9dc3f5917c5:14
user@computer:/tmp$ babel-7v7dpw
file1
file2
user@computer:/tmp$ end_detached-process:c5128222-192c-4288-a5ee-f9dc3f5917c5:14
"))
      (should (string= (detached-filter-fences output)
                "user@computer:/tmp$ ls
babel-7v7dpw
file1
file2
")))))

(ert-deftest detached-filter-test-cd-no-output ()
  "Test cd command that produces no output."
  (let ((detached--filter-state 'normal)
         (shell-prompt-pattern "^[^#$%>\n]*[#$%>] "))
    (let ((output "user@computer:~$ cd /tmp
start_detached-process:c5128222-192c-4288-a5ee-f9dc3f5917c5:3
user@computer:~$ user@computer:/tmp$ end_detached-process:c5128222-192c-4288-a5ee-f9dc3f5917c5:3
"))
      (setq test (detached-filter-fences output))
      (should (string= (detached-filter-fences output)
                "user@computer:~$ cd /tmp
")))))

(ert-deftest detached-filter-test-chunked-start-fence ()
  "Test when start fence arrives in separate chunks."
  (let ((detached--filter-state 'normal)
         (shell-prompt-pattern "^[^#$%>\n]*[#$%>] "))
    ;; First chunk: command and start fence
    (let ((chunk1 "user@computer:/tmp$ ls
start_detached-process:c5128222-192c-4288-a5ee-f9dc3f5917c5:14
"))
      (should (string= (detached-filter-fences chunk1)
                "user@computer:/tmp$ ls
")))
    ;; Second chunk: prompt after start fence
    (let ((chunk2 "user@computer:/tmp$ "))
      (should (string= (detached-filter-fences chunk2) "")))
    ;; Third chunk: actual output
    (let ((chunk3 "file1
file2
"))
      (should (string= (detached-filter-fences chunk3)
                "file1
file2
")))
    ;; Fourth chunk: end fence
    (let ((chunk4 "user@computer:/tmp$ end_detached-process:c5128222-192c-4288-a5ee-f9dc3f5917c5:14
"))
      (should (string= (detached-filter-fences chunk4) "")))))

(ert-deftest detached-filter-test-chunked-end-fence ()
  "Test when end fence arrives in separate chunks."
  (let ((detached--filter-state 'normal)
         (shell-prompt-pattern "^[^#$%>\n]*[#$%>] "))
    ;; Setup: get to the right state
    (detached-filter-fences "start_detached-process:abc:1
user@computer:/tmp$ ")
    ;; Now we're in found-start-prompt state
    ;; Output arrives
    (let ((chunk1 "output line
"))
      (should (string= (detached-filter-fences chunk1)
                "output line
")))
    ;; End fence prompt arrives
    (let ((chunk2 "user@computer:/tmp$ "))
      (should (string= (detached-filter-fences chunk2) "")))
    ;; End fence itself arrives
    (let ((chunk3 "end_detached-process:abc:1
"))
      (should (string= (detached-filter-fences chunk3) "")))))

(ert-deftest detached-filter-test-prompt-with-content ()
  "Test prompt followed by content on same line (not just newline)."
  (let ((detached--filter-state 'normal)
         (shell-prompt-pattern "^[^#$%>\n]*[#$%>] "))
    (let ((output "start_detached-process:abc:1
user@computer:/tmp$ error: something failed
more output
user@computer:/tmp$ end_detached-process:abc:1
"))
      (should (string= (detached-filter-fences output)
                "error: something failed
more output
")))))

(ert-deftest detached-filter-test-multiple-commands ()
  "Test multiple commands with fences in sequence."
  (let ((detached--filter-state 'normal)
         (shell-prompt-pattern "^[^#$%>\n]*[#$%>] "))
    (let ((output "user@computer:/tmp$ ls
start_detached-process:abc:1
user@computer:/tmp$ file1
user@computer:/tmp$ end_detached-process:abc:1
user@computer:/tmp$ pwd
start_detached-process:abc:2
user@computer:/tmp$ /tmp
user@computer:/tmp$ end_detached-process:abc:2
"))
      (should (string= (detached-filter-fences output)
                "user@computer:/tmp$ ls
file1
user@computer:/tmp$ pwd
/tmp
")))))

(ert-deftest detached-filter-test-no-fences ()
  "Test output with no fences passes through unchanged."
  (let ((detached--filter-state 'normal)
         (shell-prompt-pattern "^[^#$%>\n]*[#$%>] "))
    (let ((output "user@computer:/tmp$ ls
file1
file2
user@computer:/tmp$ "))
      (should (string= (detached-filter-fences output) output)))))

(provide 'detached-test)

;;; detached-test.el ends here
