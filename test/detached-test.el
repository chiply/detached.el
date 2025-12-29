;;; detached-test.el --- Tests for detached.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached)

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
  (let* ((process `(:id 1 :directory "/tmp/foo"))
          (remote-process `(:id 2 :directory "/ssh:remote:/tmp/foo")))
    (should (string= (detached-process-socket remote-process :relative-path t) "/tmp/foo/detached_process_2.socket"))
    (should (string= (detached-process-socket process :relative-path t) "/tmp/foo/detached_process_1.socket"))
    (should (string= (detached-process-socket process) "/tmp/foo/detached_process_1.socket"))
    (should (string= (detached-process-socket remote-process) "/ssh:remote:/tmp/foo/detached_process_2.socket"))))

(ert-deftest detached-process-log-test ()
  "Test function `detached-process-log'."
  (let* ((process `(:id 1 :directory "/tmp/foo"))
          (remote-process `(:id 2 :directory "/ssh:remote:/tmp/foo")))
    (should (string= (detached-process-log remote-process :relative-path t) "/tmp/foo/detached_process_2.detached"))
    (should (string= (detached-process-log process :relative-path t) "/tmp/foo/detached_process_1.detached"))
    (should (string= (detached-process-log process) "/tmp/foo/detached_process_1.detached"))
    (should (string= (detached-process-log remote-process) "/ssh:remote:/tmp/foo/detached_process_2.detached"))))

(ert-deftest detached-process-attach-cmd-test ()
  "Test function `detached--process-attach-cmd'."
  (let* ((detached-dtach-program "dtach")
          (process `(:id 1 :directory "/tmp/foo"))
          (remote-process `(:id 2 :directory "/ssh:remote:/tmp/bar")))
    (should (equal (detached--process-attach-cmd process)
              `("dtach" "-a" "/tmp/foo/detached_process_1.socket")))
    (should (equal (detached--process-attach-cmd remote-process)
              `("dtach" "-a" "/tmp/bar/detached_process_2.socket")))))

(ert-deftest detached-process-config-test ()
  "Test function `detached-process-config'."
  (let ((detached--process-config nil))
    (detached--set-process-config :origin 'test)
    (detached--set-process-config :log-type 'terminal)
    (should (equal (detached--get-process-config :origin) 'test))
    (should (equal (detached--get-process-config :log-type) 'terminal))))

(ert-deftest detached-process-script-cmd-test ()
  "Test function `detached--process-script-cmd'."
  (let* ((command-process `(:id 1 :directory "/ssh:remote:/tmp/bar" :command "foo" :dtach-type "command"))
          (session-process `(:id 2 :directory "/ssh:remote:/tmp/bar" :command "bar" :dtach-type "session")))
    (should (equal (detached--process-script-cmd command-process)
              "script --quiet --flush --return --log-out /tmp/bar/detached_process_1.detached --command \"foo\""))
    (should (equal (detached--process-script-cmd session-process)
              "script --quiet --flush --return --log-out /tmp/bar/detached_process_2.detached"))))

(ert-deftest detached-process-tee-cmd-test ()
  "Test function `detached--process-tee-cmd'."
  (let* ((detached-process-shell "bash")
          (command-process `(:id 1 :directory "/ssh:remote:/tmp/bar" :command "foo" :dtach-type "command"))
          (session-process `(:id 2 :directory "/ssh:remote:/tmp/bar" :command "bar" :dtach-type "session")))
    (should (equal (detached--process-tee-cmd command-process)
              "{ bash -c \"foo\"; } 2>&1 | tee /tmp/bar/detached_process_1.detached"))
    (should (equal (detached--process-tee-cmd session-process)
              "{ bar; } 2>&1 | tee /tmp/bar/detached_process_2.detached"))))

(ert-deftest detached-process-create-cmd-test ()
  "Test function `detached--process-create-cmd'."
  (cl-letf* (((symbol-function #'detached--process-script-cmd)
               (lambda (&rest _input) "script"))
              ((symbol-function #'detached--process-tee-cmd)
                (lambda (&rest _input) "tee"))
              (detached-dtach-program "dtach")
              (detached-process-shell "bash")
              (terminal-log-process `(:id 1 :directory "/ssh:remote:/tmp/foo" :log-type "terminal"))
              (text-log-process `(:id 2 :directory "/ssh:remote:/tmp/foo" :log-type "text")))
    ;; Terminal process log
    (should (equal `("dtach" "-c" "/tmp/foo/detached_process_1.socket" "-z" "-r" "none" "bash" "-c" "script")
              (detached--process-create-cmd terminal-log-process)))
    (should (string= "dtach -c /tmp/foo/detached_process_1.socket -z -r none bash -c \"script\""
              (detached--process-create-cmd terminal-log-process :return-type 'string)))

    ;; Text process log
    (should (equal `("dtach" "-c" "/tmp/foo/detached_process_2.socket" "-z" "-r" "none" "bash" "-c" "tee")
              (detached--process-create-cmd text-log-process)))
    (should (string= "dtach -c /tmp/foo/detached_process_2.socket -z -r none bash -c \"tee\""
              (detached--process-create-cmd text-log-process :return-type 'string)))))

(provide 'detached-test)

;;; detached-test.el ends here
