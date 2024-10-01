;;; detached-test.el --- Tests for detached.el -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;;;; Requirements

(require 'ert)
(require 'detached)

;;;; Support

;;;; Tests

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
  (let* ((process `(:id "1" :directory "/tmp/foo"))
         (remote-process `(:id "2" :directory "/ssh:remote:/tmp/foo")))
    (should (string= (detached-process-socket remote-process :relative-path t) "/tmp/foo/2.socket"))
    (should (string= (detached-process-socket process :relative-path t) "/tmp/foo/1.socket"))
    (should (string= (detached-process-socket process) "/tmp/foo/1.socket"))
    (should (string= (detached-process-socket remote-process) "/ssh:remote:/tmp/foo/2.socket"))))

(ert-deftest detached-process-log-test ()
  "Test function `detached-process-log'."
  (let* ((process `(:id "1" :directory "/tmp/foo"))
         (remote-process `(:id "2" :directory "/ssh:remote:/tmp/foo")))
    (should (string= (detached-process-log remote-process :relative-path t) "/tmp/foo/2.log"))
    (should (string= (detached-process-log process :relative-path t) "/tmp/foo/1.log"))
    (should (string= (detached-process-log process) "/tmp/foo/1.log"))
    (should (string= (detached-process-log remote-process) "/ssh:remote:/tmp/foo/2.log"))))

(ert-deftest detached-process-attach-cmd-test ()
  "Test function `detached-process-attach-cmd'."
  (let* ((detached-dtach-program "dtach")
         (process `(:id "1" :directory "/tmp/foo"))
         (remote-process `(:id "2" :directory "/ssh:remote:/tmp/bar")))
    (should (equal (detached-process-attach-cmd process)
                   `("dtach" "-a" "/tmp/foo/1.socket")))
    (should (equal (detached-process-attach-cmd remote-process)
                   `("dtach" "-a" "/tmp/bar/2.socket")))))

(ert-deftest detached-process-config-test ()
  "Test function `detached-process-config'."
  (let ((detached-process-config `(:origin test
                                           :log-type terminal)))
    (should (equal (detached-process-config :origin) 'test))
    (should (equal (detached-process-config :log-type) 'terminal))))

(ert-deftest detached-process-script-cmd-test ()
  "Test function `detached-process-script-cmd'."
  (let* ((command-process `(:id "1" :directory "/ssh:remote:/tmp/bar" :command "foo" :dtach-type command))
         (session-process `(:id "2" :directory "/ssh:remote:/tmp/bar" :command "bar" :dtach-type session)))
    (should (equal (detached-process-script-cmd command-process)
                   "script --quiet --flush --return --log-out /tmp/bar/1.log --command \"foo\""))
    (should (equal (detached-process-script-cmd session-process)
                   "script --quiet --flush --return --log-out /tmp/bar/2.log"))))

(ert-deftest detached-process-tee-cmd-test ()
  "Test function `detached-process-tee-cmd'."
  (let* ((detached-process-shell "bash")
         (command-process `(:id "1" :directory "/ssh:remote:/tmp/bar" :command "foo" :dtach-type command))
         (session-process `(:id "2" :directory "/ssh:remote:/tmp/bar" :command "bar" :dtach-type session)))
    (should (equal (detached-process-tee-cmd command-process)
                   "{ bash -c \"foo\"; } 2>&1 | tee /tmp/bar/1.log"))
    (should (equal (detached-process-tee-cmd session-process)
                   "{ bar; } 2>&1 | tee /tmp/bar/2.log"))))

(provide 'detached-test)

;;; detached-test.el ends here
