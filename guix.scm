(use-modules (gnu packages emacs)
             (gnu packages)
             (guix packages)                  ; Importing the package module
  (guix build-system emacs)
  ((guix licenses) #:prefix license:)
  (gnu packages emacs-build)
  (gnu packages screen)
  (guix git-download)
             (guix gexp)
  (gnu packages base))

(define-public emacs-detached-devel
  (package
    (name "emacs-detached-devel")
    (version "1.0.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://git.sr.ht/~niklaseklund/detached.el")
                    (commit "6d886e6a7cb7708cca4235a2aaa4682226849141")))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1v5k8iqnwnswrxaxklc1xnnd0ddj6cqni1mvs64ndhcvqd7cn83g"))))
    (arguments
     (list
      #:phases
       #~(modify-phases %standard-phases
          (add-before 'unpack 'change-to-lean-directory
            (lambda _
              (chdir "lean")))
          (add-after 'unpack 'configure
            (lambda* (#:key inputs #:allow-other-keys)
              (emacs-substitute-variables "detached.el"
                ("detached-dtach-program"
                 (search-input-file inputs "/bin/dtach"))
                ("detached-process-shell"
                 (search-input-file inputs "/bin/bash"))))))))
    (build-system emacs-build-system)
    (native-inputs (list emacs-ert-runner))
    (inputs (list dtach))
    (home-page "https://git.sr.ht/~niklaseklund/detached.el")
    (synopsis "Launch and manage detached processes from Emacs")
    (description
     "The Detached package allows users to run processes detached from Emacs.
It provides integration with multiple built-in modes, as well as providing an
interface to attach and interact with the processes.")
    (license license:gpl3+)))

emacs-detached-devel
