(use-modules (gnu packages emacs)
             (gnu packages)
             (guix packages)                  ; Importing the package module
  (guix build-system emacs)
  ((guix licenses) #:prefix license:)
  (gnu packages emacs-build)
  (gnu packages screen)
  (gnu packages linux)
  (guix gexp)
  (guix git)
  (guix git-download)
  (gnu packages base))

(define-public emacs-detached-devel
  (package
    (name "emacs-detached-devel")
    (version "1.0.0")
    (source (local-file "." "emacs-detached-checkout"
                        #:recursive? #t
                        #:select? (git-predicate ".")))
    (arguments
     (list
      #:emacs emacs
      #:phases
       #~(modify-phases %standard-phases
          (add-after 'unpack 'configure
            (lambda* (#:key inputs #:allow-other-keys)
              (emacs-substitute-variables "detached.el"
                ("detached-dtach-program"
                 (search-input-file inputs "/bin/dtach"))
                ("detached-process-shell"
                 (search-input-file inputs "/bin/bash"))
                ("detached-uuidgen-program"
                 (search-input-file inputs "/bin/uuidgen"))))))))
    (build-system emacs-build-system)
    (native-inputs (list emacs-ert-runner))
    (inputs (list dtach util-linux))
    (home-page "https://git.sr.ht/~niklaseklund/detached.el")
    (synopsis "Launch and manage detached processes from Emacs")
    (description
     "The Detached package allows users to run processes detached from Emacs.
It provides integration with multiple built-in modes, as well as providing an
interface to attach and interact with the processes.")
    (license license:gpl3+)))

emacs-detached-devel
