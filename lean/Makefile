byte-compile:
	emacs --batch --eval="(add-to-list 'load-path \"$(PWD)\")" \
	      --load=detached.el \
	      --eval='(progn (setq byte-compile-error-on-warn t) (batch-byte-compile))' ./*.el

autoloads:
	emacs --batch --eval='(progn (setq make-backup-files nil) (make-directory-autoloads default-directory "detached-autoloads.el"))'

tests:
	emacs --batch --eval="(add-to-list 'load-path \"$(PWD)\")" \
	      --load=detached.el \
          --load=detached-db.el \
          --load=test/detached-test.el
          --load=test/detached-db-test.el
          --funcall=ert-run-tests-batch-and-exit

clean:
	rm -f *.elc
	rm -f detached-autoloads.el

all: byte-compile autoloads tests clean
