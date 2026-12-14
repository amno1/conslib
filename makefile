# Run the tests: make test LISP=/path/to/sbcl
LISP ?= sbcl

.PHONY: test
test:
	$(LISP) --script tests/test-quoting.lisp
	$(LISP) --script tests/test-common.cl
