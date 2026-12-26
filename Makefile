EMACS ?= emacs
EMACSFLAGS = -Q --batch -L .
SRCS = herd.el
OBJS = $(SRCS:.el=.elc)
TESTS = herd-test.el

.PHONY: all compile test check clean

all: compile test

compile:
	$(EMACS) $(EMACSFLAGS) --eval "(setq byte-compile-error-on-warn t)" -f batch-byte-compile $(SRCS)

test:
	$(EMACS) $(EMACSFLAGS) -l $(TESTS) -f ert-run-tests-batch-and-exit

check: test

clean:
	rm -f $(OBJS)
