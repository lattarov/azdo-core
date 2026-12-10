.PHONY: test compile checkdoc

DEPS ?= doom
export DEPS

test:
	test/run.sh test

compile:
	test/run.sh compile

checkdoc:
	test/run.sh checkdoc
