SHELL = /bin/bash

build:
	dune build
	cp -f _build/install/default/bin/rescript-editor-analysis analysis/rescript-editor-analysis.exe
	install -m 755 _build/install/default/bin/rescript-editor-analysis rescript-editor-analysis.exe
	install -m 755 _build/install/default/bin/rescript-tools rescript-tools.exe

test:
	make -C analysis test
	make -C tools/tests test

clean:
	dune clean
	make -C analysis clean
	make -C tools/tests clean

format:
	dune build @fmt --auto-promote
	npx prettier --write --experimental-cli .

checkformat:
	dune build @fmt
	npx prettier --check --experimental-cli .

.DEFAULT_GOAL := build

.PHONY: build clean test
