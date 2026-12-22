#!/usr/bin/env bash

rm -rf eln-cache elpa package-quickstart.el package-quickstart.elc
emacs -Q --script fix-elpa.el
