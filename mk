#!/bin/sh
cabal build -v0 && cabal exec -v0 -- clash-morse $@
