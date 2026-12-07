#!/bin/bash
set -eu
cd "$(dirname "$0")"
codespell --builtin clear,rare,en-GB_to_en-US ./*.tex ../tabs/*.tex
latexmk -outdir=.build -xelatex -interaction=nonstopmode -halt-on-error main.tex
cp .build/main.pdf main.pdf
