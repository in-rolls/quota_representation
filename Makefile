.PHONY: test paper check

test:
	Rscript --vanilla -e "testthat::test_dir('tests/testthat', stop_on_failure = TRUE)"

paper:
	cd ms && latexmk -xelatex -interaction=nonstopmode -halt-on-error main.tex

check: test paper
