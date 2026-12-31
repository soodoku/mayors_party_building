.PHONY: restore reproduce

restore:
	Rscript -e 'renv::restore(prompt = FALSE)'

reproduce:
	shasum -a 256 -c upstream/dataverse/inputs.sha256
	python3 reproduction/check.py
	Rscript reproduction/run.R
	Rscript reproduction/run.R --appendix

.PHONY: check
check: reproduce
	for f in findings/f*/*.sha256; do shasum -a 256 -c "$$f" || exit 1; done
	for f in findings/f*/run.sh; do sh "$$f" || exit 1; done
	git diff --exit-code -- findings reproduction/results
