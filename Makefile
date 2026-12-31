.PHONY: restore reproduce

restore:
	Rscript -e 'renv::restore(prompt = FALSE)'

reproduce:
	shasum -a 256 -c upstream/dataverse/inputs.sha256
	python3 reproduction/check.py
	Rscript reproduction/run.R
	Rscript reproduction/run.R --appendix
