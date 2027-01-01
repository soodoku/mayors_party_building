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

.PHONY: recount
recount:
	shasum -a 256 -c findings/f010_last_registrations/switchers.sha256
	shasum -a 256 -c reproduction/membership/cleaned.sha256
	Rscript reproduction/membership/cleaned.R

.PHONY: late
late:
	shasum -a 256 -c findings/f010_last_registrations/switchers.sha256
	shasum -a 256 -c findings/f020_late_registrations/inputs/*.sha256
	Rscript findings/f020_late_registrations/raw.R
