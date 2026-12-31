#!/bin/sh
set -eu
shasum -a 256 -c findings/f001_term_alignment/date.sha256
Rscript findings/f001_term_alignment/check.R
Rscript findings/f001_term_alignment/dates.R
