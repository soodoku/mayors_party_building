#!/bin/sh
set -eu
shasum -a 256 -c findings/f010_last_registrations/switchers.sha256
Rscript findings/f010_last_registrations/check.R
