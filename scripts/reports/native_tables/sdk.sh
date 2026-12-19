#!/bin/bash
# Run from the core repository with scworkbench and scwbStatistics installed.
set -eu
tmp=$(mktemp -d)
trap 'chmod -R u+w "$tmp" && rm -rf "$tmp"' EXIT
for WRITER in sql json; do
export WRITER
root="$tmp/$WRITER"
Rscript --vanilla -e '
  library(scworkbench)
  source("tests/test_source_table_admission_contract.R")
  options(scworkbench.native_tables=Sys.getenv("WRITER")=="sql")
  stopifnot(test_source_table_admission_public_consumer_contract(commandArgs(TRUE)[1]))
' "$root"
chmod -R a-w "$root/relocated.bundle"
Rscript --vanilla -e '
  library(scworkbench)
  source("tests/test_source_table_admission_contract.R")
  args <- commandArgs(TRUE)
  native <- Sys.getenv("WRITER")=="json"
  options(scworkbench.native_tables=native)
  stopifnot(test_source_table_admission_recipient_contract(args[1],args[2]),
    identical(getOption("scworkbench.native_tables"),native))
' "$root/relocated.bundle" "$root/recipient"
done
