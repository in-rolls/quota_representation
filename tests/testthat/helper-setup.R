# Ensure relative paths ("data/...", "tabs/...") resolve from the repository root
# when invoked via testthat::test_dir("tests/testthat").
setwd(here::here())
