library(testthat)
library(datakit)

# Runs every tests/testthat/test-*.R file against the installed datakit,
# the way R CMD check runs the tests, and fails if any test fails.
test_check("datakit")
