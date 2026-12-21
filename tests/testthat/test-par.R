context("Test read and write par functions")
# read/write in a temporary dir so that the state is not disrupted if tests
# exit early.
tmp_path <- file.path(tempdir(check = TRUE), "test-par")
dir.create(tmp_path, showWarnings = FALSE)
example_path <- system.file("extdata", package = "r4ss")
file.copy(example_path, tmp_path, recursive = TRUE)
# clean up
on.exit(unlink(tmp_path, recursive = TRUE))

# paths to the model files
sim_small <- file.path(tmp_path, "extdata", "simple_small")

test_that("SS_readpars functions work ", {
  par_3.30 <- SS_readpar_3.30(
    parfile = file.path(sim_small, list.files(sim_small, pattern = ".par$")),
    datsource = file.path(sim_small, "data.ss"),
    ctlsource = file.path(sim_small, "control.ss"),
    verbose = FALSE
  )
  SS_writepar_3.30(
    par_3.30,
    file.path(sim_small, "ss_test.par"),
    verbose = FALSE
  )
  expect_true(file.exists(file.path(sim_small, "ss_test.par")))
  par_3.30_read_2 <- SS_readpar_3.30(
    parfile = file.path(
      sim_small,
      "ss_test.par"
    ),
    datsource = file.path(sim_small, "data.ss"),
    ctlsource = file.path(sim_small, "control.ss"),
    verbose = FALSE
  )
  expect_equal(par_3.30, par_3.30_read_2)
})

test_that("forecast implementation error years start after the model end year", {
  inputs <- SS_read(sim_small, verbose = FALSE)
  dat <- inputs[["dat"]]
  ctl <- inputs[["ctl"]]
  ctl[["MainRdevYrLast"]] <- dat[["endyr"]] - 2
  parfile <- tempfile(fileext = ".par")
  on.exit(unlink(parfile), add = TRUE)
  header <- readLines(file.path(sim_small, "ss3.par"), n = 3)
  writeLines(
    c(
      header,
      "# Fcast_recruitments:",
      "0.1 0.2",
      "# Fcast_impl_error:",
      "0.5 -0.75"
    ),
    parfile
  )
  result <- SS_readpar_3.30(
    parfile,
    datsource = dat,
    ctlsource = ctl,
    verbose = FALSE
  )
  expect_equal(result[["Fcast_impl_error"]][, "year"], dat[["endyr"]] + 1:2)
  expect_equal(result[["Fcast_impl_error"]][, "impl_error"], c(0.5, -0.75))
  expect_equal(
    result[["recdev_forecast"]][, "year"],
    ctl[["MainRdevYrLast"]] + 1:2
  )
})

# clean up
unlink(tmp_path, recursive = TRUE)
