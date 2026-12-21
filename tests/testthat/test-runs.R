### automated tests of r4ss package
context("r4ss functions that require executables to run")

# do runs in a temporary dir so that the state is not disrupted if tests
# exit early.
tmp_path <- file.path(tempdir(check = TRUE), "test-runs")
dir.create(tmp_path, showWarnings = FALSE)
example_path <- system.file("extdata", package = "r4ss")
file.copy(example_path, tmp_path, recursive = TRUE)
# runs_path avoids repeated use of "extdata" that would have to be added
# if using tmp_path directly
runs_path <- file.path(tmp_path, "extdata")
path_simple_small <- file.path(runs_path, "simple_small")
retro_years <- 0:-2 # defining here so available in multiple tests
# clean up
on.exit(unlink(tmp_path, recursive = TRUE))

test_that("run classifies the process exit status, not its stdout", {
  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  runner <- file.path(R.home("bin"), paste0("Rscript", .Platform[["exe.ext"]]))
  local_mocked_bindings(check_exe = function(...) list(exe = runner))
  args <- function(code) c("--vanilla", "-e", shQuote(code))
  expect_identical(
    r4ss::run(
      path,
      extras = args("cat('ordinary output\\n')"),
      verbose = FALSE
    ),
    "ran model"
  )
  expect_warning(
    result <- r4ss::run(
      path,
      extras = args("cat('Finished running model\\n'); quit(status = 7L)"),
      verbose = FALSE
    ),
    "status 7"
  )
  expect_identical(result, "model run failed")
  expect_identical(
    r4ss::run(
      path,
      extras = args("quit(status = 7L)"),
      show_in_console = TRUE,
      verbose = FALSE
    ),
    "model run failed"
  )
  expect_warning(
    result <- r4ss::run(file.path(path, "missing")),
    "not a directory"
  )
  expect_identical(result, "not a directory")
})

test_that("retro leaves skipped inputs intact and rejects a failed rerun report", {
  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  files <- c("starter.ss", "data.ss", "control.ss", "forecast.ss")
  root <- system.file("extdata", "simple_small", package = "r4ss")
  file.copy(file.path(root, files), path)
  peel <- file.path(path, "retrospectives", "retro-1")
  dir.create(peel, recursive = TRUE)
  starter <- file.path(peel, "starter.ss")
  report <- file.path(peel, "Report.sso")
  covar <- file.path(peel, "covar.sso")
  writeLines("old starter", starter)
  writeLines("old report", report)
  writeLines("old covariance", covar)
  copy_inputs <- copy_SS_inputs
  local_mocked_bindings(
    check_exe = function(...) NULL,
    copy_SS_inputs = function(..., copy_exe) copy_inputs(..., copy_exe = FALSE),
    run = function(dir, ..., skipfinished) {
      stopifnot(
        !file.exists(file.path(dir, "Report.sso")),
        !file.exists(file.path(dir, "covar.sso")),
        !skipfinished
      )
      writeLines("partial report", file.path(dir, "Report.sso"))
      "model run failed"
    }
  )
  retro(path, years = -1, overwrite = FALSE, verbose = FALSE)
  expect_identical(readLines(starter), "old starter")
  expect_identical(readLines(report), "old report")
  expect_identical(readLines(covar), "old covariance")
  expect_warning(
    retro(path, years = -1, overwrite = TRUE, verbose = FALSE),
    "did not produce a usable report"
  )
  expect_false(file.exists(report))
})

###############################################################################

test_that("check_exe() fails or succeeds as expected", {
  # skip if no executable in model path
  skip_if(
    (!file.exists(file.path(path_simple_small, "ss3"))) &
      (!file.exists(file.path(path_simple_small, "ss3.exe"))),
    message = "skipping test that requires SS3 executable"
  )
  # error when no exe found
  expect_error(check_exe("bad_exe_name"))
  # returns path (along with exe name) when exe found
  check_exe_results <- check_exe(dir = path_simple_small)
  expect_equal(check_exe_results[["path"]], path_simple_small)
})

###############################################################################

test_that("retro() and populate_multiple_folders() both work", {
  # skip if no executable in model path
  skip_if(
    (!file.exists(file.path(path_simple_small, "ss3"))) &
      (!file.exists(file.path(path_simple_small, "ss3.exe"))),
    message = "skipping test that requires SS3 executable"
  )
  # ensure retro runs in parallel (more likely to cause errors)
  future::plan(
    future::multisession,
    workers = parallelly::availableCores(omit = 1)
  )
  retro(
    dir = path_simple_small,
    oldsubdir = "",
    newsubdir = "retrospectives",
    years = retro_years,
    show_in_console = FALSE
  )
  # shut down cluster
  future::plan(future::sequential)
  retro_subdirs <- file.path(
    path_simple_small,
    "retrospectives",
    paste0("retro", retro_years)
  )
  retro_ran <- lapply(
    retro_subdirs,
    function(d) file.exists(file.path(d, "Report.sso"))
  )
  expect_true(all(unlist(retro_ran) == TRUE))

  # read model output from the retrospectives
  retroModels <- SSgetoutput(
    dirvec = file.path(
      path_simple_small,
      "retrospectives",
      paste0("retro", retro_years)
    )
  )
  # summarize the model output
  retroSummary <- SSsummarize(retroModels)
  # set the fector of ending years
  endyrvec <- retroSummary$endyrs + retro_years
  SSplotComparisons(
    retroSummary,
    endyrvec = endyrvec,
    legendlabels = paste("Data", retro_years, "years")
  )
  # calculate Mohn's rho values
  # TODO: add better tests for mohns rho. Some values aren't calculated b/c they
  # are missing in the summaries for this model run.
  mohns_rho <- SSmohnsrho(retroSummary)
  expect_length(mohns_rho, 12)

  # Additional tests of populate_multiple_folders()
  #
  # These are unrelated to the retro() tests but test
  # options that require exe and/or model output to run
  # unlike the tests in test-populate_multiple_folders.R

  # test with exe.dir = TRUE and copy_par = TRUE option
  folders_copied <- populate_multiple_folders(
    outerdir.old = file.path(path_simple_small, "retrospectives"),
    outerdir.new = file.path(path_simple_small, "retrospectives_copy"),
    exe.dir = TRUE,
    copy_par = TRUE
  )
  # confirm files got reported as copied
  expect_true(all(folders_copied[["results.files"]]))
  # results.exe is NA when copied by copy_SS_inputs() instead of from a
  # central location
  expect_true(all(folders_copied[["results.exe"]]))
  # confirm number of subdirectories is correct
  expect_true(nrow(folders_copied) == length(retro_years))
  # check for .par file (either ss.par or ss3.par)
  expect_true(!is.na(get_par_name(path_simple_small)))

  # test exe.dir as a path and use_ss_new = TRUE
  folders_copied2 <- populate_multiple_folders(
    outerdir.old = file.path(path_simple_small, "retrospectives"),
    outerdir.new = file.path(path_simple_small, "retrospectives_copy2"),
    use_ss_new = TRUE,
    copy_par = FALSE,
    exe.dir = path_simple_small
  )
  expect_true(all(folders_copied2[["results.files"]]))
  expect_true(all(folders_copied2[["results.exe"]]))
})

###############################################################################

test_that("jitter isolates failed reruns and archives the requested iteration", {
  path <- tempfile("parameter-model-")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  files <- c("starter.ss", "data.ss", "control.ss", "forecast.ss")
  stopifnot(all(file.copy(file.path(path_simple_small, files), path)))
  failed <- file.path(path, "jitter2")
  dir.create(failed)
  writeLines("old report", file.path(failed, "Report.sso"))
  writeLines("old summary", file.path(failed, "ss_summary.sso"))
  writeLines("old numbered report", file.path(path, "Report2.sso"))
  writeLines("base report", file.path(path, "Report.sso"))
  copy_inputs <- copy_SS_inputs
  local_mocked_bindings(
    check_exe = function(...) list(exe = "unused"),
    copy_SS_inputs = function(..., copy_exe) copy_inputs(..., copy_exe = FALSE),
    run = function(dir, ..., skipfinished) {
      stopifnot(
        !skipfinished,
        !file.exists(file.path(dir, "Report.sso")),
        !file.exists(file.path(dir, "ss_summary.sso"))
      )
      if (basename(dir) == "jitter2") {
        writeLines("partial report", file.path(dir, "Report.sso"))
        return("model run failed")
      }
      stopifnot(all(file.copy(
        file.path(path_simple_small, c("Report.sso", "ss_summary.sso")),
        dir
      )))
      "ran model"
    }
  )
  expect_warning(
    likes <- jitter(
      path,
      Njitter = c(2, 5),
      jitter_fraction = 0.1,
      printlikes = FALSE,
      skipfinished = FALSE
    ),
    "did not produce a usable new report"
  )
  expect_true(is.na(likes[1]))
  expect_true(is.finite(likes[2]))
  expect_false(file.exists(file.path(path, "Report2.sso")))
  expect_identical(readLines(file.path(path, "Report0.sso")), "base report")
  expect_true(file.exists(file.path(path, "Report5.sso")))
  expect_false(file.exists(file.path(failed, "Report.sso")))
  backups <- list.dirs(failed, recursive = FALSE)
  expect_identical(
    readLines(file.path(backups, "Report2.sso")),
    "old numbered report"
  )

  resumed <- file.path(path, "jitter3")
  dir.create(resumed)
  stopifnot(all(file.copy(
    file.path(path_simple_small, c("Report.sso", "ss_summary.sso")),
    resumed
  )))
  result <- iterate_jitter(3, dir = path, printlikes = FALSE)
  expect_true(result[["skipped"]])
  expect_false(file.exists(file.path(resumed, "starter.ss")))
  expect_equal(result[["like"]], likes[2])
})

test_that("jitter runs on simple_small model", {
  # skip if no executable in model path
  skipexe <- (!file.exists(file.path(path_simple_small, "ss3"))) &
    (!file.exists(file.path(path_simple_small, "ss3.exe")))
  dir.jit <- file.path(path_simple_small, "jitter")
  expect_true(copy_SS_inputs(
    dir.old = path_simple_small,
    dir.new = dir.jit,
    create.dir = TRUE,
    overwrite = TRUE,
    copy_exe = !skipexe,
    copy_par = FALSE,
    verbose = FALSE
  ))
  # run jitters
  if (skipexe) {
    # error expected when no exe found
    expect_error(jitter(
      dir = dir.jit,
      Njitter = 2,
      jitter_fraction = 0.1,
      printlikes = FALSE,
      verbose = TRUE,
      exe = "ss3"
    ))
    # starter file shouldn't have changed if exe check failed
    starter <- SS_readstarter(file.path(dir.jit, "starter.ss"), verbose = FALSE)
    expect_equal(starter$jitter_fraction, 0)
  } else {
    run_results_jit_init <- run(dir = dir.jit)
    expect_true(all(unlist(run_results_jit_init == "ran model")))

    likesaved <- jitter(
      dir = dir.jit,
      Njitter = 2,
      jitter_fraction = 0.1,
      printlikes = TRUE,
      verbose = TRUE,
      show_in_console = FALSE,
      exe = "ss3"
    )

    # Test running in parallel
    ncores <- parallelly::availableCores(omit = 1)
    future::plan(future::multisession, workers = ncores)
    likesaved <- jitter(
      dir = dir.jit,
      Njitter = 2,
      jitter_fraction = 0.1,
      printlikes = TRUE,
      verbose = TRUE,
      show_in_console = FALSE,
      exe = "ss3",
      skipfinished = FALSE
    )
    future::plan(future::sequential)

    # confirm that likelihoods were returned by function
    expect_true(is.vector(likesaved) & length(likesaved) == 2)
    expect_equal(likesaved[1], likesaved[2])
    # confirm starter file change
    starter <- SS_readstarter(file.path(dir.jit, "starter.ss"), verbose = FALSE)
    expect_equal(starter$jitter_fraction, 0.1)

    # check jitter output
    jitter_output <- SSgetoutput(dir.jit, keyvec = c(1:2))
    jitter_summary <- SSsummarize(jitter_output)
    expect_equal(
      length(grep("replist", colnames(jitter_summary[["likelihoods"]][1, ]))),
      2
    )
    expect_equal(length(grep("replist", colnames(jitter_summary[["pars"]]))), 2)
  }
  expect_equal(starter$init_values_src, 0)
  unlink(dir.jit, recursive = TRUE)
})

###############################################################################

test_that("profile leaves skipped runs untouched and excludes failed reports", {
  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  files <- c("starter.ss", "data.ss", "control.ss", "forecast.ss")
  stopifnot(all(file.copy(file.path(path_simple_small, files), path)))
  starter <- SS_readstarter(file.path(path, "starter.ss"), verbose = FALSE)
  starter[["ctlfile"]] <- "control_modified.ss"
  SS_writestarter(starter, dir = path, overwrite = TRUE, verbose = FALSE)
  for (i in 1:3) {
    dir.create(file.path(path, paste0("profile", i)))
    writeLines(
      "old starter",
      file.path(path, paste0("profile", i), "starter.ss")
    )
  }
  writeLines("saved report", file.path(path, "Report3.sso"))
  writeLines("stale report", file.path(path, "profile1", "Report.sso"))
  copy_inputs <- copy_SS_inputs
  local_mocked_bindings(
    check_exe = function(...) list(path = "unused"),
    copy_SS_inputs = function(..., copy_exe) copy_inputs(..., copy_exe = FALSE),
    run = function(dir, ..., skipfinished) {
      report <- file.path(dir, "Report.sso")
      stopifnot(!file.exists(report), !skipfinished)
      if (basename(dir) == "profile1") {
        stopifnot(file.copy(file.path(path_simple_small, "Report.sso"), report))
        return("ran model")
      }
      writeLines("partial report", report)
      "model run failed"
    }
  )
  expect_warning(
    result <- profile(
      path,
      oldctlfile = "control.ss",
      string = "R0",
      profilevec = c(8.5, 9),
      verbose = FALSE
    ),
    "Profile run 2 did not produce a usable report"
  )
  expect_equal(result[["Value"]], c(8.5, 9))
  expect_true("TOTAL" %in% names(result))
  expect_true(is.na(result[["TOTAL"]][2]))
  expect_true(file.exists(file.path(path, "Report1.sso")))
  expect_false(file.exists(file.path(path, "profile2", "Report.sso")))
  expect_false(file.exists(file.path(path, "Report2.sso")))
  expect_error(
    profile(
      path,
      oldctlfile = "control.ss",
      string = "R0",
      profilevec = c(8.5, 9, 9.5),
      whichruns = 3,
      skipfinished = TRUE,
      verbose = FALSE
    ),
    "No usable new Report.sso"
  )
  expect_identical(readLines(file.path(path, "Report3.sso")), "saved report")
  expect_identical(
    readLines(file.path(path, "profile3", "starter.ss")),
    "old starter"
  )
})

test_that("profile functions run on simple_small model", {
  # skip if no executable in model path
  skip_if(
    (!file.exists(file.path(path_simple_small, "ss3"))) &
      (!file.exists(file.path(path_simple_small, "ss3.exe"))),
    message = "skipping test that requires SS3 executable"
  )
  dir.prof <- file.path(path_simple_small, "profile")
  copy_SS_inputs(
    dir.old = path_simple_small,
    dir.new = dir.prof,
    create.dir = TRUE,
    overwrite = TRUE,
    copy_exe = TRUE,
    copy_par = TRUE,
    verbose = TRUE
  )
  starter <- SS_readstarter(file.path(dir.prof, "starter.ss"))
  # Make use the par file as a starting point
  starter$ctlfile <- "control_modified.ss"
  # write modified starter file
  SS_writestarter(starter, dir = dir.prof, overwrite = TRUE)
  # ensure profile runs in parallel (more likely to cause errors)
  future::plan(
    future::multisession,
    workers = parallelly::availableCores(omit = 1)
  )
  # run profile
  prof.table <- profile(
    dir = dir.prof,
    oldctlfile = "control.ss",
    string = "R0",
    profilevec = c(8.5, 9)
  )
  # shut down cluster
  future::plan(future::sequential)
  # read model output
  prof.out <- SSgetoutput(dirvec = dir.prof, keyvec = 1:2)
  # summarize output
  summary.out <- SSsummarize(prof.out)
  # run plotting functions
  plotprofile.out <- SSplotProfile(summary.out)
  pinerplot.out <- PinerPlot(summary.out)

  # check that the minimum of the total likelihood is 0
  # (also serves to indicate that the function didn't crash and
  # there are no NA values in these columns)
  expect_equal(min(plotprofile.out$TOTAL), 0)
  expect_equal(min(pinerplot.out$ALL), 0)
})

###############################################################################

test_that("Run an SS3 model and read the hessian", {
  # skip if no executable in model path
  skip_if(
    (!file.exists(file.path(path_simple_small, "ss3"))) &
      (!file.exists(file.path(path_simple_small, "ss3.exe"))),
    message = "skipping test that requires SS3 executable"
  )
  copy_results <- copy_SS_inputs(
    dir.old = path_simple_small,
    dir.new = file.path(tmp_path, "test_mod_run"),
    copy_exe = TRUE
  )
  expect_true(copy_results)
  run_results <- run(dir = file.path(tmp_path, "test_mod_run"))
  expect_true(all(unlist(run_results == "ran model")))
  hes <- getADMBHessian(
    hesfile = file.path(tmp_path, "test_mod_run", "admodel.hes")
  )
  expect_length(hes, 4)
  expect_true(is.matrix(hes[["hes"]]))
})

###############################################################################

# clean up (should delete the temporary directory in which everything was run)
unlink(tmp_path, recursive = TRUE)
