context("Read output and make plots for all test-models")

# Use the installed test fixtures when present; otherwise fetch the baseline.
dir_exe <- system.file("extdata", "simple_small", package = "r4ss")
exe_file <- file.path(dir_exe, paste0("ss3", .Platform[["exe.ext"]]))
has_exe <- file.exists(exe_file)
models_path <- tempfile("ss3-test-models-")
if (has_exe) {
  dir.create(models_path, showWarnings = FALSE)
  packaged <- system.file("extdata", "models", package = "r4ss")
  copied <- if (nzchar(packaged)) {
    file.copy(packaged, models_path, recursive = TRUE)
  } else {
    download_models(dir = models_path, branch = "236171c9bc084a4e380731ca446fc9220f5c8a46")
  }
  if (!isTRUE(copied)) {
    stop("Could not stage the SS3 test models.")
  }
  mods <- list.dirs(file.path(models_path, "models"), full.names = FALSE, recursive = FALSE)
} else {
  mods <- "external fixtures"
}
on.exit(unlink(models_path, recursive = TRUE), add = TRUE)

# run models
for (i in seq_along(mods)) {
  test_that(
    glue::glue(
      "run SS_output() and SS_plots() on test model: {mods[i]}"
    ),
    {
      skip_if_not(
        has_exe,
        message = paste("skipping test: no exe called 'ss3' found in", dir_exe)
      )
      mod <- basename(mods[i])
      mod_path <- file.path(models_path, "models", mod)

      cli::cli_alert_info(
        "Now running without estimation: {mod}"
      )
      fresh <- run_fresh_report(
        mod_path,
        exe = exe_file,
        extras = "-stopph 0 -nohess"
      )

      expect_true(fresh)
      if (fresh) {
        output <- SS_output(
          mod_path,
          verbose = FALSE,
          printstats = FALSE
        )
        expect_true("inputs" %in% names(output))

        cli::cli_alert_info(
          "Running SS_plots() for model {mod}"
        )
        # make low-resolution plots to save time
        SS_plots(output, verbose = FALSE, res = 50)
        expect_true("data_plot2.png" %in% dir(file.path(mod_path, "plots")))

        cli::cli_alert_info(
          "Running table_all() for model {mod}"
        )
        table_all(output, verbose = TRUE)
        expect_true(
          "table_parcounts.rda" %in% dir(file.path(mod_path, "tables"))
        )
      }
    }
  ) # end testthat
} # end loop over models
