#' Run a Stock Synthesis model
#'
#' Checks for presence of a Stock Synthesis executable and then runs the
#' model with any additional arguments specified by `extras`.
#'
#' @param dir Directory containing the model input files.
#' @inheritParams r4ss_params
#' @param skipfinished Skip any folders that already contain a Report.sso file.
#' This can be helpful if the function is interrupted while running iteratively.
#' @param show_in_console Show output in the R console? If FALSE,
#' then the console output is saved to a file (specified by
#' `console_output_file`) at the end of the model run.
#' @param console_output_file File to store console output (if
#' show_in_console = FALSE).
#'
#' @return Returns one of four messages:
#' "ran model", "model run failed", "not a
#' directory", or "contained Report.sso".
#' A successful process exit does not guarantee that a report was written.
#'
#' @description The `run()` function checks for the executable via
#' [r4ss::check_exe()]. This involves first checking the
#' specified
#' directory `dir` for the specified SS3 executable name. If it is not
#' found in the specified
#' directory, then it checks the PATH. Linux systems may have an
#' existing executable utility `/usr/sbin/ss` in the path. If `exe =
#' "ss3"` and this file is found by [check_exe()], it will be ignored
#' based on the smaller file size relative to the SS3 executable. Linux
#' users who want to use the workflow of having SS3 in their PATH should
#' name the SS3 file something besides `ss`, such as `ss3` or
#' `ss_linux`.
#'
#' @author Ian G. Taylor, Kathryn L. Doering, Kelli F. Johnson
#' @export
#' @family run functions
#' @examples
#' \dontrun{
#' dir <- system.file("extdata", "simple_small", package = "r4ss")
#' r4ss::run(dir = dir)
#' }
#'
run <- function(
  dir = getwd(),
  exe = "ss3",
  extras = "",
  skipfinished = TRUE,
  show_in_console = FALSE,
  console_output_file = "console.output.txt",
  verbose = TRUE
) {
  # check to make sure the first input is in the correct format
  if (!is.character(dir) || length(dir) == 0L || anyNA(dir)) {
    cli::cli_abort("Input 'dir' should be a character string")
  }
  if (!is.logical(show_in_console)) {
    cli::cli_abort("Input 'show_in_console' should be TRUE or FALSE")
  }
  if (!show_in_console & !is.character(console_output_file)) {
    cli::cli_abort("Input 'console_output_file' should be a character string")
  }
  if (length(dir) > 1) {
    lifecycle::deprecate_stop(
      when = "1.46.2",
      what = "run(dir = 'must be a single directory')",
      details = "Please use the {purrr} package or other tools to apply run() to multiple directories"
    )
  }

  # dir validation
  # Give a WARNING if dir does not exist, and exit function
  if (!dir.exists(dir)) {
    cli::cli_warn("not a directory: {dir}")
    results <- "not a directory"

    return(results)
  }

  # Skip directory that have report results files (if enabled), and then exit function
  if (file.exists(file.path(dir, "Report.sso")) && skipfinished) {
    cli::cli_alert_warning(
      "Skipping {dir} because it contains a Report.sso file and skipfinished = TRUE"
    )
    results <- "contained Report.sso"

    return(results)
  }

  command <- check_exe(dir = dir, exe = exe, verbose = verbose)[["exe"]]
  wd_orig <- getwd()
  on.exit(setwd(wd_orig), add = TRUE)

  # run model
  setwd(dir) # change working directory
  # provide some messages
  if (verbose) {
    cli::cli_alert_info(
      "Changing working directory to {dir} and running model using the command: {command} {extras}"
    )
  }
  if (!show_in_console && verbose) {
    cli::cli_alert_info(
      "Input 'show_in_console' = FALSE, so writing console output to {console_output_file}"
    )
  }

  # call system2() to actually run the model
  console_output <- tryCatch(
    system2(
      command = command,
      args = extras,
      stdout = ifelse(show_in_console, "", TRUE),
      stderr = ""
    ),
    error = function(err) {
      if (grepl("'CreateProcess' failed to run", conditionMessage(err))) {
        cli::cli_abort(
          "There is a problem with the SS3 executable, perhaps due to mismatch with the operating system. Please make sure that you have the correct executable and it is named appropriately for your operating system",
          parent = err
        )
      } else {
        stop(err)
      }
    }
  )

  # write console output to file if not shown in console
  if (!show_in_console) {
    writeLines(
      c(
        "###",
        "console output",
        as.character(Sys.time()),
        "###",
        " ",
        console_output
      ),
      con = console_output_file
    )
    if (verbose) {
      cli::cli_alert_info("console output written to {console_output_file}")
    }
  }
  status <- if (is.character(console_output)) {
    attr(console_output, "status", exact = TRUE)
  } else {
    console_output
  }
  if (
    (!is.null(status) && status != 0L) ||
      any(grepl("Fatal Error", tail(console_output, 5)))
  ) {
    return("model run failed")
  }
  "ran model"
}

run_fresh_report <- function(dir, ..., previous = character()) {
  report <- file.path(dir, "Report.sso")
  previous <- unique(c(
    file.path(
      dir,
      c(
        "Report.sso",
        "CompReport.sso",
        "Forecast-report.sso",
        "covar.sso",
        "cor.sso",
        "warning.sso",
        "ss_summary.sso",
        "admodel.hes"
      )
    ),
    previous
  ))
  previous <- previous[file.exists(previous)]
  if (any(dir.exists(previous))) {
    cli::cli_abort("A directory occupies an SS3 output path in {.path {dir}}.")
  }
  backup <- tempfile("previous-ss3-output-", tmpdir = dir)
  completed <- FALSE
  launched <- FALSE
  on.exit(
    {
      if (completed) {
        unlink(backup, recursive = TRUE)
      } else {
        if (launched && file.exists(report) && !file.remove(report)) {
          cli::cli_warn(
            "Could not remove the incomplete report {.path {report}}."
          )
        }
        if (dir.exists(backup)) {
          cli::cli_alert_info(
            "Previous SS3 outputs were saved in {.path {backup}}."
          )
        }
      }
    },
    add = TRUE
  )
  if (length(previous)) {
    if (
      !dir.create(backup) ||
        !all(file.rename(previous, file.path(backup, basename(previous))))
    ) {
      cli::cli_abort(
        "Could not set aside previous SS3 outputs in {.path {dir}}."
      )
    }
  }

  launched <- TRUE
  status <- run(dir = dir, ..., skipfinished = FALSE)
  completed <- identical(status, "ran model") &&
    isTRUE(file.info(report)[["size"]] > 0) &&
    !dir.exists(report)
  if (!completed) {
    cli::cli_warn(
      "SS3 did not produce a usable new report in {.path {dir}} ({status})."
    )
  }
  completed
}
