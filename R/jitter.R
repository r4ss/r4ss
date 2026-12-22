#' Deprecated function to run jitters, renamed to jitter()
#'
#' @inheritParams r4ss_params
#' @description
#' `r lifecycle::badge("deprecated")`
#' SS_RunJitter() has been renamed as [jitter()]. See
#' https://github.com/r4ss/r4ss/issues/723 for more details.
#'
#' @author Ian G. Taylor
#' @export
#' @seealso [jitter()]
SS_RunJitter <-
  function(...) {
    lifecycle::deprecate_stop(
      when = "1.46.1",
      what = "SS_RunJitter()",
      with = "jitter()"
    )
  }

#' Iteratively run Stock Synthesis with jittered starting values
#'
#' Iteratively run a Stock Synthesis model with different jittered starting
#' parameter values based on the jitter fraction. Output files are renamed
#' in the format Report1.sso, Report2.sso, etc.
#'
#' @param dir Directory where model files are located.
#' @param mydir Deprecated. Use `dir` instead.
#' @param Intern Deprecated. Use `show_in_console` instead.
#' @param Njitter Number of jitters, or a vector of jitter iterations.
#'   If `length(Njitter) > 1` only the iterations specified will be run,
#'   else `1:Njitter` will be executed.
#' @param printlikes A logical value specifying if the likelihood values should
#'   be printed to the console.
#' @param jitter_fraction The value, typically 0.1, used to define a uniform
#'   distribution in cumulative normal space to generate new initial parameter values.
#'   The default of `NULL` forces the user to specify the jitter_fraction
#'   in the starter file, and this value must be greater than zero and
#'   will not be overwritten.
#' @param init_values_src Either zero or one, specifying if the initial values to
#'   jitter should be read from the control file or from the par file, respectively.
#'   The default is `NULL`, which will leave the starter file unchanged.
#' @inheritParams r4ss_params
#' @param ... Additional arguments passed to [r4ss::run()], such as
#' `show_in_console`.
#' @param skipfinished Reuse a non-empty report in a jitter work folder without
#'   rewriting its inputs or rerunning the model.
#'
#' @author James T. Thorson, Kelli F. Johnson, Ian G. Taylor,
#' Kathryn L. Doering, Kiva L. Oken, Elizabeth F. Perl
#'
#' @return A vector of likelihoods for each jitter iteration, with `NA` for
#'   failed runs. Failed work folders are retained for diagnosis.
#' @export
#' @import furrr
#' @importFrom purrr map imap walk pwalk
#' @family run functions
#' @details This function will loop through models using the default strategy set by the
#' `future` package in the current working environment. In general, this means models
#' will run sequentially. To run multiple models simultaneously using parallel
#' computing, see [future::plan()]
#'
#' Note that random number generation occurs outside of R directly in stock synthesis.
#' When running jitters in parallel (i.e. `future` strategy is not `sequential`), no formal
#' steps are taken to ensure independence of random numbers generated across
#' cores. However, when running in parallel, there is a pause of i seconds before the
#' ith jitter starts. The stock synthesis random number seed is based on the
#' system time down to the second, so this is intended to produce random numbers
#' from different seeds for each jitter. Random numbers may still not technically
#' be considered statistically independent. If jitter results are only used as a
#' general heuristic for model convergence, this mild lack of independence should
#' not matter much.
#'
#' When running models in parallel, the transfer of large files leads to expensive
#' overheads and parallel processing may not be faster. Covariance files are
#' especially expensive to transfer, so the option `extras = '-nohess'` is
#' recommended when using parallel processing.
#' @examples
#' \dontrun{
#' #### Run jitter from par file with arbitrary, but common, choice of 0.1
#' modeldir <- tail(dir(system.file("extdata", package = "r4ss"), full.names = TRUE), 1)
#' numjitter <- 25
#' jit.likes <- jitter(
#'   dir = modeldir, Njitter = numjitter,
#'   jitter_fraction = 0.1, init_values_src = 1
#' )
#'
#' #### Run same jitter in parallel
#' ncores <- parallelly::availableCores(omit = 1)
#' future::plan(future::multisession, workers = ncores)
#' jit.likes <- jitter(
#'   dir = modeldir, Njitter = numjitter,
#'   jitter_fraction = 0.1, init_values_src = 1
#' )
#' future::plan(future::sequential)
#'
#' #### Read in results using other r4ss functions
#' # (note that un-jittered model can be read using keyvec=0:numjitter)
#' profilemodels <- SSgetoutput(dirvec = modeldir, keyvec = 1:numjitter, getcovar = FALSE)
#' # summarize output
#' profilesummary <- SSsummarize(profilemodels)
#' # Likelihoods
#' profilesummary[["likelihoods"]][1, ]
#' # Parameters
#' profilesummary[["pars"]]
#' }
#'
jitter <- function(
  dir = getwd(),
  mydir = lifecycle::deprecated(),
  Intern = lifecycle::deprecated(),
  Njitter,
  printlikes = TRUE,
  jitter_fraction = NULL,
  init_values_src = NULL,
  exe = "ss3",
  verbose = FALSE,
  extras = NULL,
  ...,
  skipfinished = TRUE
) {
  # deprecated variable warnings -----
  # soft deprecated for now, but fully deprecate in the future.
  if (lifecycle::is_present(Intern)) {
    lifecycle::deprecate_warn(
      when = "1.45.1",
      what = "jitter(Intern)",
      with = "jitter(show_in_console)"
    )
  }
  if (lifecycle::is_present(mydir)) {
    lifecycle::deprecate_warn(
      when = "1.46.0",
      what = "jitter(mydir)",
      with = "jitter(dir)"
    )
    dir <- mydir
  }

  if (
    !is.numeric(Njitter) ||
      !length(Njitter) ||
      any(!is.finite(Njitter)) ||
      any(Njitter < 1 | Njitter != floor(Njitter)) ||
      anyDuplicated(Njitter)
  ) {
    cli::cli_abort("{.arg Njitter} must contain distinct positive integers.")
  }
  if (length(Njitter) == 1L) {
    Njitter <- seq_len(Njitter)
  }

  # check for executable and keep cleaned name of executable file
  exe <- check_exe(exe = exe, dir = dir, verbose = verbose)[["exe"]]

  if (verbose) {
    if (!file.exists(file.path(dir, "Report.sso"))) {
      cli::cli_alert_info(
        "Copy output files from a converged run into {dir} prior to running jitter to enable easier comparisons."
      )
    }
    cli::cli_alert_info("Checking starter file")
  }
  # read starter file to test for non-zero jitter value
  starter <- SS_readstarter(
    file = file.path(dir, "starter.ss"),
    verbose = verbose
  )
  starter[["parmtrace"]] <- ifelse(
    starter[["parmtrace"]] == 0,
    1,
    starter[["parmtrace"]]
  )
  if (starter[["jitter_fraction"]] == 0 & is.null(jitter_fraction)) {
    cli::cli_abort(
      "Change the jitter value in the starter file to be > 0 or change the 'jitter_fraction' argument to be > 0.",
      call = NULL
    )
  }
  if (!is.null(jitter_fraction)) {
    starter[["jitter_fraction"]] <- jitter_fraction
  }
  if (!is.null(init_values_src)) {
    starter[["init_values_src"]] <- init_values_src
  }
  r4ss::SS_writestarter(dir = dir, starter, overwrite = TRUE, verbose = FALSE)

  # Keep the unjittered run available as model 0.
  file_increment(path = dir, 0, verbose = verbose)

  results <- furrr::future_map(
    .x = Njitter,
    .f = iterate_jitter,
    printlikes = printlikes,
    exe = exe,
    verbose = verbose,
    init_values_src = starter[["init_values_src"]],
    dir = dir,
    extras = extras,
    skipfinished = skipfinished,
    ...
  )
  likesaved <- vapply(results, function(x) x[["like"]], numeric(1))

  for (j in which(is.finite(likesaved))) {
    i <- Njitter[j]
    folder <- file.path(dir, paste0("jitter", i))
    sources <- list.files(folder, pattern = jitter_output_pattern)
    dest <- numbered_ss_outputs(sources, i)
    if (
      !all(file.copy(
        file.path(folder, sources),
        file.path(dir, dest),
        overwrite = TRUE
      ))
    ) {
      cli::cli_abort("Could not save all outputs from {.path {folder}}.")
    }
    if (!results[[j]][["skipped"]]) {
      unlink(folder, recursive = TRUE)
    }
  }

  if (printlikes) {
    cli::cli_alert_info("Table of likelihood values:")
    print(table(likesaved))
  }
  return(invisible(likesaved))
}

jitter_output_pattern <- "^[CcPRw][a-zA-Z]+\\.sso$|summary\\.sso$|\\.par$"

#' Execute a single jittered model run
#'
#' @param i Index of the jitter iteration.
#' @param printlikes A logical value specifying if the likelihood values should
#'   be printed to the console.
#' @param dir Directory where model files are located.
#' @inheritParams r4ss_params
#' @param init_values_src Either zero or one, specifying if the initial values to
#'   jitter should be read from the control file or from the par file, respectively.
#'   Cannot be `NULL`. Defaults to zero (initial values read from control file).
#' @param ... Additional arguments passed to [r4ss::run()]
#' @param skipfinished Whether to reuse an existing report in the work folder.
#' @author James T. Thorson, Kelli F. Johnson, Ian G. Taylor,
#' Kathryn L. Doering, Kiva L. Oken
#'
#' @return A list with the negative log-likelihood and whether the model was skipped.
#' @importFrom methods is
#'
iterate_jitter <- function(
  i,
  printlikes = TRUE,
  exe = "ss3",
  verbose = FALSE,
  init_values_src = 0,
  dir = NULL,
  extras = NULL,
  ...,
  skipfinished = TRUE
) {
  jitter_dir <- file.path(dir, paste0("jitter", i))
  report_path <- file.path(jitter_dir, "Report.sso")
  skipped <- skipfinished &&
    isTRUE(file.info(report_path)[["size"]] > 0) &&
    !dir.exists(report_path)
  if (!skipped) {
    if (init_values_src == 1 && is.na(get_par_name(dir, verbose = FALSE))) {
      cli::cli_abort(
        "No parameter file was found in {.path {dir}} to initialize jitter {i}."
      )
    }
    if (
      !copy_SS_inputs(
        dir.old = dir,
        dir.new = jitter_dir,
        overwrite = TRUE,
        verbose = verbose,
        copy_exe = TRUE,
        copy_par = as.logical(init_values_src)
      )
    ) {
      cli::cli_abort(
        "Could not copy inputs for jitter {i} to {.path {jitter_dir}}."
      )
    }

    if (verbose) {
      cli::cli_alert_info("Starting run of jitter{i}")
    }

    # pause briefly when running in parallel to ensure seeds differ
    if (!is(future::plan(), "sequential")) {
      Sys.sleep(i)
    }
    suffix <- paste0(i, "\\.sso$")
    archived <- list.files(
      dir,
      pattern = paste0("[[:alpha:]]", suffix, "|\\.par_", suffix)
    )
    original <- sub(paste0("_?", suffix), "", archived)
    sso <- !endsWith(original, ".par")
    original[sso] <- paste0(original[sso], ".sso")
    archived <- archived[grepl(jitter_output_pattern, original)]
    outputs <- list.files(
      jitter_dir,
      pattern = jitter_output_pattern,
      full.names = TRUE
    )
    previous <- c(file.path(dir, archived), outputs[!endsWith(outputs, ".par")])
    if (
      !run_fresh_report(
        jitter_dir,
        exe = exe,
        verbose = verbose,
        extras = extras,
        ...,
        previous = previous
      )
    ) {
      return(list(like = NA_real_, skipped = FALSE))
    }
  }

  rep <- SS_read_summary(file.path(jitter_dir, "ss_summary.sso"))
  if (is.null(rep)) {
    report <- SS_output(
      dir = jitter_dir,
      forecast = FALSE,
      covar = FALSE,
      NoCompOK = TRUE,
      verbose = verbose,
      warn = verbose,
      hidewarn = !verbose,
      printstats = verbose
    )
    like <- report[["likelihoods_used"]][
      row.names(report[["likelihoods_used"]]) == "TOTAL",
      "values"
    ]
  } else {
    like <- rep[["likelihoods"]][
      row.names(rep[["likelihoods"]]) %in% c("TOTAL_LogL", "TOTAL"),
      1
    ]
  }
  if (length(like) != 1L || !is.finite(like)) {
    cli::cli_warn("Jitter {i} did not report a finite total likelihood.")
    like <- NA_real_
  }
  if (printlikes) {
    cli::cli_alert_info("Likelihood for jitter {i} = {like}")
  }
  list(like = like, skipped = skipped)
}
