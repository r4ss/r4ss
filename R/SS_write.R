#' Write all Stock Synthesis input files for a model
#'
#' Writes all the input files for a Stock Synthesis model using the list
#' created by [SS_read()]
#' (presumably after modification of one or more elements)
#' using the `SS_write*()` functions for the four to
#' six model input files.
#'
#' @param inputlist list created by [SS_read()]
#' @param dir Directory in which to write the files. An empty string (the
#'   default) uses the current working directory.
#' @inheritParams r4ss_params
#' @details Required inputs and destination conflicts are checked before
#'   writing. Input files are staged before copying them to the destination.
#'
#' @author Ian G. Taylor
#'
#' @export
#' @seealso [SS_read()] creates the list that is used by this function.
#' @family read/write functions
#'
#' @examples
#' \dontrun{
#' # read inputlist to modify the data file
#' inputlist <- SS_read(
#'   dir = system.file("extdata", "simple_small", package = "r4ss")
#' )
#'
#' # modify the data file (remove age comps from the first observed year)
#' first_year <- min(inputlist[["dat"]][["agecomp"]][["year"]])
#' inputlist[["dat"]][["agecomp"]] <- inputlist[["dat"]][["agecomp"]] |>
#'   dplyr::filter(year > first_year)
#'
#' # write the files to a new folder without changing the bundled example
#' SS_write(
#'   inputlist = inputlist,
#'   dir = tempfile("modified-inputs-")
#' )
#' }
SS_write <- function(inputlist, dir = "", overwrite = FALSE, verbose = FALSE) {
  required <- check_inputlist(inputlist)
  if (identical(dir, "")) {
    dir <- getwd()
  }

  filenames <- list(
    start = "starter.ss",
    dat = inputlist[["start"]][["datfile"]],
    ctl = inputlist[["start"]][["ctlfile"]],
    fore = "forecast.ss"
  )
  if ("wtatage" %in% required) {
    filenames[["wtatage"]] <- "wtatage.ss"
  }
  if (!is.null(inputlist[["par"]])) {
    parfile <- inputlist[["par"]][["parfile"]]
    filenames[["par"]] <- if (is.null(parfile)) "ss3.par" else parfile
  }
  invalid <- !vapply(
    filenames,
    function(x) {
      is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
    },
    logical(1)
  )
  if (any(invalid)) {
    cli::cli_abort(
      "Missing or invalid filename for {.val {names(filenames)[invalid]}}."
    )
  }
  filenames <- unlist(filenames)
  # Stage using fixed names, independent of any paths in starter.ss.
  targets <- file.path(dir, filenames)
  target_ids <- file.path(
    normalizePath(dirname(targets), mustWork = FALSE),
    basename(targets)
  )
  if (.Platform[["OS.type"]] == "windows") {
    target_ids <- tolower(target_ids)
  }
  if (anyDuplicated(target_ids)) {
    cli::cli_abort("Model input filenames must resolve to distinct files.")
  }
  if (any(dir.exists(targets))) {
    cli::cli_abort(
      "Input destination is a directory: {.path {targets[dir.exists(targets)]}}."
    )
  }
  if (!overwrite && any(file.exists(targets))) {
    cli::cli_abort(
      "File exists; set overwrite = TRUE to replace: {.path {targets[file.exists(targets)]}}."
    )
  }

  stage <- tempfile("r4ss-inputs-")
  if (!dir.create(stage)) {
    cli::cli_abort("Could not create a directory to stage model inputs.")
  }
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  staged <- file.path(stage, names(filenames))
  names(staged) <- names(filenames)

  r4ss::SS_writestarter(
    inputlist[["start"]],
    dir = stage,
    file = "start",
    verbose = verbose
  )
  r4ss::SS_writedat(
    inputlist[["dat"]],
    outfile = staged[["dat"]],
    verbose = verbose
  )
  r4ss::SS_writectl(
    inputlist[["ctl"]],
    outfile = staged[["ctl"]],
    verbose = verbose
  )
  r4ss::SS_writeforecast(
    inputlist[["fore"]],
    dir = stage,
    file = "fore",
    verbose = verbose
  )
  if ("wtatage" %in% required) {
    r4ss::SS_writewtatage(
      inputlist[["wtatage"]],
      dir = stage,
      file = "wtatage",
      verbose = verbose
    )
  }
  if ("par" %in% names(filenames)) {
    write_par <- if (inputlist[["ctl"]][["ReadVersion"]] == "3.24") {
      r4ss::SS_writepar_3.24
    } else {
      r4ss::SS_writepar_3.30
    }
    write_par(
      inputlist[["par"]],
      staged[["par"]],
      overwrite = FALSE,
      verbose = verbose
    )
  }

  if (!dir.exists(dir) && !dir.create(dir, recursive = TRUE)) {
    cli::cli_abort("Could not create the model input directory: {.path {dir}}.")
  }
  parents <- unique(dirname(targets))
  missing_parents <- parents[!dir.exists(parents)]
  if (length(missing_parents)) {
    cli::cli_abort(
      "Destination parent directory is missing: {.path {missing_parents}}."
    )
  }
  for (i in seq_along(targets)) {
    if (!file.copy(staged[[i]], targets[[i]], overwrite = overwrite)) {
      cli::cli_abort("Could not write model input: {.path {targets[[i]]}}.")
    }
  }

  if (verbose) {
    cli::cli_alert_success("Wrote all input files to {dir}")
  }
}
