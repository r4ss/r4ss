#' Read in a weight-at-age data file as a data frame
#'
#' @inheritParams r4ss_params
#' @export
#' @return Returns a data frame with a variable number of columns based on the
#' number of ages that are included in the file. Though, the first columns
#' will always be `year`, `seas`, `sex`, `bio_pattern`, `birthSeas`, and `fleet`.
#' The seventh column will be age zero.
#' The last or next to last column will be the maximum age included
#' in the weight-at-age data. For Stock Synthesis versions 3.30 and greater,
#' the last column will be a column of comments.
#'
#' `NULL` is returned for missing or empty files and for header-only output.
#' Files do not need a trailing newline. A URL may also be used for `file`.
#' @author Kelli F. Johnson, Ian G. Taylor
#'
SS_readwtatage <- function(file = "wtatage.ss", verbose = TRUE) {
  lines <- if (grepl("^https?://", file)) {
    tryCatch(
      readLines(file, warn = FALSE),
      error = function(err) {
        cli::cli_warn(
          "Could not read weight-at-age URL {.url {file}}.",
          parent = err
        )
        character()
      }
    )
  } else if (file.exists(file)) {
    readLines(file, warn = FALSE)
  } else {
    character()
  }
  if (!any(nzchar(trimws(sub("#.*$", "", lines))))) {
    if (verbose) {
      cli::cli_alert_warning(
        "Skipping weight-at-age file. File missing or empty: {file}"
      )
    }
    return(NULL)
  }

  # read full file
  wtatagelines <- read.table(
    text = lines,
    header = FALSE,
    comment.char = "#",
    blank.lines.skip = TRUE,
    stringsAsFactors = FALSE,
    strip.white = TRUE,
    fill = TRUE
  )

  # SS 3.24 has two header rows: observation count and maximum age.
  legacy_header_only <-
    nrow(wtatagelines) == 2 &&
    ncol(wtatagelines) == 1 &&
    is.numeric(wtatagelines[[1]]) &&
    all(
      is.finite(wtatagelines[[1]]) &
        wtatagelines[[1]] >= 0 &
        wtatagelines[[1]] == floor(wtatagelines[[1]])
    )
  if (nrow(wtatagelines) == 1 || legacy_header_only) {
    if (verbose) {
      cli::cli_alert_info("Weight-at-age file contains only a header: {file}")
    }
    return(NULL)
  }

  # check for NA is first 2 rows of 2nd column as indicator of version
  # prior to 3.30 where old models had additional number of lines input
  skip <- 1
  if (
    nrow(wtatagelines) >= 3 &&
      ncol(wtatagelines) >= 2 &&
      all(is.na(wtatagelines[1:2, 2])) &&
      !is.na(wtatagelines[3, 2])
  ) {
    # number of lines input is not actually used in this function
    # but included here just to clarify what that first row contains
    Nlines <- wtatagelines[1, 1]
    skip <- 2
  }
  # get max age on 1st line for 3.30, 2nd line for 3.24
  accuage <- wtatagelines[skip, 1]
  if (
    !is.numeric(accuage) ||
      !is.finite(accuage) ||
      accuage < 0 ||
      accuage != floor(accuage) ||
      !ncol(wtatagelines) %in% (accuage + c(7, 8))
  ) {
    cli::cli_abort(
      "Invalid maximum age or column count in weight-at-age file {.path {file}}."
    )
  }
  # remainder of table skipping first 1 or 2 lines
  wtatage <- wtatagelines[-(1:skip), ]
  # problems with header so simply manually replacing column names
  wtatage_names <- c(
    "year",
    "seas",
    "sex",
    "bio_pattern",
    "birthseas",
    "fleet",
    0:accuage
  )
  # new comment line in 3.30
  if (ncol(wtatage) == length(wtatage_names) + 1) {
    wtatage_names <- c(wtatage_names, "comment")
  }
  names(wtatage) <- wtatage_names
  # Remove terminator line
  wtatage <- wtatage[wtatage[["year"]] > -9998, ]
  return(wtatage)
}
