#' Check input argument `inputlist`
#'
#' Check the elements of the `inputlist` list used as an argument in
#' `SS_write()` function.
#'
#' @param inputlist List created by the `SS_read()` function with
#' elements "dat", "ctl", "start", "fore", and (optionally) "wtatage" and "par".
#' @author Kelli F. Johnson, Ian G. Taylor
#' @return Invisibly returns the names of the required elements, or errors if
#' any are missing.
#' @seealso [SS_write()]

check_inputlist <- function(inputlist) {
  # list of elements of inputlist
  elements <- c("dat", "ctl", "start", "fore")

  # check for non-empty list
  if (!is.list(inputlist) || !any(elements %in% names(inputlist))) {
    cli::cli_abort("input does not look like a list created by SS_read()")
  }
  # check for whether wtatage is required and if so, add it to the
  # vector of elements
  if (isTRUE(inputlist[["ctl"]][["EmpiricalWAA"]] != 0)) {
    elements <- c(elements, "wtatage")
  }
  # check for whether par is required and if so, add it to the
  # vector of elements
  if (isTRUE(inputlist[["start"]][["init_values_src"]] == 1)) {
    elements <- c(elements, "par")
  }

  missingnames <- elements[vapply(inputlist[elements], is.null, logical(1))]
  if (length(missingnames) > 0) {
    cli::cli_abort(
      "The following elements are missing from the input list: {paste(missingnames, collapse = ', ')}"
    )
  }
  invisible(elements)
}
