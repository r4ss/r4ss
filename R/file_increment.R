#' Rename key Stock Synthesis output files by adding integer value
#'
#' Rename files found with `pattern` by adding `i` to their
#' name before the extension.
#'
#' @details
#' The `.par` file, which is the only file extension searched for
#' with the default entry that does not end in `.sso`, is
#' modified differently.`_i.sso` is added to the file name.
#' @param path Directory where model files are located.
#' @param i An integer value to append to the file name before the
#' `.sso` extension.
#' @inheritParams r4ss_params
#' @param pattern A character value specifying the file names to search
#' for in `getwd()`.
#' @author Kelli F. Johnson
#' @returns Invisibly returns a vector of logical values specifying
#' whether or not the file was successfully renamed.
#' @seealso [jitter()]
file_increment <- function(
  path,
  i,
  verbose = FALSE,
  pattern = "^[CcPRw][a-zA-Z]+\\.sso|summary\\.sso|\\.par$"
) {
  if (verbose) {
    cli::cli_alert_info(
      "Renaming output files to have names like Report{i}.sso"
    )
  }

  files <- list.files(path, pattern = pattern)
  invisible(file.copy(
    from = file.path(path, files),
    to = file.path(path, numbered_ss_outputs(files, i))
  ))
}

numbered_ss_outputs <- function(files, i) {
  par <- endsWith(files, ".par")
  out <- sub("\\.sso$", paste0(i, ".sso"), files)
  out[par] <- paste0(files[par], "_", i, ".sso")
  out
}
