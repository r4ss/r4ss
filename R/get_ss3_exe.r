#' Download the Stock Synthesis (SS3) executable
#'
#' Downloads the safe SS3 binary for the operating system from a GitHub release.
#' A failed download does not replace an existing executable.
#'
#' @param dir Existing directory to download the executable to.
#' @param version GitHub release tag (e.g. `"v3.30.26"`), or `NULL` for the
#' latest release. Pin a tag for reproducible assessments.
#' @return Invisibly, the path to the downloaded executable.
#' @author Elizabeth F. Gugliotti
#' @export
#' @import gh
#' @details If your platform is not supported or you cannot use the GitHub API,
#' download the appropriate asset manually from the
#' [SS3 releases page](https://github.com/nmfs-ost/ss3-source-code/releases).
#' @examples
#' \dontrun{
#' get_ss3_exe()
#' get_ss3_exe(version = "v3.30.26")
#' }
get_ss3_exe <- function(dir = getwd(), version = NULL) {
  if (!dir.exists(dir)) {
    cli::cli_abort("Directory does not exist: {.path {dir}}.")
  }
  if (
    !is.null(version) &&
      (!is.character(version) ||
        length(version) != 1L ||
        is.na(version) ||
        !nzchar(version))
  ) {
    cli::cli_abort(
      "{.arg version} must be a single non-empty release tag or NULL."
    )
  }

  windows <- .Platform[["OS.type"]] == "windows"
  os <- R.version[["os"]]
  arch <- R.version[["arch"]]
  assets <- if (windows && .Platform[["r_arch"]] != "x32") {
    c("ss3_win.exe", "ss_win.exe")
  } else if (startsWith(os, "darwin") && arch == "aarch64") {
    c("ss3_osx_arm64", "ss_osx_arm64")
  } else if (startsWith(os, "darwin") && arch == "x86_64") {
    c("ss3_osx", "ss_osx")
  } else if (os == "linux-gnu" && arch == "x86_64") {
    c("ss3_linux", "ss_linux")
  } else {
    cli::cli_abort("No SS3 binary is supported for {.val {paste(os, arch)}}.")
  }

  token <- Sys.getenv("GITHUB_PAT")
  if (!nzchar(token)) {
    token <- NA_character_
  }
  release <- if (is.null(version)) {
    gh::gh(
      "GET /repos/nmfs-ost/ss3-source-code/releases/latest",
      .token = token
    )
  } else {
    gh::gh(
      "GET /repos/nmfs-ost/ss3-source-code/releases/tags/{tag}",
      tag = version,
      .token = token
    )
  }
  tag <- release[["tag_name"]]
  available <- setNames(
    release[["assets"]],
    vapply(release[["assets"]], `[[`, character(1), "name")
  )
  selected <- intersect(assets, names(available))
  if (!length(selected)) {
    cli::cli_abort(
      "SS3 release {.val {tag}} lacks a compatible asset. Expected: {.file {assets}}."
    )
  }
  asset <- available[[selected[1]]]
  target <- file.path(dir, if (windows) "ss3.exe" else "ss3")
  if (dir.exists(target)) {
    cli::cli_abort(
      "Cannot replace a directory with the SS3 binary: {.path {target}}."
    )
  }
  staged <- tempfile("ss3-download-", tmpdir = dir)
  on.exit(unlink(staged), add = TRUE)
  status <- utils::download.file(
    asset[["browser_download_url"]],
    staged,
    mode = "wb",
    quiet = TRUE
  )
  size <- file.info(staged)[["size"]]
  if (
    !identical(as.integer(status), 0L) ||
      !isTRUE(size > 0 && size == asset[["size"]])
  ) {
    cli::cli_abort(
      "The downloaded SS3 asset is incomplete: {.file {asset[['name']]}}."
    )
  }
  if (!windows && !Sys.chmod(staged, mode = "0755")) {
    cli::cli_abort(
      "Could not make the SS3 binary executable: {.path {staged}}."
    )
  }
  if (!file.rename(staged, target)) {
    cli::cli_abort("Could not install the SS3 binary at {.path {target}}.")
  }
  cli::cli_alert_success("Downloaded SS3 {tag} to {.path {target}}.")
  invisible(target)
}
