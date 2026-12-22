# example_path <- system.file("extdata", package = "r4ss")
temp_path <- file.path(tempdir(), "test_ss3_exe")
dir.create(temp_path, showWarnings = FALSE)
# remove all artifacts created from testing. (developers: simply comment out
# the line below if you want to keep artifacts for troubleshooting purposes)
on.exit(unlink(temp_path, recursive = TRUE), add = TRUE)

test_that("executables are downloading default latest version", {
  download_loc <- get_ss3_exe(dir = temp_path)
  download_filepath <- gsub(".*: ", "", download_loc)
  exe_name <- gsub(paste0(temp_path, "/"), "", download_filepath, fixed = TRUE)
  dir_temp <- file.path(temp_path, exe_name)

  expect_equal(dir_temp, download_filepath)
})

test_that("executables are downloading with version", {
  download_loc <- get_ss3_exe(dir = temp_path, version = "v3.30.18")
  download_filepath <- gsub(".*: ", "", download_loc)
  exe_name <- gsub(paste0(temp_path, "/"), "", download_filepath, fixed = TRUE)
  dir_temp <- file.path(temp_path, exe_name)
  if (file.exists(download_filepath)) {
    file.remove(download_filepath)
  }

  expect_equal(dir_temp, download_filepath)
})

test_that("executables are able to run simple_small model", {
  simple_small <- system.file("extdata/simple_small", package = "r4ss")
  file.copy(simple_small, temp_path, recursive = TRUE)
  path <- file.path(temp_path, "simple_small")
  path <- normalizePath(path, "/")
  download_loc <- get_ss3_exe(dir = file.path(temp_path, "simple_small"))
  download_filepath <- gsub(".*: ", "", download_loc)
  r4ss::run(dir = path, exe = "ss3", skipfinished = FALSE)
  file_date <- file.mtime(file.path(temp_path, "simple_small/Report.sso"))
  file_date <- gsub(" .*", "", file_date)
  expect_true(file_date == Sys.Date())
  file.remove(download_filepath)
})

test_that("a short download does not replace the existing binary", {
  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  target <- file.path(
    path,
    if (.Platform[["OS.type"]] == "windows") "ss3.exe" else "ss3"
  )
  writeLines("existing executable", target)
  asset_names <- c("ss3_win.exe", "ss3_linux", "ss3_osx_arm64", "ss3_osx")
  local_mocked_bindings(
    gh = function(endpoint, tag, ...) {
      stopifnot(
        endsWith(endpoint, "/releases/tags/{tag}"),
        identical(tag, "v3.30.26")
      )
      list(
        tag_name = tag,
        assets = lapply(asset_names, function(name) {
          list(name = name, size = 100, browser_download_url = "unused")
        })
      )
    },
    .package = "gh"
  )
  local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      writeLines("short", destfile)
      0L
    },
    .package = "utils"
  )
  expect_error(get_ss3_exe(path, version = "v3.30.26"), "asset is incomplete")
  expect_identical(readLines(target), "existing executable")
  expect_identical(list.files(path), basename(target))
})

test_that("working directory message", {
  previous_dir <- setwd(temp_path)
  on.exit(setwd(previous_dir), add = TRUE)
  expect_message(download_loc <- get_ss3_exe())
  download_filepath <- gsub(".*: ", "", download_loc)
  file.remove(download_filepath)
})

test_that("working directory message", {
  expect_error(get_ss3_exe(dir = "fakedir"))
})
