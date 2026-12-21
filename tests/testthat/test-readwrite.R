context("Generalized read and write function tests")

test_that("models can be read and written", {
  skip_if(!file.exists(system.file("extdata", "models", package = "r4ss")))
  mod_path <- file.path(tempdir(check = TRUE), "test-readwrite")
  on.exit(unlink(mod_path, recursive = TRUE), add = TRUE)
  dir.create(mod_path, showWarnings = FALSE)
  orig_mod_path <- system.file("extdata", "models", package = "r4ss")
  file.copy(orig_mod_path, mod_path, recursive = TRUE)
  all_mods <- list.dirs(
    file.path(mod_path, "models"),
    full.names = TRUE,
    recursive = FALSE
  )
  # modify a complex model to use use the .par file so that it
  # tests reading and writing the par file
  tag_mod <- all_mods[grepl("tagging_mirrored_sel", all_mods)]
  expect_true(length(tag_mod) == 1)
  if (length(tag_mod) == 1) {
    tag_mod_par <- file.path(dirname(tag_mod), "tagging_mirrored_sel_par")
    # copy input files
    copy_SS_inputs(
      dir.old = tag_mod,
      dir.new = tag_mod_par,
      copy_par = TRUE
    )
    # read starter file
    start <- SS_readstarter(file.path(tag_mod_par, "starter.ss"))
    # tell it to read the par file
    start$init_values_src <- 1
    # write changes to starter
    SS_writestarter(
      mylist = start,
      dir = tag_mod_par,
      overwrite = TRUE
    )
    # add new model to vector of all models
    all_mods <- c(all_mods, tag_mod_par)
  }

  message(
    "Will read and write models:\n  ",
    paste(basename(all_mods), collapse = ",\n  ")
  )
  for (m in all_mods) {
    message("Now reading model ", basename(m))

    #### Checks related to SS_read* functions
    start <- SS_readstarter(file = file.path(m, "starter.ss"), verbose = FALSE)
    fore <- SS_readforecast(file.path(m, "forecast.ss"), verbose = FALSE)
    dat <- SS_readdat(file.path(m, start[["datfile"]]), verbose = FALSE)
    ctl <- SS_readctl(file.path(m, start[["ctlfile"]]), datlist = dat)
    parfile <- get_par_name(m)
    par <- SS_readpar_3.30(
      file.path(m, parfile),
      datsource = dat,
      ctlsource = ctl,
      verbose = FALSE
    )
    expect_true(is.list(start))
    expect_true(is.list(fore))
    expect_true(is.list(dat))
    expect_true(is.list(ctl))
    expect_true(is.list(par))

    #### Checks related to SS_read
    allfiles <- SS_read(m)
    # Check that the dir call was added to the list
    expect_equal(m, allfiles[["dir"]])
    # Check that the core names are in the list with input files
    expect_true(all(
      c("dat", "ctl", "start", "fore") %in% names(allfiles)
    ))
    # Check that the length of the starter list matches
    # the length of the native starter object
    expect_equal(length(start), length(allfiles[["start"]]))

    #### Checks related to SS_write* functions
    files <- file.path(
      m,
      c(
        "starter.ss",
        "forecast.ss",
        start[["datfile"]],
        start[["ctlfile"]],
        parfile
      )
    )
    # remove files
    lapply(files, function(x) file.remove(x))

    # write files individually
    message("Now writing model ", basename(m))
    SS_writestarter(start, dir = m, verbose = FALSE)
    SS_writeforecast(fore, dir = m, verbose = FALSE)
    SS_writedat(
      dat,
      outfile = file.path(m, start[["datfile"]]),
      verbose = FALSE
    )
    SS_writectl(
      ctl,
      outfile = file.path(m, start[["ctlfile"]]),
      verbose = FALSE
    )
    par2 <- SS_writepar_3.30(
      par,
      outfile = file.path(m, parfile),
      verbose = FALSE
    )

    # confirm that they got written
    lapply(files, function(x) expect_true(file.exists(x)))

    # remove files again
    lapply(files, function(x) file.remove(x))
    # remove wtatage file if it exists
    if (file.exists(file.path(m, "wtatage.ss"))) {
      file.remove(file.path(m, "wtatage.ss"))
    }

    # write all files at once
    SS_write(inputlist = allfiles, dir = allfiles[["dir"]])
    # confirm that they got written
    lapply(files[basename(files) != parfile], function(x) {
      expect_true(file.exists(x))
    })
  }

  # todo: run the models with no est to make sure the written files work with SS
})

test_that("SS_write protects existing and incomplete model inputs", {
  inputs <- SS_read(
    system.file("extdata", "simple_small", package = "r4ss"),
    read_par = TRUE
  )
  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  parfile <- file.path(path, inputs[["par"]][["parfile"]])
  writeLines("original parameters", parfile)

  expect_error(SS_write(inputs, dir = path), "overwrite = TRUE")
  expect_identical(readLines(parfile), "original parameters")
  expect_identical(list.files(path), basename(parfile))

  missing_par <- inputs
  missing_par[["start"]][["init_values_src"]] <- 1
  missing_par["par"] <- list(NULL)
  expect_error(SS_write(missing_par, dir = path, overwrite = TRUE), "missing.*par")

  missing_waa <- inputs
  missing_waa[["ctl"]][["EmpiricalWAA"]] <- 1
  expect_error(SS_write(missing_waa, dir = path, overwrite = TRUE), "missing.*wtatage")

  invalid_par <- inputs
  invalid_par[["par"]][["MG_parms"]] <- c(1, 2)
  expect_error(SS_write(invalid_par, dir = path, overwrite = TRUE), "dimensions")
  expect_identical(readLines(parfile), "original parameters")
  expect_identical(list.files(path), basename(parfile))

  wd <- getwd()
  on.exit(setwd(wd), add = TRUE, after = FALSE)
  setwd(path)
  SS_write(inputs, overwrite = TRUE)
  expect_true(file.exists("starter.ss"))
  expect_identical(
    SS_read(".", read_par = TRUE)[["par"]][["MG_parms"]],
    inputs[["par"]][["MG_parms"]]
  )
})

test_that("SS_writestarter does not close the caller's output sink", {
  root <- system.file("extdata", "simple_small", package = "r4ss")
  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  starter <- SS_readstarter(file.path(root, "starter.ss"), verbose = FALSE)
  log <- file.path(path, "caller.log")
  depth <- sink.number()
  sink(log)
  on.exit({
    if (sink.number() > depth) sink()
  }, add = TRUE, after = FALSE)
  SS_writestarter(starter, dir = path, verbose = FALSE)
  expect_error(SS_writestarter(starter, dir = path, verbose = FALSE), "file exists")
  expect_equal(sink.number(), depth + 1L)
  cat("still logging\n")
  sink()
  expect_identical(readLines(log), "still logging")
})

test_that("empty files lead to NULL or error", {
  expect_null((SS_readwtatage("nonexistentfile.ss", verbose = FALSE)))
  expect_message((SS_readwtatage("nonexistentfile.ss")))
  # Have to catch warning because as of 3rd edition of {testthat},
  # `expect_*` can only trap one expectation and the following leads to
  # both an error and a warning.
  expect_error(suppressWarnings(
    SS_readstarter("nonexistentfile.ss", verbose = FALSE)
  ))
})

test_that("SS_read suggests original files when .ss_new files are missing", {
  path <- tempfile("ss_new_missing_files_")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)

  result <- expect_warning(
    tryCatch(SS_read(path, ss_new = TRUE), error = function(error) NULL),
    "ss_new = FALSE"
  )
  expect_null(result)
})

test_that("SS_read warns when the .ss_new data file is missing", {
  path <- tempfile("ss_new_missing_data_")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  file.create(file.path(
    path,
    c("starter.ss_new", "control.ss_new", "forecast.ss_new")
  ))

  result <- expect_warning(
    tryCatch(SS_read(path, ss_new = TRUE), error = function(error) NULL),
    "data\\.ss_new"
  )
  expect_null(result)
})

test_that("SS_read works with a raw github URL", {
  skip_if_offline(host = "github.com")
  url <- "https://raw.githubusercontent.com/nmfs-ost/ss3-test-models/main/models/Simple"
  list_objs <- SS_read(
    dir = url
  )
  expect_true(is.list(list_objs))
  expect_equal(
    names(list_objs),
    c(
      "dir",
      "path",
      "dat",
      "ctl",
      "start",
      "fore"
    )
  )

  result <- expect_warning(
    tryCatch(SS_read(dir = url, ss_new = TRUE), error = function(error) NULL),
    "ss_new = FALSE"
  )
  expect_null(result)
})
