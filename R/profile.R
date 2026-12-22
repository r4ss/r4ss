#' Deprecated function to run a likelihood profile, renamed to profile().
#'
#' @inheritParams r4ss_params
#' @description
#' `r lifecycle::badge("deprecated")`
#' SS_profile() has been renamed as [profile()]. See
#' https://github.com/r4ss/r4ss/issues/723 for more details.
#'
#' @author Ian G. Taylor
#' @export
#' @seealso [profile()]
SS_profile <- function(...) {
  lifecycle::deprecate_stop(
    when = "1.46.1",
    what = "SS_profile()",
    with = "profile()"
  )
}

#' Run a likelihood profile in Stock Synthesis.
#'
#' Iteratively changes the control file for the chosen parameter. This
#' function was formerly called `SS_profile()`.
#'
#' @inheritParams r4ss_params
#' @param oldctlfile Source control file. Default = "control.ss_new"
#' @param masterctlfile Deprecated. Use `oldctlfile` instead.
#' @param newctlfile Destination for new control files (must match entry in
#' starter file). Default = "control_modified.ss".
#' @param linenum Line number of parameter to be changed. Can be used instead
#' of `string` or left as NULL. Can be a vector if you are profiling multiple
#' parameters at the same time.
#' @param string String partially matching name of parameter to be changed. Can
#' be used instead of `linenum` or left as NULL. Can be a vector if you are
#' profiling multiple parameters at the same time.
#' @param usepar Use PAR file from previous profile step for starting values?
#' @param globalpar Use global par file (`parfile_original_backup.sso`, which is
#' automatically copied from original `ss.par` or `ss3.par` depending on SS3
#' version) for all runs instead of the par file from each successive run
#' @param parlinenum Line number in par file to change (if usepar = TRUE).
#' Can be a vector if you are profiling multiple parameters at the same time.
#' @param parstring String in par file preceding line number to change as
#' an alternative to parlinenum (only needed if usepar = TRUE).
#' Can be a vector if you are profiling multiple parameters at the same time.
#' @param profilevec Vector of values to profile over. If you are profileing
#' over multiple parameters at the same time this should be a data.frame or
#' matrix with a column for each parameter.
#' @param saveoutput Copy output .sso files to unique names.  Default = TRUE.
#' @param overwrite Overwrite saved profile outputs. Default = TRUE. If FALSE,
#' runs with an existing report are skipped.
#' @param whichruns Optional vector of run indices to do. This can be used to
#' re-run a subset of the cases in situations where the function was
#' interrupted or some runs fail to converge. Must be a subset of 1:n, where n
#' is the length of profilevec.
#' @param prior_check Check to make sure the starter file is set to include
#' the prior likelihood contribution in the total likelihood.  Default = TRUE.
#' @param read_like Deprecated.
#' @param conv_criteria Maximum gradient for a model to be considered converged.
#' Defaults to 0.01.
#' @param ... Additional arguments passed to [r4ss::run()], such as
#' `extras` and `show_in_console`.
#' @param skipfinished If `TRUE`, skip runs with existing reports even when
#' `overwrite = TRUE`. Skipped run folders are left untouched.
#' @note The starting values used in this profile are not ideal and some models
#' may not converge. Care should be taken in using an automated tool like this,
#' and some models are likely to require rerunning with alternate starting
#' values.
#'
#' To run multiple models simultaneously using parallel computing, see
#' [future::plan()]. However, when running models in parallel, you cannot
#' iteratively adapt the starting values using `usepar = TRUE` and
#' `globalpar = FALSE`. This increases the chances that some of your models do
#' not converge.
#'
#' Also, someday this function will be improved to work directly with the
#' plotting function [SSplotProfile()], but they don't yet work well
#' together. Thus, even if [profile()] is used, the output should
#' be read using [SSgetoutput()] or by multiple calls to
#' [SS_output()] before sending to [SSplotProfile()].
#' @author Ian G. Taylor, Kathryn L. Doering, Kelli F. Johnson,
#' Chantel R. Wetzel, James T. Thorson, Kiva L. Oken
#' @export
#' @seealso [SSgetoutput()],
#' [SS_changepars()], [SS_parlines()]
#' @family run functions
#' @family profile functions
#' @examples
#' \dontrun{
#'
#' ###########################################################################
#' # example profile
#' # (assumes you have an SS3 exe called "ss3.exe" or "ss3" in your PATH)
#' ###########################################################################
#'
#' # directory for "simple_small" example model included with r4ss
#' dir_simple_small <- file.path(
#'   path.package("r4ss"),
#'   file.path("extdata", "simple_small")
#' )
#'
#' # create temporary directory and copy files into it
#' dir_prof <- file.path(tempdir(), "profile")
#' copy_SS_inputs(
#'   dir.old = dir_simple_small,
#'   dir.new = dir_prof,
#'   create.dir = TRUE,
#'   overwrite = TRUE,
#'   copy_par = TRUE,
#'   verbose = TRUE
#' )
#'
#' # the following commands related to starter.ss could be done by hand
#' # read starter file
#' starter <- SS_readstarter(file.path(dir_prof, "starter.ss"))
#' # change control file name in the starter file
#' starter[["ctlfile"]] <- "control_modified.ss"
#' # make sure the prior likelihood is calculated
#' # for non-estimated quantities
#' starter[["prior_like"]] <- 1
#' # write modified starter file
#' SS_writestarter(starter, dir = dir_prof, overwrite = TRUE)
#' # vector of values to profile over
#' h.vec <- seq(0.3, 0.9, .1)
#' Nprofile <- length(h.vec)
#' # run profile command
#' prof.table <- profile(
#'   dir = dir_prof,
#'   oldctlfile = "control.ss",
#'   newctlfile = "control_modified.ss",
#'   string = "steep", # subset of parameter label
#'   profilevec = h.vec
#' )
#' # read the output files (with names like Report1.sso, Report2.sso, etc.)
#' profilemodels <- SSgetoutput(dirvec = dir_prof, keyvec = 1:Nprofile)
#' # summarize output
#' profilesummary <- SSsummarize(profilemodels)
#'
#' # OPTIONAL COMMANDS TO ADD MODEL WITH PROFILE PARAMETER ESTIMATED
#' # (in the "simple_small" example, steepness is fixed so it doesn't
#' # have any impact)
#' MLEmodel <- SS_output(dir_simple_small, verbose = FALSE, printstats = FALSE)
#' profilemodels[["MLE"]] <- MLEmodel
#' profilesummary <- SSsummarize(profilemodels)
#' # END OPTIONAL COMMANDS
#'
#' # plot profile using summary created above
#' results <- SSplotProfile(profilesummary, # summary object
#'   profile.string = "steep", # substring of profile parameter
#'   profile.label = "Stock-recruit steepness (h)"
#' ) # axis label
#'
#' # make timeseries plots comparing models in profile
#' SSplotComparisons(profilesummary, legendlabels = paste("h =", h.vec))
#'
#' # run same profile in parallel
#' ncores <- parallelly::availableCores(omit = 1)
#' future::plan(future::multisession, workers = ncores)
#' prof.table <- profile(
#'   dir = dir_prof,
#'   oldctlfile = "control.ss",
#'   newctlfile = "control_modified.ss",
#'   string = "steep", # subset of parameter label
#'   profilevec = h.vec
#' )
#' future::plan(future::sequential)
#'
#' ###########################################################################
#' # example two-dimensional profile
#' # (assumes you have an SS3 exe called "ss3.exe" or "ss3" in your PATH)
#' ###########################################################################
#'
#' dir_simple_small <- file.path(
#'   path.package("r4ss"),
#'   file.path("extdata", "simple_small")
#' )
#'
#' # create temporary directory and copy files into it
#' dir_prof <- file.path(tempdir(), "profile_2D")
#' copy_SS_inputs(
#'   dir.old = dir_simple_small,
#'   dir.new = dir_prof,
#'   create.dir = TRUE,
#'   overwrite = TRUE,
#'   copy_par = TRUE,
#'   verbose = TRUE
#' )
#'
#'
#' # create table of M values for females and males
#' par_table <- expand.grid(
#'   M1vec = c(0.05, 0.10, 0.15),
#'   M2vec = c(0.05, 0.10, 0.15)
#' )
#'
#' # run model once to create control.ss_new with
#' # good starting parameter values
#' # exe is assumed to be in PATH, add "exe" argument if needed
#' run(dir_prof, extras = "-nohess")
#'
#' # run profile using ss_new file as parameter source and
#' # overwriting original control file with new values
#' prof.table <- profile(
#'   dir = dir_prof,
#'   oldctlfile = "control.ss_new",
#'   newctlfile = "control.ss",
#'   string = c("NatM_uniform_Fem_GP_1", "NatM_uniform_Mal_GP_1"),
#'   profilevec = par_table,
#'   extras = "-nohess"
#' )
#'
#' # get model output
#' profilemodels <- SSgetoutput(
#'   dirvec = dir_prof,
#'   keyvec = 1:nrow(par_table), getcovar = FALSE
#' )
#' n <- length(profilemodels)
#' profilesummary <- SSsummarize(profilemodels)
#'
#' # add total likelihood (row 1) to table created above
#' par_table[["like"]] <- as.numeric(profilesummary[["likelihoods"]][1, 1:n])
#'
#' # reshape data frame into a matrix for use with contour
#' like_matrix <- reshape2::acast(
#'   data = par_table,
#'   formula = M1vec ~ M2vec,
#'   value.var = "like"
#' )
#'
#' # look at change relative to the minimum
#' # (shows small change when female and male M are equal,
#' # big change when they are different)
#' like_matrix - min(like_matrix)
#' #         0.05    0.1    0.15
#' # 0.05   6.938 32.710 121.959
#' # 0.1   49.706  0.000  27.678
#' # 0.15 154.897 44.768   5.366
#' }
#'
profile <- function(
  dir,
  oldctlfile = "control.ss_new",
  masterctlfile = lifecycle::deprecated(),
  newctlfile = "control_modified.ss",
  linenum = NULL,
  string = NULL,
  profilevec = NULL,
  usepar = FALSE,
  globalpar = FALSE,
  parlinenum = NULL,
  parstring = NULL,
  saveoutput = TRUE,
  overwrite = TRUE,
  whichruns = NULL,
  prior_check = TRUE,
  read_like = lifecycle::deprecated(),
  exe = "ss3",
  verbose = TRUE,
  conv_criteria = 0.01,
  ...,
  skipfinished = !overwrite
) {
  # deprecated variable warnings
  # soft deprecated for now, but fully deprecate in the future.
  if (lifecycle::is_present(masterctlfile)) {
    lifecycle::deprecate_warn(
      when = "1.46.0",
      what = "profile(masterctlfile)",
      with = "profile(oldctlfile)"
    )
    oldctlfile <- masterctlfile
  }
  if (lifecycle::is_present(read_like)) {
    lifecycle::deprecate_warn(
      when = "1.49.3",
      what = "profile(read_like)"
    )
  }

  # check for executable
  exe_path <- check_exe(exe = exe, dir = dir, verbose = verbose)

  # figure out which line to change in control file
  # if not using par file, info still needed to set phase negative in control file
  if (is.null(linenum) & is.null(string)) {
    cli::cli_abort(
      "You should input either 'linenum' or 'string' (but not both)"
    )
  }
  if (!is.null(linenum) & !is.null(string)) {
    cli::cli_abort(
      "You should input either 'linenum' or 'string' (but not both)"
    )
  }
  if (usepar) {
    # if using par file
    if (is.null(parlinenum) & is.null(parstring)) {
      cli::cli_abort(
        "Using par file. You should input either 'parlinenum' or 'parstring' (but not both)"
      )
    }
    if (!is.null(parlinenum) & !is.null(parstring)) {
      cli::cli_abort(
        "Using par file. You should input either 'parlinenum' or 'parstring' (but not both)"
      )
    }
  }

  # count parameters to profile over (typically just 1)
  if (!is.null(linenum)) {
    npars <- length(linenum)
  }
  if (!is.null(string)) {
    npars <- length(string)
  }
  if (usepar) {
    if (!is.null(parlinenum)) {
      npars <- length(parlinenum)
    }
    if (!is.null(parstring)) {
      npars <- length(parstring)
    }
  }
  # not sure what would cause a bad value, but checking for it anyway
  if (is.na(npars) || npars < 1) {
    cli::cli_abort(
      "Problem with the number of parameters to profile over. npars = {npars}"
    )
  }

  # figure out length of profile vec and sort out which runs to do
  if (is.null(profilevec)) {
    cli::cli_abort("Missing input 'profilevec'")
  }
  if (npars == 1) {
    n <- length(profilevec)
  } else {
    if (
      (!is.data.frame(profilevec) & !is.matrix(profilevec)) ||
        ncol(profilevec) != npars
    ) {
      cli::cli_abort(
        "'profilevec' should be a data.frame or a matrix with {npars} columns"
      )
    }
    n <- length(profilevec[[1]])
    if (any(unlist(lapply(profilevec, FUN = length)) != n)) {
      cli::cli_abort(
        "Each element in the 'profilevec' list should have length {n}"
      )
    }

    if (verbose) {
      if (!is.null(string)) {
        profilevec_df <- data.frame(profilevec)
        names(profilevec_df) <- string
        cli::cli_alert_info(
          "Profiling over {npars} parameters:\n{paste(profilevec_df, collapse = '\n')}"
        )
      }
    }
  }

  # subset runs if requested
  if (is.null(whichruns)) {
    whichruns <- 1:n
  } else {
    if (!all(whichruns %in% 1:n)) {
      cli::cli_abort("input whichruns should be NULL or a subset of 1:{n}")
    }
  }
  if (verbose) {
    cli::cli_alert_info(
      "Doing runs: {paste(whichruns, collapse = ', ')}, out of n = {n}"
    )
  }

  parfile <- get_par_name(dir)
  if (usepar && is.na(parfile)) {
    cli::cli_abort(
      "No parameter file was found in {.path {dir}} for {.code usepar = TRUE}."
    )
  }

  # read starter file to get input file names and check various things
  starter.file <- dir(dir)[tolower(dir(dir)) == "starter.ss"]
  if (length(starter.file) == 0) {
    cli::cli_abort("starter.ss not found in {dir}")
  }
  starter <- SS_readstarter(file.path(dir, starter.file), verbose = FALSE)
  # check for new control file
  if (starter[["ctlfile"]] != newctlfile) {
    current_ctlfile <- starter[["ctlfile"]]
    cli::cli_abort(
      "starter file should be changed to change '{current_ctlfile}' to '{newctlfile}'"
    )
  }
  # check for prior in likelihood
  if (prior_check & starter[["prior_like"]] == 0) {
    cli::cli_abort(
      "for likelihood profile, you should change the starter file value of 'Include prior likelihood for non-estimated parameters' from 0 to 1 and re-run the estimation."
    )
  }
  # check for consistency in use of par file (part 1)
  if (usepar & starter[["init_values_src"]] == 0) {
    cli::cli_abort(
      "With setting 'usepar=TRUE', change the starter file value for initial value source from 0 (ctl file) to 1 (par file)."
    )
  }
  # check for consistency in use of par file (part 2)
  if (!usepar & starter[["init_values_src"]] == 1) {
    cli::cli_abort(
      "Change the starter file value for initial value source from 1 (par file) to 0 (par file) or change to profile(..., usepar = TRUE)."
    )
  }
  # check for consistency of par settings and future settings
  if (usepar & !globalpar & !is(future::plan(), "sequential")) {
    cli::cli_warn(
      "usepar = TRUE and globalpar = FALSE, but you are attempting to run the profile in parallel. Changing future strategy to sequential. It will return to your original strategy upon exit."
    )
    # save current strategy as oplan, and change it to sequential, all in one step!
    oplan <- future::plan(future::sequential)
    on.exit(future::plan(oplan))
  }

  # back up par file
  if (usepar) {
    file.copy(
      file.path(dir, parfile),
      file.path(dir, "parfile_original_backup.sso")
    )
  }

  # copy oldctlfile to newctlfile. This is what will be copied to the subdirectories.
  file.copy(
    from = file.path(dir, oldctlfile),
    to = file.path(dir, newctlfile)
  )

  parfiles <- unique(c(parfile[!is.na(parfile)], "ss3.par", "ss.par"))
  outputs <- c(
    "Report.sso",
    "CompReport.sso",
    "covar.sso",
    "warning.sso",
    "admodel.hes",
    parfiles
  )
  saved_outputs <- function(i) {
    file.path(
      dir,
      c(
        paste0(c("Report", "CompReport", "covar", "warning"), i, ".sso"),
        paste0("admodel", i, ".hes"),
        paste0(parfiles, "_", i, ".sso")
      )
    )
  }
  remove_outputs <- function(paths) {
    paths <- paths[file.exists(paths)]
    if (any(dir.exists(paths)) || (length(paths) && !all(file.remove(paths)))) {
      cli::cli_abort(
        "Could not remove previous profile outputs: {.path {paths}}."
      )
    }
  }

  res <- furrr::future_map(whichruns, function(i) {
    profile_dir <- file.path(dir, paste0("profile", i))
    repfile_loc <- file.path(profile_dir, "Report.sso")
    newrepfiles <- c(saved_outputs(i)[1], repfile_loc)
    if ((!overwrite || skipfinished) && any(file.exists(newrepfiles))) {
      cli::cli_alert_warning(
        "Skipping profile i={i}/{n} because a report exists: {.path {newrepfiles[file.exists(newrepfiles)]}}."
      )
      return(NULL)
    } else {
      cli::cli_alert_info("running profile i={i}/{n}")

      # change initial values in the control file
      # this also sets phase negative which is needed even when par file is used
      # dir set as NULL because the wd was already changed to dir earlier in the
      # script.
      if (npars == 1) {
        # get new parameter value
        newvals <- profilevec[i]
      } else {
        # get row as a vector (passing a data.frame to SS_changepars caused error)
        newvals <- as.numeric(profilevec[i, ])
      }
      remove_outputs(file.path(profile_dir, outputs))
      if (
        !copy_SS_inputs(
          dir.old = dir,
          dir.new = profile_dir,
          overwrite = TRUE,
          copy_exe = exe_path[["path"]] == dir,
          copy_par = usepar,
          verbose = verbose
        )
      ) {
        cli::cli_abort(
          "Could not copy inputs for profile run {i} to {.path {profile_dir}}."
        )
      }
      SS_changepars(
        dir = profile_dir,
        ctlfile = newctlfile,
        newctlfile = newctlfile,
        linenums = linenum,
        strings = string,
        newvals = newvals,
        estimate = FALSE,
        verbose = TRUE,
        repeat.vals = TRUE
      )

      # read parameter lines of control file
      ctltable_new <- SS_parlines(ctlfile = file.path(profile_dir, newctlfile))
      # which parameters are estimated in phase 1
      if (!any(ctltable_new[["PHASE"]] == 1)) {
        phase2pars <- ctltable_new[which(ctltable_new[["PHASE"]] == 2), "Label"]
        par_to_change <- sort(phase2pars)[1]
        cli::cli_alert_warning(
          "No estimated parameter in phase 1. Switching {par_to_change} from phase 2 to phase 1."
        )
        SS_changepars(
          dir = profile_dir,
          ctlfile = newctlfile,
          newctlfile = newctlfile,
          strings = par_to_change,
          newphs = 1,
          verbose = FALSE
        )
      }

      if (usepar) {
        # alternatively change initial values in the par file
        # read file
        if (globalpar) {
          par <- readLines(file.path(dir, "parfile_original_backup.sso"))
        } else {
          par <- readLines(file.path(dir, parfile))
        }
        # loop over the number of parameters (typically just 1)
        for (ipar in 1:npars) {
          # find value
          if (!is.null(parstring)) {
            parlinenum <- grep(parstring[ipar], par, fixed = TRUE) + 1
          }
          if (length(parlinenum) == 0) {
            cli::cli_abort("Problem with input parstring = '{parstring[ipar]}'")
          }
          parline <- par[parlinenum[ipar]]
          parval <- as.numeric(parline)
          if (is.na(parval)) {
            cli::cli_abort(
              "Problem with parlinenum or parstring for par file. line as read: {parline}"
            )
          }
          # replace value
          par[parlinenum[ipar]] <- ifelse(
            npars > 1,
            profilevec[i, ipar],
            profilevec[i]
          )
        }
        # add new header
        note <- c(
          paste(
            "# New par file created by profile() with the value on line number",
            linenum
          ),
          paste("# changed from", parval, "to", profilevec[i])
        )
        par <- c(par, "#", note)
        cli::cli_alert_info("{paste(note, collapse = '\n')}")
        # write new par file
        writeLines(par, file.path(dir, paste0("ss_input_par", i, ".ss")))
        writeLines(par, file.path(profile_dir, parfile))
      }

      if (saveoutput && overwrite) {
        remove_outputs(saved_outputs(i))
      }
      goodrep <- FALSE
      on.exit(
        {
          if (
            !goodrep && file.exists(repfile_loc) && !file.remove(repfile_loc)
          ) {
            cli::cli_warn(
              "Could not remove the incomplete profile report: {.path {repfile_loc}}."
            )
          }
        },
        add = TRUE
      )
      status <- run(
        dir = profile_dir,
        verbose = verbose,
        exe = exe,
        ...,
        skipfinished = FALSE
      )
      # look for non-zero report file and read LIKELIHOOD table
      if (
        identical(status, "ran model") &&
          isTRUE(file.info(repfile_loc)[["size"]] > 0)
      ) {
        # read first 400 lines of Report.sso
        Rep <- readLines(repfile_loc, n = 400)
        # check for convergence
        convergence_line <- grep("Convergence_Level", Rep)
        # Search for substring > 1 character with only: numbers, ., -, and e
        max_grad <- as.numeric(
          stringr::str_extract(
            Rep[convergence_line],
            "[[:digit:]|\\.|\\-|e]{2,}"
          )
        )
        converged <- max_grad <= conv_criteria
        # calculate range of rows with LIKELIHOOD table
        skip <- grep("LIKELIHOOD", Rep)[2]
        nrows <- grep("Crash_Pen", Rep) - skip - 1
        # read Report again to just get LIKELIHOOD table
        like <- read.table(
          repfile_loc,
          skip = skip,
          nrows = nrows,
          header = TRUE,
          fill = TRUE
        )
        likevec <- as.numeric(like[["logL.Lambda"]])
        names(likevec) <- like[["Component"]]
        goodrep <- TRUE
        # move par file into main directory if needed to start next run
        if (usepar && !globalpar) {
          file.copy(
            from = file.path(profile_dir, parfile),
            to = file.path(dir, parfile),
            overwrite = TRUE
          )
        }
      } else {
        cli::cli_warn(
          "Profile run {i} did not produce a usable report in {.path {profile_dir}} ({status})."
        )
        converged <- FALSE
        max_grad <- NA_real_
        likevec <- NULL
      }
      return(list(
        goodrep = goodrep,
        converged = converged,
        max_grad = max_grad,
        likevec = likevec
      ))
    } # end running stuff
  }) # end loop of whichruns

  # res is NULL for any values that didn't run due to existing report file.
  res_keep <- which(!vapply(res, is.null, logical(1)))
  res_clean <- res[res_keep]
  goodrep <- vapply(res_clean, function(x) x[["goodrep"]], logical(1))
  if (!any(goodrep)) {
    cli::cli_abort("No usable new Report.sso files were created in profile.")
  }

  for (i in whichruns[res_keep[goodrep]]) {
    profile_dir <- file.path(dir, paste0("profile", i))
    if (saveoutput) {
      sources <- file.path(profile_dir, outputs)
      present <- file.exists(sources)
      if (
        !all(file.copy(
          sources[present],
          saved_outputs(i)[present],
          overwrite = overwrite
        ))
      ) {
        cli::cli_abort("Could not save all outputs from {.path {profile_dir}}.")
      }
    }
    unlink(profile_dir, recursive = TRUE)
  }

  # organize output data frame
  template <- res_clean[[which(goodrep)[1]]][["likevec"]]
  liketable <- as.data.frame(t(vapply(
    res_clean,
    function(x) {
      if (x[["goodrep"]]) {
        x[["likevec"]][names(template)]
      } else {
        template * NA_real_
      }
    },
    template
  )))
  bigtable <- cbind(
    Value = profilevec[whichruns[res_keep]],
    converged = sapply(res_clean, function(x) x[["converged"]]),
    liketable,
    max_grad = sapply(res_clean, function(x) x[["max_grad"]])
  )
  return(bigtable)
  # return(res)
} # end function
