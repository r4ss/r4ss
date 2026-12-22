test_that("relative spawning output and uncertainty follow report years and spawning season", {
  path <- system.file("extdata", "simple_small", package = "r4ss")
  model <- SS_output(path, verbose = FALSE)
  ts <- model[["timeseries"]]
  # Put non-spawning rows first instead of alternating seasons.
  model[["timeseries"]] <- rbind(
    transform(ts, Area = 1, Seas = 1, SpawnBio = 0),
    transform(ts, Area = 2, Seas = 1, SpawnBio = 0),
    transform(ts, Area = 1, Seas = 2),
    transform(ts, Area = 2, Seas = 2)
  )
  model[["nareas"]] <- 2
  model[["nseasons"]] <- 2
  model[["seasfracs"]] <- c(0, 0.65)
  model[["spawnseas"]] <- 2
  model[["Bratio_label"]] <- "B/B_target"

  graph <- SSplotTimeseries
  observed <- list()
  y_label <- NULL
  environment(graph) <- list2env(
    list(
      lines = function(x, y, ...) {
        observed[[length(observed) + 1L]] <<- list(x = x, y = y)
      },
      plot = function(..., ylab) {
        y_label <<- ylab
        graphics::plot(..., ylab = ylab)
      }
    ),
    parent = environment(graph)
  )
  pdf <- tempfile(fileext = ".pdf")
  grDevices::pdf(pdf)
  on.exit(
    {
      grDevices::dev.off()
      unlink(pdf)
    },
    add = TRUE
  )
  graph(
    model,
    subplot = 9,
    forecastplot = FALSE,
    minyr = 2012.25,
    maxyr = 2014.99,
    bioscale = 1000,
    verbose = FALSE
  )

  years <- 2012:2014
  ratios <- model[["derived_quants"]][paste0("Bratio_", years), ]
  expect_match(y_label, "B/B_target", fixed = TRUE)
  expect_equal(observed[[1]][["x"]], years + 0.65)
  expect_equal(observed[[1]][["y"]], ratios[["Value"]])
  expect_equal(observed[[2]][["x"]], observed[[1]][["x"]])
  expect_equal(
    observed[[2]][["y"]],
    ratios[["Value"]] + 1.96 * ratios[["StdDev"]]
  )
  expect_equal(observed[[3]][["x"]], observed[[1]][["x"]])
  expect_equal(
    observed[[3]][["y"]],
    pmax(0, ratios[["Value"]] - 1.96 * ratios[["StdDev"]])
  )

  observed <- list()
  graph(
    model,
    subplot = 10,
    forecastplot = FALSE,
    uncertainty = FALSE,
    minyr = 2012,
    maxyr = 2014.99,
    verbose = FALSE
  )
  expect_match(y_label, "unfished", fixed = TRUE)
  expect_equal(observed[[1]][["x"]], years + 0.65)
  expect_equal(
    observed[[1]][["y"]],
    ts[["SpawnBio"]][match(years, ts[["Yr"]])] /
      ts[["SpawnBio"]][ts[["Era"]] == "VIRG"]
  )
})
