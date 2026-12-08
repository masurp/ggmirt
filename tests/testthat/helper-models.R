# Fitted models shared by all tests. Fitting is done once per test run and
# cached, since several test files use the same models.

.model_cache <- new.env(parent = emptyenv())

fit_quiet <- function(...) {
  suppressWarnings(suppressMessages(mirt::mirt(..., verbose = FALSE)))
}

test_model <- function(name) {
  if (is.null(.model_cache[[name]])) {
    lsat <- mirt::expand.table(mirt::LSAT7)
    science <- mirt::Science
    .model_cache[[name]] <- switch(
      name,
      `2PL` = fit_quiet(lsat, 1),
      Rasch = fit_quiet(lsat, 1, itemtype = "Rasch"),
      `3PL` = fit_quiet(sim_irt(800, 8, seed = 2), 1, itemtype = "3PL"),
      graded = fit_quiet(science, 1, itemtype = "graded"),
      gpcm = fit_quiet(science, 1, itemtype = "gpcm"),
      PCM = fit_quiet(science, 1, itemtype = "Rasch"),
      nominal = fit_quiet(science, 1, itemtype = "nominal"),
      grsm = fit_quiet(science, 1, itemtype = "grsm"),
      sequential = fit_quiet(science, 1, itemtype = "sequential"),
      mixed = {
        set.seed(1)
        fit_quiet(cbind(science, lsat[sample(nrow(lsat), nrow(science)), 1:3]), 1)
      },
      many = fit_quiet(sim_irt(500, 14, seed = 4), 1),
      `2dim` = fit_quiet(sim_irt(500, 8, seed = 3), 2),
      stop("Unknown test model: ", name)
    )
  }
  .model_cache[[name]]
}

# Unidimensional models with ordered categories: every plot must work.
ordered_models <- c("2PL", "Rasch", "3PL", "graded", "gpcm", "PCM", "mixed")

# Unidimensional models without IRT-parameterized locations: everything except
# the location-based plots (itemDist, itempersonMap, summaryPlot) must work.
no_location_models <- c("nominal", "grsm", "sequential")

# Draw a plot on a null device, so errors that only appear when ggplot builds
# the plot (missing columns, scale problems) are caught.
expect_renders <- function(p) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(suppressWarnings(print(p)))
  invisible(p)
}

# Layer of a ggplot whose geom has the given class, e.g. "GeomText".
find_layer <- function(p, geom) {
  for (layer in p$layers) {
    if (inherits(layer$geom, geom)) return(layer)
  }
  NULL
}
