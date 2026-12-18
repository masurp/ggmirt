# Smoke tests: every plot function renders for every supported model type, and
# fails with a clear message for unsupported ones. Rendering without an error
# says nothing about whether the plot is right: what each function shows is
# tested against known values in the test-<function>.R files.
#
# Not run on CRAN: the matrix takes most of the test time and checks no values.
# It runs locally and on GitHub Actions.

testthat::skip_on_cran()

plot_functions <- list(
  tracePlot = function(m) tracePlot(m),
  tracePlot_single_panel = function(m) tracePlot(m, facet = FALSE, legend = TRUE),
  tracePlot_subset = function(m) tracePlot(m, items = 1:2),
  itemInfoPlot = function(m) itemInfoPlot(m),
  itemInfoPlot_facet = function(m) itemInfoPlot(m, facet = TRUE),
  itemInfoPlot_ridges = function(m) itemInfoPlot(m, ridges = TRUE),
  itemDist = function(m) itemDist(m),
  personDist = function(m) personDist(m),
  personDist_density = function(m) personDist(m, density = TRUE),
  itempersonMap = function(m) itempersonMap(m),
  scaleCharPlot = function(m) scaleCharPlot(m),
  testInfoPlot = function(m) testInfoPlot(m),
  testInfoCompare = function(m) testInfoCompare(m, m),
  traceCompare = function(m) traceCompare(m, m),
  conRelPlot = function(m) conRelPlot(m),
  itemfitPlot = function(m) itemfitPlot(m),
  personfitPlot = function(m) personfitPlot(m),
  itemScorePlot = function(m) itemScorePlot(m),
  itemScorePlot_single_panel = function(m) itemScorePlot(m, facet = FALSE),
  tracePlot_empirical = function(m) tracePlot(m, empirical = TRUE),
  localDepPlot = function(m) localDepPlot(m),
  localDepPlot_LD = function(m) localDepPlot(m, type = "LD"),
  itemfitPlot_X2 = function(m) itemfitPlot(m, fit_stats = "X2"),
  summaryPlot = function(m) summaryPlot(m)
)

location_plots <- c("itemDist", "itempersonMap", "summaryPlot")

for (name in ordered_models) {
  for (fn in names(plot_functions)) {
    test_that(paste(fn, "renders for a", name, "model"), {
      expect_renders(plot_functions[[fn]](test_model(name)))
    })
  }
}

for (name in no_location_models) {
  test_that(paste("non-location plots render for a", name, "model"), {
    m <- test_model(name)
    for (fn in setdiff(names(plot_functions), location_plots)) {
      expect_renders(plot_functions[[fn]](m))
    }
  })
}

test_that("location plots explain why nominal models are unsupported", {
  for (fn in location_plots) {
    expect_error(plot_functions[[fn]](test_model("nominal")), "no item location")
  }
})

test_that("location plots explain why grsm and sequential models are unsupported", {
  for (name in c("grsm", "sequential")) {
    for (fn in location_plots) {
      expect_error(plot_functions[[fn]](test_model(name)), "cannot convert")
    }
  }
})

test_that("multidimensional models get a clear error where unsupported", {
  m <- test_model("2dim")
  unsupported <- c("tracePlot", "itemInfoPlot", "itemDist", "scaleCharPlot",
                   "testInfoPlot", "testInfoCompare", "traceCompare", "conRelPlot",
                   "itemScorePlot",
                   "summaryPlot", "itempersonMap")
  for (fn in unsupported) {
    expect_error(plot_functions[[fn]](m), "unidimensional", label = fn)
  }
  for (fn in c("personDist", "itemfitPlot", "personfitPlot", "localDepPlot",
               "localDepPlot_LD")) {
    expect_renders(plot_functions[[fn]](m))
  }
  expect_renders(itemSurfacePlot(m))
})

test_that("itemSurfacePlot explains why unidimensional models are unsupported", {
  for (name in c(ordered_models, no_location_models)) {
    expect_error(itemSurfacePlot(test_model(name)),
                 "at least two latent dimensions", label = name)
  }
})

# Multiple-group models --------------------------------------------------------

no_group_plots <- c("itempersonMap", "summaryPlot", "testInfoCompare",
                    "traceCompare")

for (name in c("groups", "groups_graded", "groups3")) {
  test_that(paste("plots render for the multiple-group model", name), {
    m <- test_model(name)
    for (fn in setdiff(names(plot_functions), no_group_plots)) {
      expect_renders(plot_functions[[fn]](m))
    }
    expect_renders(difPlot(m, effect_size = c("SIDS", "UIDS", "ESSD")))
  })
}

test_that("plots without group support point to extract.group()", {
  for (fn in no_group_plots) {
    expect_error(plot_functions[[fn]](test_model("groups")),
                 "does not support multiple-group models.*extract.group",
                 label = fn)
  }
  expect_error(itemSurfacePlot(test_model("groups")), "extract.group")
})

# Confidence intervals -----------------------------------------------------------

ci_functions <- list(
  tracePlot = tracePlot, itemInfoPlot = itemInfoPlot, itemDist = itemDist,
  itemScorePlot = itemScorePlot, testInfoPlot = testInfoPlot,
  scaleCharPlot = scaleCharPlot, conRelPlot = conRelPlot,
  itempersonMap = itempersonMap, summaryPlot = summaryPlot
)

for (name in c("2PL_se", "3PL_se", "graded_se", "gpcm_se", "mixed_se", "Rasch_se")) {
  test_that(paste("confidence intervals render for", name), {
    for (fn in names(ci_functions)) {
      expect_renders(ci_functions[[fn]](test_model(name), ci = TRUE))
    }
  })
}

test_that("confidence intervals render for multiple groups", {
  for (name in c("groups", "groups_graded")) {
    for (fn in setdiff(names(ci_functions), no_group_plots)) {
      expect_renders(ci_functions[[fn]](test_model(name), ci = TRUE))
    }
  }
  expect_renders(tracePlot(test_model("groups_graded"), ci = TRUE,
                           empirical = TRUE, facet = FALSE))
})

test_that("confidence intervals explain that they need SE = TRUE", {
  for (fn in names(ci_functions)) {
    expect_error(ci_functions[[fn]](test_model("2PL"), ci = TRUE), "SE = TRUE",
                 fixed = TRUE, label = fn)
    expect_error(ci_functions[[fn]](test_model("2PL_se"), ci = TRUE, ci_level = 95),
                 "between 0 and 1", label = fn)
    expect_error(ci_functions[[fn]](test_model("2PL_se"), ci = "yes"),
                 "`ci` must be", label = fn)
  }
})

test_that("every plot function rejects objects that are not mirt models", {
  for (fn in names(plot_functions)) {
    expect_error(plot_functions[[fn]](data.frame(x = 1)), "SingleGroupClass",
                 label = fn)
  }
  expect_error(itemSurfacePlot(data.frame(x = 1)), "SingleGroupClass")
})

test_that("functions with a theta axis validate theta_range", {
  m <- test_model("2PL")
  fns <- list(tracePlot, itemInfoPlot, itemDist, personDist, itempersonMap,
              scaleCharPlot, testInfoPlot, conRelPlot, summaryPlot)
  for (f in fns) {
    expect_error(f(m, theta_range = c(3, -3)), "theta_range")
  }
  expect_error(testInfoCompare(m, m, theta_range = 1), "theta_range")
})

test_that("functions with a theta axis respect theta_range", {
  m <- test_model("graded")
  expect_equal(range(tracePlot(m, theta_range = c(-2, 1))$data$theta), c(-2, 1))
  expect_equal(range(itemInfoPlot(m, theta_range = c(-2, 1))$data$theta), c(-2, 1))
  expect_equal(range(scaleCharPlot(m, theta_range = c(-2, 1))$data$theta), c(-2, 1))
  expect_equal(range(testInfoPlot(m, theta_range = c(-2, 1))$data$Theta), c(-2, 1))
  expect_equal(range(conRelPlot(m, theta_range = c(-2, 1))$data$theta), c(-2, 1))
  expect_equal(range(testInfoCompare(m, m, theta_range = c(-2, 1))$data$Theta),
               c(-2, 1))
})

test_that("titles can be set", {
  m <- test_model("2PL")
  expect_equal(tracePlot(m, title = "T")$labels$title, "T")
  expect_equal(itemInfoPlot(m, title = "T")$labels$title, "T")
  expect_equal(itemDist(m, title = "T")$labels$title, "T")
  expect_equal(personDist(m, title = "T")$labels$title, "T")
  expect_equal(scaleCharPlot(m, title = "T")$labels$title, "T")
  expect_equal(testInfoPlot(m, title = "T")$labels$title, "T")
  expect_equal(conRelPlot(m, title = "T")$labels$title, "T")
  expect_equal(itemfitPlot(m, title = "T")$labels$title, "T")
  expect_equal(personfitPlot(m, title = "T")$labels$title, "T")
  expect_equal(testInfoCompare(m, m, title = "T")$labels$title, "T")
})
