# Smoke tests: every plot function renders for every supported model type, and
# fails with a clear message for unsupported ones. Rendering without an error
# says nothing about whether the plot is right: what each function shows is
# tested against known values in the test-<function>.R files.

plot_functions <- list(
  tracePlot = function(m) tracePlot(m),
  tracePlot_single_panel = function(m) tracePlot(m, facet = FALSE, legend = TRUE),
  tracePlot_subset = function(m) tracePlot(m, items = 1:2),
  itemInfoPlot = function(m) itemInfoPlot(m),
  itemInfoPlot_facet = function(m) itemInfoPlot(m, facet = TRUE),
  itemDist = function(m) itemDist(m),
  personDist = function(m) personDist(m),
  personDist_density = function(m) personDist(m, density = TRUE),
  itempersonMap = function(m) itempersonMap(m),
  scaleCharPlot = function(m) scaleCharPlot(m),
  testInfoPlot = function(m) testInfoPlot(m),
  testInfoCompare = function(m) testInfoCompare(m, m),
  conRelPlot = function(m) conRelPlot(m),
  itemfitPlot = function(m) itemfitPlot(m),
  personfitPlot = function(m) personfitPlot(m),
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
                   "testInfoPlot", "testInfoCompare", "conRelPlot",
                   "summaryPlot", "itempersonMap")
  for (fn in unsupported) {
    expect_error(plot_functions[[fn]](m), "unidimensional", label = fn)
  }
  for (fn in c("personDist", "itemfitPlot", "personfitPlot")) {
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
