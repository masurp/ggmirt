test_that("summaryPlot works for models with more than ten items (regression)", {
  expect_renders(summaryPlot(test_model("many")))
})

test_that("summaryPlot works for polytomous models (regression)", {
  expect_renders(summaryPlot(test_model("graded")))
  expect_renders(summaryPlot(test_model("mixed")))
})

test_that("theta_range is accepted and adj_factor is deprecated", {
  expect_renders(summaryPlot(test_model("2PL"), theta_range = c(-3, 3)))
  warnings <- capture_warnings(summaryPlot(test_model("2PL"), adj_factor = 2))
  expect_true(any(grepl("deprecated", warnings)))
  # Regression: the stacked information panels broke the panel alignment.
  expect_false(any(grepl("aligned", warnings)))
})

test_that("a badly estimated item does not stretch the shared axis past +/-6", {
  # The mixed test model has an item with b of about 16.8.
  received <- list()
  local_mocked_bindings(personDist = function(model, theta_range, ...) {
    received$person <<- theta_range
    ggplot2::ggplot()
  })
  summaryPlot(test_model("mixed"))
  expect_equal(received$person, c(-6, 6))
})

test_that("all panels share the widened theta range", {
  received <- list()
  record <- function(name) {
    function(model, theta_range, ...) {
      received[[name]] <<- theta_range
      ggplot2::ggplot()
    }
  }
  local_mocked_bindings(
    personDist = record("person"),
    scaleCharPlot = record("scale"),
    testInfoPlot = record("info"),
    conRelPlot = record("rel")
  )
  summaryPlot(test_model("graded"))
  expect_equal(received, list(person = c(-5, 4), scale = c(-5, 4),
                              info = c(-5, 4), rel = c(-5, 4)))
})

test_that("summaryPlot does not drop thresholds", {
  m <- test_model("graded")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  warnings <- character()
  withCallingHandlers(
    print(summaryPlot(m)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("geom_point", warnings)))
})
