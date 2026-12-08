test_that("returns a two-panel grid for dichotomous and polytomous models", {
  for (name in c("2PL", "graded")) {
    # Bars outside theta_range are dropped with a warning; that is expected.
    p <- suppressWarnings(itempersonMap(test_model(name)))
    expect_s3_class(p, "ggplot")
    expect_renders(p)
  }
})

test_that("arguments are passed to the panels", {
  m <- test_model("graded")
  expect_renders(itempersonMap(m, density = TRUE, size = 1, shape = 16,
                               theme = ggplot2::theme_classic(),
                               theta_range = c(-3, 3), title = "Map",
                               colors = c(b1 = "red", b2 = "green", b3 = "blue")))
  expect_renders(itempersonMap(test_model("2PL"), color = "blue"))
})

test_that("both panels share the widened theta range", {
  received <- list()
  local_mocked_bindings(personDist = function(model, theta_range, ...) {
    received$person <<- theta_range
    ggplot2::ggplot()
  })
  p <- itempersonMap(test_model("graded"))
  expect_equal(received$person, c(-5, 4))
})
