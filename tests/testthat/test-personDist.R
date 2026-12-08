test_that("person parameters match mirt::fscores", {
  m <- test_model("2PL")
  p <- personDist(m)
  expect_equal(p$data$value, as.vector(mirt::fscores(m, QMC = TRUE)))
  expect_equal(unique(p$data$dimension), "F1")
})

test_that("histogram is the default and density is optional", {
  m <- test_model("2PL")
  expect_false(is.null(find_layer(personDist(m), "GeomBar")))
  expect_false(is.null(find_layer(personDist(m, density = TRUE), "GeomDensity")))
})

test_that("bins controls the number of histogram bins", {
  p <- personDist(test_model("2PL"), bins = 10, theta_range = c(-10, 10))
  expect_equal(nrow(ggplot2::layer_data(p)), 10)
})

test_that("multidimensional models show one panel per dimension, not stacked", {
  p <- personDist(test_model("2dim"))
  expect_setequal(unique(p$data$dimension), c("F1", "F2"))
  expect_s3_class(p$facet, "FacetWrap")
  # Regression: bars were stacked, so heights summed over dimensions.
  bars <- ggplot2::layer_data(p)
  expect_equal(sum(bars$count), nrow(p$data))
  expect_true(all(bars$ymin == 0))

  expect_s3_class(personDist(test_model("2PL"))$facet, "FacetNull")
})
