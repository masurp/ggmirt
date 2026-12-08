test_that("information and standard error match mirt::testinfo", {
  m <- test_model("graded")
  p <- testInfoPlot(m, theta_range = c(-1, 1))
  theta <- unique(p$data$Theta)
  info <- as.vector(mirt::testinfo(m, matrix(theta)))
  expect_equal(p$data$value[p$data$key == "Information"], info)
  expect_equal(p$data$value[p$data$key == "Standard error"], 1 / sqrt(info))
})

test_that("information and standard error are stacked panels, not two y-axes", {
  p <- testInfoPlot(test_model("2PL"))
  expect_s3_class(p$facet, "FacetWrap")
  expect_equal(p$facet$params$ncol, 1)
  expect_true(p$facet$params$free$y)
  expect_null(p$scales$get_scales("y")$secondary.axis)
  expect_equal(levels(p$data$key), c("Information", "Standard error"))
})

test_that("adj_factor is deprecated and ignored", {
  m <- test_model("2PL")
  expect_warning(p <- testInfoPlot(m, adj_factor = 2), "deprecated")
  expect_equal(p$data, testInfoPlot(m)$data)
})
