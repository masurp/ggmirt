test_that("information and standard error of a model with known parameters", {
  # known_flat (see helper-models.R): I(0) = 4, SE(0) = 1 / sqrt(4) = .5.
  d <- testInfoPlot(test_model("known_flat"))$data
  zero <- at_theta(d$Theta, 0)
  expect_equal(d$value[zero & d$key == "Information"], 4, tolerance = 1e-10)
  expect_equal(d$value[zero & d$key == "Standard error"], .5, tolerance = 1e-10)
})

test_that("information is the sum of the item informations, SE its inverse root", {
  # Closed-form item information (helper-reference.R).
  for (name in ordered_models) {
    m <- test_model(name)
    p <- testInfoPlot(m, theta_range = c(-1, 1))
    theta <- unique(p$data$Theta)
    info <- rowSums(ref_model(m, theta)$info)
    expect_equal(p$data$value[p$data$key == "Information"], info,
                 tolerance = 1e-8, label = name)
    expect_equal(p$data$value[p$data$key == "Standard error"], 1 / sqrt(info),
                 tolerance = 1e-8, label = name)
  }
})

test_that("there is one row per theta and curve", {
  d <- testInfoPlot(test_model("2PL"), theta_range = c(-1, 1))$data
  # 201 grid points for each of the two curves.
  expect_equal(nrow(d), 402)
  expect_equal(as.vector(table(d$key)), c(201, 201))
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
  # No warning unless the argument is used.
  expect_no_warning(testInfoPlot(m))
})
