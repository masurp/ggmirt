test_that("infit and outfit match mirt::itemfit", {
  m <- test_model("2PL")
  p <- itemfitPlot(m)
  fit <- mirt::itemfit(m, fit_stats = "infit")
  expect_equal(p$data$value[p$data$key == "infit"], fit$infit)
  expect_equal(p$data$value[p$data$key == "outfit"], fit$outfit)
})

test_that("items are listed top to bottom in their original order", {
  p <- itemfitPlot(test_model("graded"))
  expect_equal(levels(p$data$item), rev(c("Comfort", "Work", "Future", "Benefit")))
})

test_that("color and shape set the points", {
  p <- itemfitPlot(test_model("2PL"), color = "blue", shape = 16)
  params <- find_layer(p, "GeomPoint")$aes_params
  expect_equal(params$colour, "blue")
  expect_equal(params$shape, 16)
})

test_that("unsupported fit statistics give an error instead of NULL", {
  expect_error(itemfitPlot(test_model("2PL"), fit_stats = "S_X2"), "infit")
})
