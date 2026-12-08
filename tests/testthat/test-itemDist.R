test_that("dichotomous models show one difficulty per item", {
  m <- test_model("2PL")
  p <- itemDist(m)
  b <- mirt::coef(m, IRTpars = TRUE, simplify = TRUE)$items[, "b"]
  expect_equal(nrow(p$data), 5)
  expect_equal(p$data$value[match(names(b), p$data$item)], unname(b))
  expect_null(p$mapping$colour)
})

test_that("polytomous models show every threshold, colored by threshold", {
  m <- test_model("graded")
  p <- itemDist(m)
  expect_equal(nrow(p$data), 4 * 3)
  expect_equal(levels(p$data$parameter), c("b1", "b2", "b3"))
  expect_equal(rlang::as_label(p$mapping$colour), "parameter")
  expect_equal(p$labels$colour, "Threshold")
})

test_that("mixed models list dichotomous difficulties before thresholds", {
  p <- itemDist(test_model("mixed"))
  expect_equal(levels(p$data$parameter), c("b", "b1", "b2", "b3"))
})

test_that("items are sorted by their mean location", {
  p <- itemDist(test_model("graded"))
  means <- tapply(p$data$value, p$data$item, mean)
  expect_equal(levels(p$data$item), names(sort(means)))
})

test_that("color sets the point color for dichotomous models", {
  p <- itemDist(test_model("2PL"), color = "blue", size = 4, shape = 15)
  params <- p$layers[[1]]$aes_params
  expect_equal(params$colour, "blue")
  expect_equal(params$size, 4)
  expect_equal(params$shape, 15)
})

test_that("color does not break polytomous models (regression: partial matching)", {
  for (col in c("color", "colour")) {
    args <- list(test_model("graded"))
    args[[col]] <- "blue"
    p <- do.call(itemDist, args)
    expect_null(p$layers[[1]]$aes_params$colour)
    expect_renders(p)
  }
})

test_that("colors sets the threshold colors", {
  cols <- c(b1 = "red", b2 = "green", b3 = "blue")
  p <- itemDist(test_model("graded"), colors = cols)
  expect_renders(p)
  expect_setequal(unique(ggplot2::layer_data(p)$colour), unname(cols))
})

test_that("theta_range sets the x-axis limits when all locations fit", {
  # LSAT7 2PL difficulties lie between -2.52 and -0.64.
  p <- itemDist(test_model("2PL"), theta_range = c(-3, 1))
  expect_equal(p$scales$get_scales("x")$limits, c(-3, 1))
})

test_that("theta_range is widened so no threshold is dropped", {
  # The lowest graded threshold of "Comfort" lies at about -4.67.
  m <- test_model("graded")
  p <- itemDist(m)
  expect_equal(p$scales$get_scales("x")$limits, c(-5, 4))
  expect_equal(nrow(ggplot2::layer_data(p)), nrow(p$data))
  expect_no_warning(ggplot2::ggplot_build(p))

  # Also when the user narrows the range explicitly.
  p <- itemDist(m, theta_range = c(-1, 1))
  expect_equal(p$scales$get_scales("x")$limits, c(-5, 2))
  expect_no_warning(ggplot2::ggplot_build(p))
})

test_that("coord_cartesian can still zoom in deliberately", {
  p <- itemDist(test_model("graded")) + ggplot2::coord_cartesian(xlim = c(-2, 2))
  expect_renders(p)
})

test_that("points default to accent-colored triangles", {
  params <- itemDist(test_model("2PL"))$layers[[1]]$aes_params
  expect_equal(params$colour, ggmirt_colors$accent)
  expect_equal(params$shape, 17)
})

test_that("thresholds are colored light to dark", {
  p <- itemDist(test_model("graded"))
  colors <- unique(ggplot2::layer_data(p)[order(p$data$parameter), "colour"])
  expect_equal(colors, ordinal_colors(3))
})

test_that("locations beyond +/-6 are drawn at the edge and labelled with their value", {
  m <- test_model("mixed")
  b <- mirt::coef(m, IRTpars = TRUE, simplify = TRUE)$items[, "b"]
  b <- b[!is.na(b)]
  high <- names(b)[b > 6]
  low <- names(b)[b < -6]
  # The mixed test model has one very hard and one very easy dichotomous item.
  expect_length(high, 1)
  expect_length(low, 1)

  p <- itemDist(m)
  expect_equal(p$scales$get_scales("x")$limits, c(-6, 6))
  # No point is dropped: every location is drawn, those beyond the axis at its edge.
  expect_equal(nrow(ggplot2::layer_data(p, 1)), nrow(p$data))
  expect_equal(p$data$position[p$data$item == high], 6)
  expect_equal(p$data$position[p$data$item == low], -6)
  expect_no_warning(ggplot2::ggplot_build(p))

  text <- find_layer(p, "GeomText")$data
  expect_equal(text$label[text$item == high], sprintf("%.1f >", b[[high]]))
  expect_equal(text$label[text$item == low], sprintf("< %.1f", b[[low]]))
})

test_that("several locations beyond one edge share a single label", {
  d <- data.frame(item = factor(c("A", "A", "A")), parameter = c("b1", "b2", "b3"),
                  value = c(-9, -7.25, 0))
  d$position <- pmin(pmax(d$value, -6), 6)
  out <- outside_labels(d, c(-6, 6))
  expect_equal(nrow(out), 1)
  expect_equal(out$label, "< -9.0, -7.2")
  expect_null(outside_labels(d[3, ], c(-6, 6)))
})

test_that("no edge labels are drawn when everything fits", {
  expect_null(find_layer(itemDist(test_model("graded")), "GeomText"))
})
