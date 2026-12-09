test_that("dichotomous models show one difficulty per item", {
  m <- test_model("2PL")
  p <- itemDist(m)
  # Independent conversion from the slope-intercept parameters: b = -d / a.
  pars <- mirt::coef(m, simplify = TRUE)$items
  b <- -pars[, "d"] / pars[, "a1"]
  expect_equal(nrow(p$data), 5)
  expect_equal(p$data$value[match(names(b), p$data$item)], unname(b),
               tolerance = 1e-8)
  expect_null(p$mapping$colour)
})

test_that("difficulties that were put into a model are shown at their value", {
  # known_dich: b = -1, 0, 1.5, 0.5 by construction (see helper-models.R).
  p <- itemDist(test_model("known_dich"))
  value <- stats::setNames(p$data$value, p$data$item)
  expect_equal(value[c("easy", "mid", "hard", "guess")],
               c(easy = -1, mid = 0, hard = 1.5, guess = .5), tolerance = 1e-10)
  # Everything fits the default range, so points are drawn where they are.
  expect_equal(p$data$position, p$data$value)
  expect_equal(ggplot2::layer_data(p)$x, p$data$value)
  # Sorted from easiest to hardest.
  expect_equal(levels(p$data$item), c("easy", "mid", "guess", "hard"))
})

test_that("thresholds that were put into a model are shown at their value", {
  # known_poly: G1 -1, 0, 1; G2 -1, -0.5, 1.5; B 0.5 (see helper-models.R).
  p <- itemDist(test_model("known_poly"))
  value <- function(item, parameter) {
    p$data$value[p$data$item == item & p$data$parameter == parameter]
  }
  expect_equal(nrow(p$data), 7)
  expect_equal(c(value("G1", "b1"), value("G1", "b2"), value("G1", "b3")),
               c(-1, 0, 1), tolerance = 1e-10)
  expect_equal(c(value("G2", "b1"), value("G2", "b2"), value("G2", "b3")),
               c(-1, -.5, 1.5), tolerance = 1e-10)
  expect_equal(value("B", "b"), .5, tolerance = 1e-10)
  # Mean locations by hand: G1 0, G2 0, B 0.5. Ties keep the original order.
  expect_equal(levels(p$data$item), c("G1", "G2", "B"))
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

test_that("items are sorted by their true location, not by where they are drawn", {
  # known_extreme (see helper-models.R): "low" has thresholds -20, -7.3, 5
  # (mean -7.43) and "mid" lies at -3. Drawn at the axis edge, the thresholds
  # of "low" are -6, -6, 5 (mean -2.33), which would put it above "mid".
  p <- itemDist(test_model("known_extreme"))
  expect_equal(levels(p$data$item), c("low", "mid", "high"))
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
  expect_equal(params$colour, "#A3302F")
  expect_equal(params$shape, 17)
  expect_equal(params$size, 2.5)
})

test_that("thresholds are colored light to dark", {
  p <- itemDist(test_model("graded"))
  colors <- unique(ggplot2::layer_data(p)[order(p$data$parameter), "colour"])
  expect_equal(colors, ordinal_colors(3))
  # Three thresholds get the three anchors of the ramp: light rose, the
  # maroon accent, dark maroon.
  expect_equal(colors, c("#E08A84", "#A3302F", "#4E0A10"))
})

test_that("locations beyond +/-6 are drawn at the edge and labelled with their value", {
  # known_extreme (see helper-models.R): "low" has thresholds at -20, -7.3
  # and 5, "mid" a difficulty of -3 and "high" one of 13.2.
  p <- itemDist(test_model("known_extreme"))
  expect_equal(p$scales$get_scales("x")$limits, c(-6, 6))
  # No point is dropped: every location is drawn, those beyond the axis at
  # its edge. The true values are kept in the data.
  expect_equal(nrow(ggplot2::layer_data(p, 1)), 5)
  d <- p$data[order(p$data$value), ]
  expect_equal(d$value, c(-20, -7.3, -3, 5, 13.2), tolerance = 1e-10)
  expect_equal(d$position, c(-6, -6, -3, 5, 6), tolerance = 1e-10)
  expect_equal(sort(ggplot2::layer_data(p, 1)$x), c(-6, -6, -3, 5, 6),
               tolerance = 1e-10)
  expect_no_warning(ggplot2::ggplot_build(p))

  # One label per item and edge, listing the true values.
  text <- find_layer(p, "GeomText")$data
  expect_equal(nrow(text), 2)
  expect_equal(text$label[text$item == "high"], "13.2 >")
  expect_equal(text$label[text$item == "low"], "< -20.0, -7.3")
})

test_that("a badly estimated model keeps all of its items on the plot", {
  # The mixed test model has one very hard and one very easy dichotomous
  # item. Their difficulties come from the slope-intercept parameters by the
  # independent conversion b = -d / a.
  m <- test_model("mixed")
  pars <- mirt::coef(m, simplify = TRUE)$items
  b <- -pars[, "d"] / pars[, "a1"]
  b <- b[!is.na(b)]
  high <- names(b)[b > 6]
  low <- names(b)[b < -6]
  expect_length(high, 1)
  expect_length(low, 1)

  p <- itemDist(m)
  expect_equal(p$scales$get_scales("x")$limits, c(-6, 6))
  expect_equal(nrow(ggplot2::layer_data(p, 1)), nrow(p$data))
  # 4 items x 3 thresholds + 3 difficulties.
  expect_equal(nrow(p$data), 15)
  expect_equal(p$data$position[p$data$item == high], 6)
  expect_equal(p$data$position[p$data$item == low], -6)
  expect_no_warning(ggplot2::ggplot_build(p))

  # The labels carry the true value, rounded to one decimal, and point
  # outward. Parsed back rather than formatted the way the package does.
  text <- find_layer(p, "GeomText")$data
  label_high <- text$label[text$item == high]
  label_low <- text$label[text$item == low]
  expect_match(label_high, "^[0-9]+\\.[0-9] >$")
  expect_match(label_low, "^< -[0-9]+\\.[0-9]$")
  # Rounding to one decimal moves a value by at most .05.
  expect_lte(abs(as.numeric(sub(" >", "", label_high)) - b[[high]]), .05 + 1e-9)
  expect_lte(abs(as.numeric(sub("< ", "", label_low)) - b[[low]]), .05 + 1e-9)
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

test_that("edge labels sit just inside the edge and point outward", {
  # Offset: 3% of the axis width, so .03 * 12 = .36 for -6 to 6. Labels at
  # the right edge are right-aligned at 6 - .36, those at the left edge
  # left-aligned at -6 + .36.
  d <- data.frame(item = factor(c("A", "B", "B", "C")),
                  parameter = c("b", "b1", "b2", "b"),
                  value = c(13.2, -8, 9.5, 1))
  d$position <- pmin(pmax(d$value, -6), 6)
  out <- outside_labels(d, c(-6, 6))
  # A is beyond the right edge, B beyond both edges (two labels), C inside.
  expect_equal(nrow(out), 3)
  label <- function(text) out[out$label == text, ]
  expect_setequal(out$label, c("< -8.0", "13.2 >", "9.5 >"))
  expect_equal(as.character(label("13.2 >")$item), "A")
  expect_equal(as.character(label("9.5 >")$item), "B")
  expect_equal(as.character(label("< -8.0")$item), "B")
  expect_equal(label("13.2 >")$position, 5.64, tolerance = 1e-10)
  expect_equal(label("9.5 >")$position, 5.64, tolerance = 1e-10)
  expect_equal(label("< -8.0")$position, -5.64, tolerance = 1e-10)
  expect_equal(label("13.2 >")$hjust, 1)
  expect_equal(label("< -8.0")$hjust, 0)
})

test_that("values in an edge label are listed in increasing order", {
  # Thresholds given out of order: -7.3 before -9.
  d <- data.frame(item = factor(c("A", "A")), parameter = c("b1", "b2"),
                  value = c(-7.3, -9), position = c(-6, -6))
  expect_equal(outside_labels(d, c(-6, 6))$label, "< -9.0, -7.3")
})

test_that("a location exactly on the axis edge is not labelled", {
  d <- data.frame(item = factor("A"), parameter = "b", value = 6, position = 6)
  expect_null(outside_labels(d, c(-6, 6)))
})

test_that("no edge labels are drawn when everything fits", {
  expect_null(find_layer(itemDist(test_model("graded")), "GeomText"))
})
