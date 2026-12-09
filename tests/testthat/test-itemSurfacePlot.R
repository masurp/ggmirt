# Expected probabilities come from the hand-set parameters of known_2dim and
# known_3dim (helper-models.R): P = logistic(a1 * theta1 + a2 * theta2 + d),
# with logistic(0) = .5, logistic(1) = .7310586, logistic(2) = .8807971 and
# logistic(-x) = 1 - logistic(x). These are rounded to seven decimals, hence
# the tolerance of 1e-6.

# Probability shown at one point of the floor. Every node is a corner of up to
# four cells, so several rows can match; they must agree.
surface_prob <- function(d, panel, theta1, theta2) {
  p <- d$prob[d$panel == panel & at_theta(d$theta1, theta1) &
                at_theta(d$theta2, theta2)]
  stopifnot(length(p) > 0, diff(range(p)) < 1e-12)
  p[1]
}

# With resolution 8 on c(-4, 4), the mesh nodes are the whole numbers.
whole <- function(...) itemSurfacePlot(test_model("known_2dim"), resolution = 8, ...)

test_that("the surface shows the probabilities of known parameters", {
  d <- whole()$data
  # first: a = (1, 0), so theta2 does not matter.
  expect_equal(surface_prob(d, "first", 0, -3), .5, tolerance = 1e-6)
  expect_equal(surface_prob(d, "first", 0, 4), .5, tolerance = 1e-6)
  expect_equal(surface_prob(d, "first", 2, -4), .8807971, tolerance = 1e-6)
  # both: a = (1, 1).
  expect_equal(surface_prob(d, "both", 1, -1), .5, tolerance = 1e-6)
  expect_equal(surface_prob(d, "both", 1, 1), .8807971, tolerance = 1e-6)
  expect_equal(surface_prob(d, "both", -2, 0), .1192029, tolerance = 1e-6)
  # neg: a = (.5, -1), d = 1. At (0, 0): logistic(1); at (2, 2): logistic(0);
  # at (0, 3): logistic(-2).
  expect_equal(surface_prob(d, "neg", 0, 0), .7310586, tolerance = 1e-6)
  expect_equal(surface_prob(d, "neg", 2, 2), .5, tolerance = 1e-6)
  expect_equal(surface_prob(d, "neg", 0, 3), .1192029, tolerance = 1e-6)
})

test_that("polytomous items get one surface per category", {
  p <- whole(items = "G")
  d <- p$data
  expect_equal(levels(d$panel), c("G: 1", "G: 2", "G: 3", "G: 4"))
  # At (0, 0) the cumulative probabilities are logistic(2, 0, -2), so the
  # categories have .1192, .8808 - .5, .5 - .1192, .1192.
  expect_equal(vapply(levels(d$panel), function(k) surface_prob(d, k, 0, 0),
                      numeric(1), USE.NAMES = FALSE),
               c(.1192029, .3807971, .3807971, .1192029), tolerance = 1e-6)
  # At (2, -1) the linear part is 2 - 2 = 0 again: same probabilities.
  expect_equal(surface_prob(d, "G: 2", 2, -1), .3807971, tolerance = 1e-6)
  # Category probabilities sum to 1 at every corner of every cell.
  total <- tapply(d$prob, list(d$cell, d$theta1, d$theta2), sum)
  expect_equal(range(total, na.rm = TRUE), c(1, 1), tolerance = 1e-10)
})

test_that("dichotomous items get one surface, named after the item", {
  d <- whole()$data
  expect_equal(levels(d$panel),
               c("first", "both", "neg", "G: 1", "G: 2", "G: 3", "G: 4"))
  # Only the higher category of a dichotomous item is shown.
  expect_equal(unique(d$category[d$item == "both"]), "1")
})

test_that("an estimated model matches the closed-form surface everywhere", {
  m <- test_model("2dim")
  d <- itemSurfacePlot(m, theta_range = c(-3, 2), resolution = 5)$data
  pars <- mirt::coef(m, simplify = TRUE)$items
  expected <- ref_logistic(pars[as.character(d$item), "a1"] * d$theta1 +
                             pars[as.character(d$item), "a2"] * d$theta2 +
                             pars[as.character(d$item), "d"])
  expect_equal(d$prob, unname(expected), tolerance = 1e-8)
  expect_equal(range(d$theta1), c(-3, 2))
  expect_equal(range(d$theta2), c(-3, 2))
})

test_that("items are selected by index or name, in the order given", {
  m <- test_model("known_2dim")
  expect_equal(levels(itemSurfacePlot(m, items = c("neg", "first"))$data$panel),
               c("neg", "first"))
  expect_equal(levels(itemSurfacePlot(m, items = 2)$data$panel), "both")
  expect_error(itemSurfacePlot(m, items = "nope"), "Unknown item name")
  expect_error(itemSurfacePlot(m, items = 5), "between 1 and 4")
})

test_that("the mesh has resolution^2 cells of four corners per surface", {
  # 3 items, resolution 4: 3 * 16 cells * 4 corners.
  d <- itemSurfacePlot(test_model("known_3dim"), resolution = 4)$data
  expect_equal(nrow(d), 192)
  expect_equal(as.vector(table(d$panel)), c(64, 64, 64))
  expect_equal(length(unique(d$group)), 48)
  # Nodes are at -4, -2, 0, 2, 4: every cell spans one step of 2 on each axis
  # and has four different corners.
  spans <- function(v) tapply(v, list(d$panel, d$cell), function(x) diff(range(x)))
  expect_equal(unique(as.vector(spans(d$theta1))), 2)
  expect_equal(unique(as.vector(spans(d$theta2))), 2)
  corners <- tapply(paste(d$theta1, d$theta2), list(d$panel, d$cell),
                    function(x) length(unique(x)))
  expect_equal(unique(as.vector(corners)), 4)
  # The corners go around the cell: from each to the next (and from the last
  # back to the first) exactly one coordinate changes. Otherwise the polygon
  # would cross itself.
  around <- function(v) v != c(v[-1], v[1])
  by_cell <- tapply(seq_len(nrow(d)), list(d$panel, d$cell), function(r) {
    all(around(d$theta1[r]) + around(d$theta2[r]) == 1)
  })
  expect_true(all(by_cell))
  # A single cell is the smallest possible mesh.
  d1 <- itemSurfacePlot(test_model("known_3dim"), items = "u", resolution = 1)$data
  expect_equal(nrow(d1), 4)
  expect_equal(sort(d1$theta1), c(-4, -4, 4, 4))
})

test_that("a cell is colored by the mean probability of its corners", {
  # first (a = (1, 0)), resolution 4: the cell between theta1 = -2 and 0 has
  # corners with P = logistic(-2) and .5: mean (.1192029 + .5) / 2.
  p <- itemSurfacePlot(test_model("known_2dim"), items = "first", resolution = 4)
  d <- p$data
  lowest <- tapply(d$theta1, d$cell, min)
  rows <- d$cell == as.numeric(names(lowest)[at_theta(lowest, -2)][1])
  expect_equal(sort(unique(d$theta1[rows])), c(-2, 0))
  expect_equal(unique(d$height[rows]), .3096015, tolerance = 1e-6)
  expect_equal(rlang::as_label(find_layer(p, "GeomPolygon")$mapping$fill), "height")
  # The color scale covers probabilities from 0 to 1, whatever the item shows.
  expect_equal(p$scales$get_scales("fill")$limits, c(0, 1))
})

test_that("dims and fixed choose the plotted dimensions of larger models", {
  m <- test_model("known_3dim")
  # u: a = (1, 0, 2). Default: dimensions 1 and 2, the third held at 0.
  d <- itemSurfacePlot(m, items = "u", resolution = 8)$data
  expect_equal(surface_prob(d, "u", 0, 3), .5, tolerance = 1e-6)
  expect_equal(surface_prob(d, "u", 2, 3), .8807971, tolerance = 1e-6)
  # Third dimension held at 1: logistic(0 + 2 * 1).
  d <- itemSurfacePlot(m, items = "u", resolution = 8, fixed = 1)$data
  expect_equal(surface_prob(d, "u", 0, 3), .8807971, tolerance = 1e-6)
  # Dimensions 1 and 3: theta2 of the plot is the third dimension.
  d <- itemSurfacePlot(m, items = "u", resolution = 8, dims = c(1, 3))$data
  expect_equal(surface_prob(d, "u", 0, 1), .8807971, tolerance = 1e-6)
  expect_equal(surface_prob(d, "u", -2, 1), .5, tolerance = 1e-6)
  # Reversed: theta1 of the plot is the third dimension. logistic(2 * -1 + 1).
  d <- itemSurfacePlot(m, items = "u", resolution = 8, dims = c(3, 1))$data
  expect_equal(surface_prob(d, "u", -1, 1), .2689414, tolerance = 1e-6)
  # v depends on dimension 2 only, which is now the fixed one: logistic(-1).
  d <- itemSurfacePlot(m, items = "v", resolution = 8, dims = c(1, 3),
                       fixed = -1)$data
  expect_equal(unique(round(d$prob, 7)), .2689414)
})

test_that("the axis titles name the plotted dimensions", {
  titles <- function(p) find_layer_n(p, "GeomText", 2)$data$label
  expect_equal(titles(itemSurfacePlot(test_model("known_3dim"), items = "u")),
               c("theta[1]", "theta[2]", "P(theta)"))
  expect_equal(titles(itemSurfacePlot(test_model("known_3dim"), items = "u",
                                      dims = c(3, 1))),
               c("theta[3]", "theta[1]", "P(theta)"))
})

test_that("seen from above without rotation, the page shows the floor", {
  # elevation = 90 removes the height, azimuth = 0 the rotation: x is theta1
  # and y is theta2, measured from the middle of theta_range.
  d <- whole(azimuth = 0, elevation = 90)$data
  expect_equal(d$x, d$theta1, tolerance = 1e-10)
  expect_equal(d$y, d$theta2, tolerance = 1e-10)
  d <- itemSurfacePlot(test_model("known_2dim"), theta_range = c(-2, 6),
                       azimuth = 0, elevation = 90)$data
  expect_equal(d$x, d$theta1 - 2, tolerance = 1e-10)
  expect_equal(d$y, d$theta2 - 2, tolerance = 1e-10)
})

test_that("azimuth turns the floor counter-clockwise", {
  # A quarter turn moves the theta1 axis onto the page's y axis and the
  # theta2 axis onto its negative x axis.
  d <- whole(azimuth = 90, elevation = 90)$data
  expect_equal(d$x, -d$theta2, tolerance = 1e-10)
  expect_equal(d$y, d$theta1, tolerance = 1e-10)
  # A full turn changes nothing.
  expect_equal(whole(azimuth = 395)$data[c("x", "y")],
               whole(azimuth = 35)$data[c("x", "y")], tolerance = 1e-10)
})

test_that("seen from the side, the height on the page is the probability", {
  # elevation = 0: y is the probability times the height of the box, which is
  # .6 of the floor's width (8): P = 1 is drawn at 4.8, P = .5 at 2.4.
  d <- whole(azimuth = 0, elevation = 0)$data
  expect_equal(d$y, 4.8 * d$prob, tolerance = 1e-10)
  expect_equal(unique(round(d$y[d$panel == "first" & at_theta(d$theta1, 0)], 8)), 2.4)
  expect_equal(d$x, d$theta1, tolerance = 1e-10)
  # The height scales with the width of the floor: 12 wide, P = 1 at 7.2.
  d <- itemSurfacePlot(test_model("known_2dim"), items = "first",
                       theta_range = c(-6, 6), azimuth = 0, elevation = 0)$data
  expect_equal(d$y, 7.2 * d$prob, tolerance = 1e-10)
})

test_that("cells further from the viewer are drawn first", {
  # ggplot2 draws polygons in the order of `group`. Without rotation the
  # viewer looks along theta2, so cells with larger theta2 are further away.
  order_by_theta2 <- function(azimuth) {
    d <- whole(items = "first", azimuth = azimuth)$data
    back <- tapply(d$theta2, d$group, mean)
    stats::cor(as.numeric(names(back)), back, method = "spearman")
  }
  expect_lt(order_by_theta2(0), -.9)
  # Turned by half, the viewer looks from the other side.
  expect_gt(order_by_theta2(180), .9)
  # Strictly: at azimuth 0 no cell is drawn before one that lies behind it.
  d <- whole(items = "first", azimuth = 0)$data
  back <- tapply(d$theta2, d$group, mean)
  expect_true(all(diff(back[order(as.numeric(names(back)))]) <= 0))
  # Groups are not shared between panels: 7 surfaces * 64 cells.
  d <- whole()$data
  expect_equal(nrow(unique(d[c("panel", "group")])), 448)
  expect_equal(length(unique(d$group)), 448)
})

test_that("axis labels show the theta range and the probability scale", {
  p <- itemSurfacePlot(test_model("known_2dim"), items = "first",
                       theta_range = c(-2, 2))
  ticks <- find_layer(p, "GeomText")$data
  expect_equal(ticks$label[ticks$hjust == .5],
               rep(c("-2", "-1", "0", "1", "2"), 2))
  expect_equal(ticks$label[ticks$hjust == 1], c("0", "0.25", "0.5", "0.75", "1"))
  # Ticks never lie outside the range: whole numbers from -2 to 2 fit into
  # c(-2.5, 2.5), but -3 and 3 do not.
  p <- itemSurfacePlot(test_model("known_2dim"), items = "first",
                       theta_range = c(-2.5, 2.5))
  ticks <- find_layer(p, "GeomText")$data
  expect_equal(ticks$label[ticks$hjust == .5],
               rep(c("-2", "-1", "0", "1", "2"), 2))
})

test_that("axis labels stay clear of the surface at every angle", {
  for (azimuth in c(35, 100, 200, 290, -50)) {
    p <- whole(items = "both", azimuth = azimuth)
    ticks <- find_layer(p, "GeomText")$data
    floor <- find_layer_n(p, "GeomSegment", 2)$data
    # The probability axis is left of everything that is drawn.
    expect_true(all(ticks$x[ticks$hjust == 1] < min(p$data$x)),
                label = paste("probability labels at azimuth", azimuth))
    # The theta axes are the two floor edges that meet in the corner nearest
    # to the viewer. The floor is a square of half-width 4; turned by the
    # azimuth, its nearest corner is 4 * (|sin| + |cos|) in front of the
    # middle, which the default elevation of 25 degrees shows that far below
    # it, times sin(25).
    a <- azimuth * pi / 180
    nearest <- -4 * (abs(sin(a)) + abs(cos(a))) * sin(25 * pi / 180)
    expect_equal(min(floor$y, floor$yend), nearest, tolerance = 1e-8,
                 label = paste("front corner at azimuth", azimuth))
    expect_equal(sum(abs(c(floor$y, floor$yend) - nearest) < 1e-8), 2,
                 label = paste("edges meeting in the front corner at", azimuth))
    # Their labels are outside the floor, that is below the edge they belong
    # to. The ticks are symmetric around the middle of an edge, so on average
    # they must be lower than its midpoint. Labels and edges come in the same
    # order: theta1's axis first.
    theta <- ticks[ticks$hjust == .5, ]
    expect_equal(nrow(theta), 10)
    for (edge in 1:2) {
      expect_lt(mean(theta$y[(edge - 1) * 5 + 1:5]),
                (floor$y[edge] + floor$yend[edge]) / 2,
                label = paste("labels of theta axis", edge, "at azimuth", azimuth))
    }
  }
})

test_that("unidimensional models and other objects are rejected", {
  expect_error(itemSurfacePlot(test_model("2PL")), "at least two latent dimensions")
  expect_error(itemSurfacePlot(test_model("graded")), "tracePlot")
  expect_error(itemSurfacePlot(data.frame(x = 1)), "SingleGroupClass")
})

test_that("arguments are validated", {
  m <- test_model("known_2dim")
  expect_error(itemSurfacePlot(m, theta_range = c(3, -3)), "theta_range")
  expect_error(itemSurfacePlot(m, theta_range = 1), "theta_range")
  expect_error(itemSurfacePlot(m, dims = c(1, 1)), "two different whole numbers between 1 and 2")
  expect_error(itemSurfacePlot(m, dims = c(1, 3)), "`dims`")
  expect_error(itemSurfacePlot(m, dims = c(0, 1)), "`dims`")
  expect_error(itemSurfacePlot(m, dims = 1), "`dims`")
  expect_error(itemSurfacePlot(m, dims = c(1, 1.5)), "`dims`")
  expect_error(itemSurfacePlot(m, dims = c("a", "b")), "`dims`")
  expect_no_error(itemSurfacePlot(test_model("known_3dim"), dims = c(1, 3)))
  expect_error(itemSurfacePlot(m, fixed = c(0, 1)), "`fixed`")
  expect_error(itemSurfacePlot(m, fixed = NA_real_), "`fixed`")
  expect_error(itemSurfacePlot(m, azimuth = "left"), "`azimuth`")
  expect_error(itemSurfacePlot(m, elevation = 91), "between 0 and 90")
  expect_error(itemSurfacePlot(m, elevation = -1), "between 0 and 90")
  expect_no_error(itemSurfacePlot(m, elevation = 0))
  expect_no_error(itemSurfacePlot(m, elevation = 90))
  expect_error(itemSurfacePlot(m, resolution = 0), "`resolution`")
  expect_error(itemSurfacePlot(m, resolution = 2.5), "`resolution`")
  expect_error(itemSurfacePlot(m, resolution = c(5, 5)), "`resolution`")
})

test_that("the plot renders, with a title and the package theme", {
  p <- itemSurfacePlot(test_model("known_2dim"), title = "T")
  expect_s3_class(p, "ggplot")
  expect_equal(p$labels$title, "T")
  expect_equal(itemSurfacePlot(test_model("known_2dim"))$labels$title,
               "Item Characteristic Surfaces")
  expect_equal(p$theme$plot.title$face, "bold")
  expect_s3_class(p$facet, "FacetWrap")
  expect_renders(p)
  expect_renders(itemSurfacePlot(test_model("2dim")))
  expect_renders(itemSurfacePlot(test_model("known_3dim"), dims = c(2, 3),
                                 azimuth = 200, elevation = 90, resolution = 1))
  expect_renders(itemSurfacePlot(test_model("known_2dim"), elevation = 0))
})
