# Not run on CRAN to keep its check time short (this file fits or scores
# several models). It runs locally and on GitHub Actions.
testthat::skip_on_cran()

# Multiple-group models in the plots of curves, locations and persons. Expected
# values come from the parameters of known_groups (helper-models.R).

at0 <- function(d, column) d[at_theta(d[[column]], 0), ]

test_that("trace lines are drawn per group with the parameters of that group", {
  # P = logistic(a theta + d) at theta = 2:
  #   same   R, F: logistic(2) = .8807971
  #   shift  R: logistic(2) = .8807971    F: logistic(1) = .7310586
  #   cross  R: logistic(4) = .9820138    F: logistic(1) = .7310586
  d <- tracePlot(test_model("known_groups"))$data
  x <- d[at_theta(d$theta, 2), ]
  value <- function(g) x$prob[x$group == g][match(c("same", "shift", "cross"),
                                                  x$item[x$group == g])]
  expect_equal(value("R"), c(.8807971, .8807971, .9820138), tolerance = 1e-6)
  expect_equal(value("F"), c(.8807971, .7310586, .7310586), tolerance = 1e-6)
  expect_equal(levels(d$group), c("R", "F"))
})

test_that("test curves are computed per group", {
  # At theta = 0. R: all P = .5, so score 1.5 and information
  #   (1 + 1 + 4) / 4 = 1.5; variance 1, so reliability 1.5 / 2.5 = .6.
  # F: P = .5, logistic(-1) = .2689414, .5, so score 1.2689414 and information
  #   .25 + .1966119 + .25 * .25 = .5091119; variance 2.25, so reliability
  #   .5091119 / (.5091119 + 1 / 2.25) = .5339086.
  m <- test_model("known_groups")
  score <- at0(scaleCharPlot(m)$data, "theta")
  expect_equal(score$score, c(1.5, 1.2689414), tolerance = 1e-6)
  info <- at0(testInfoPlot(m)$data, "Theta")
  expect_equal(info$value[info$key == "Information"], c(1.5, .5091119), tolerance = 1e-6)
  expect_equal(info$value[info$key == "Standard error"],
               1 / sqrt(c(1.5, .5091119)), tolerance = 1e-6)
  rel <- at0(conRelPlot(m)$data, "theta")
  expect_equal(rel$rxx, c(.6, .5339086), tolerance = 1e-6)
  item <- at0(itemInfoPlot(m, items = "cross")$data, "theta")
  expect_equal(item$info, c(1, .0625), tolerance = 1e-6)
})

test_that("item locations are shown per group", {
  # b = -d / a: 0 everywhere, except for shift in F: 1.
  d <- itemDist(test_model("known_groups"))$data
  expect_equal(nrow(d), 6)
  expect_equal(d$value[d$item == "shift"][order(d$group[d$item == "shift"])], c(0, 1))
  expect_equal(d$value[d$item != "shift"], rep(0, 4))
})

test_that("groups of dichotomous items are separated vertically in itemDist", {
  # Spec: both groups in one panel, each in its own color, the first group
  # above the second within the row of an item.
  p <- itemDist(test_model("known_groups"))
  expect_s3_class(p$facet, "FacetNull")
  drawn <- ggplot2::layer_data(p)
  expect_length(unique(drawn$colour), 2)
  same <- match("same", levels(p$data$item))
  y <- drawn$y[round(drawn$y) == same]
  expect_length(y, 2)
  expect_equal(mean(y), same)
  expect_gt(drawn$y[p$data$item == "same" & p$data$group == "R"],
            drawn$y[p$data$item == "same" & p$data$group == "F"])
})

test_that("groups of polytomous items get their own panel in itemDist", {
  p <- itemDist(test_model("groups_graded"))
  expect_s3_class(p$facet, "FacetWrap")
  # 4 items x 3 thresholds per group.
  expect_equal(as.vector(table(p$data$group)), c(12, 12))
})

test_that("color or line type distinguishes the groups", {
  dich <- test_model("known_groups")
  poly <- test_model("groups_graded")
  colour <- function(p) rlang::as_label(p$mapping$colour)
  linetype <- function(p) find_layer(p, "GeomLine")$mapping$linetype
  expect_equal(colour(tracePlot(dich)), "group")
  expect_null(linetype(tracePlot(dich)))
  expect_equal(colour(tracePlot(poly)), "category")
  expect_equal(rlang::as_label(linetype(tracePlot(poly))), "group")
  expect_equal(colour(tracePlot(dich, facet = FALSE)), "item")
  expect_equal(rlang::as_label(linetype(tracePlot(dich, facet = FALSE))), "group")
  expect_equal(colour(itemInfoPlot(dich, facet = TRUE)), "group")
  expect_equal(colour(testInfoPlot(dich)), "group")
})

test_that("each group, item and category is one line", {
  # Silent wrongness: without grouping, lines of both groups would be joined.
  count <- function(p) {
    d <- ggplot2::layer_data(p)
    nrow(unique(d[c("PANEL", "group")]))
  }
  # 3 items x 2 groups; 4 items x 4 categories x 2 groups.
  expect_equal(count(tracePlot(test_model("known_groups"))), 6)
  expect_equal(count(tracePlot(test_model("known_groups"), facet = FALSE)), 6)
  expect_equal(count(tracePlot(test_model("groups_graded"))), 32)
  expect_equal(count(itemInfoPlot(test_model("known_groups"))), 6)
})

test_that("personDist shows the persons of each group", {
  # Invariant: the EAP estimates of a group in a model without any equality
  # constraint are those of that group alone, integrated here independently.
  # Tolerance: the numerical integrations differ slightly.
  m <- test_model("groups_free")
  p <- personDist(m)
  pars <- mirt::coef(m, simplify = TRUE)$old$items
  eap <- ref_eap(group_data()[1:600, ], pars[, "a1"], pars[, "d"])
  expect_equal(p$data$value[p$data$group == "old"], eap, tolerance = 1e-4)
  expect_s3_class(p$facet, "FacetWrap")
})

# Fit statistics ------------------------------------------------------------------

# Infit, outfit and their standardized versions per group from their definitions.
ref_group_fit <- function(m, g, rows) {
  X <- group_data()[rows, ]
  pars <- mirt::coef(m, simplify = TRUE)[[g]]$items
  theta <- ref_eap(X, pars[, "a1"], pars[, "d"])
  P <- vapply(1:6, function(j) ref_dich(theta, pars[j, "a1"], pars[j, "d"])$prob[, 2],
              numeric(length(theta)))
  ref_fit(X, P)
}

test_that("infit and outfit are computed per group", {
  m <- test_model("groups_free")
  d <- itemfitPlot(m)$data
  for (g in c("old", "new")) {
    ref <- ref_group_fit(m, g, if (g == "old") 1:600 else 601:1200)
    x <- d[d$group == g, ]
    expect_equal(x$value[x$key == "infit"], unname(ref$item_infit), tolerance = 1e-3)
    expect_equal(x$value[x$key == "outfit"], unname(ref$item_outfit), tolerance = 1e-3)
  }
})

test_that("person fit is assigned to the right group", {
  m <- test_model("groups_free")
  d <- personfitPlot(m, std = FALSE)$data
  ref <- ref_group_fit(m, "new", 601:1200)
  x <- d[d$group == "new", ]
  expect_equal(x$value[x$key == "infit"], unname(ref$person_infit), tolerance = 1e-3)
})

# mirt::extract.group() leads to wrong fit statistics in two situations (see
# check_extracted_group()). Each test first makes sure that the problem still
# exists, so that the guard can be removed once mirt fixes it. Correct values
# come from the full model, whose statistics are checked above.

test_that("extracted groups are rejected for fit if the lowest category is not 0", {
  m <- test_model("groups_graded")  # scored 1-4
  g <- mirt::extract.group(m, "A")
  full <- itemfitPlot(m)$data
  full <- full$value[full$group == "A" & full$key == "infit"]
  expect_gt(max(abs(mirt::itemfit(g, "infit")$infit - full)), 1)

  expect_error(itemfitPlot(g), "Pass the full multiple-group model")
  expect_error(itemfitPlot(g, "X2"), "Pass the full multiple-group model")
  expect_error(personfitPlot(g), "Pass the full multiple-group model")
  # S-X2 is not affected.
  sx2 <- itemfitPlot(m, "S_X2")$data
  expect_equal(itemfitPlot(g, "S_X2")$data$value, sx2$value[sx2$group == "A"],
               tolerance = 1e-3)
})

test_that("extracted groups with items scored from 0 keep working", {
  m <- test_model("groups_free")
  g <- mirt::extract.group(m, "old")
  ref <- ref_group_fit(m, "old", 1:600)
  x <- itemfitPlot(g)$data
  expect_equal(x$value[x$key == "infit"], unname(ref$item_infit), tolerance = 1e-3)
  expect_renders(personfitPlot(g))
  # Curves are those of the group in the full model.
  curves <- tracePlot(m)$data
  expect_equal(tracePlot(g)$data$prob, curves$prob[curves$group == "old"],
               tolerance = 1e-10)
})

test_that("extracted groups are rejected for LD, but not for Q3", {
  m <- test_model("groups_free")
  g <- mirt::extract.group(m, "old")
  ld <- mirt::residuals(g, type = "LD", verbose = FALSE)
  # A standardized value cannot exceed 1.
  expect_gt(max(abs(ld[upper.tri(ld)])), 1)
  expect_error(localDepPlot(g, type = "LD"), "Pass the full multiple-group model")
  full <- localDepPlot(m)$data
  expect_equal(localDepPlot(g)$data$value, full$value[full$group == "old"],
               tolerance = 1e-3)
})

test_that("observed proportions of an extracted group equal those in the full model", {
  # Also for items scored from 1, whose fit statistics mirt gets wrong.
  m <- test_model("groups_graded")
  full <- empirical_data(m)
  expect_equal(empirical_data(mirt::extract.group(m, "A"))$prob,
               full$prob[full$group == "A"], tolerance = 1e-8)
})

test_that("fit plots have one panel per group and statistic", {
  panels <- function(p) nrow(ggplot2::ggplot_build(p)$layout$layout)
  m <- test_model("groups")
  expect_equal(panels(personfitPlot(m)), 4)
  expect_equal(panels(itemfitPlot(m)), 4)
  expect_equal(panels(itemfitPlot(m, "S_X2")), 2)
  expect_equal(panels(localDepPlot(m)), 2)
})
