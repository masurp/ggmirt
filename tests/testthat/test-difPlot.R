# Not run on CRAN to keep its check time short (this file fits or scores
# several models). It runs locally and on GitHub Actions.
testthat::skip_on_cran()

effect <- function(p, key, item) {
  d <- p$data
  d$value[d$key == key][match(item, d$item[d$key == key])]
}

test_that("effect sizes of known parameters follow Meade (2010)", {
  # known_groups: the focal group F has 8 persons, one per response pattern.
  # Their theta (EAP, prior N(0.5, 1.5^2)) is integrated independently: shifting
  # and rescaling the prior of ref_eap() to mean 0 changes d to d + 0.5 a.
  a <- c(1, 1, .5)
  d <- c(0, -1, 0)
  X <- expand.grid(same = 0:1, shift = 0:1, cross = 0:1)
  theta <- .5 + ref_eap(X, a, d + .5 * a, sd = 1.5)
  focal <- cbind(ref_logistic(theta), ref_logistic(theta - 1), ref_logistic(.5 * theta))
  other <- cbind(ref_logistic(theta), ref_logistic(theta), ref_logistic(2 * theta))
  difference <- focal - other
  pooled <- sqrt((apply(focal, 2, var) + apply(other, 2, var)) / 2)

  # Tolerance: the EAP quadrature of mirt is accurate to about 2e-3 here.
  p <- difPlot(test_model("known_groups"), effect_size = c("SIDS", "UIDS", "ESSD"))
  items <- c("same", "shift", "cross")
  expect_equal(effect(p, "SIDS", items), colMeans(difference), tolerance = 1e-3)
  expect_equal(effect(p, "UIDS", items), colMeans(abs(difference)), tolerance = 1e-3)
  expect_equal(effect(p, "ESSD", items), colMeans(difference) / pooled, tolerance = 1e-3)
  # By construction: no DIF, uniform DIF against F, non-uniform DIF.
  expect_equal(effect(p, "UIDS", "same"), 0)
  expect_equal(effect(p, "UIDS", "shift"), -effect(p, "SIDS", "shift"))
  expect_lt(effect(p, "SIDS", "shift"), 0)
  expect_gt(effect(p, "UIDS", "cross"), abs(effect(p, "SIDS", "cross")) + .05)
})

test_that("effect sizes match mirt::empirical_ES()", {
  # Independent implementation, not used by the package. It always takes the
  # first group as the reference, as difPlot() does by default.
  for (name in c("groups", "groups_graded")) {
    m <- test_model(name)
    ref <- mirt::empirical_ES(m)
    p <- difPlot(m, effect_size = c("SIDS", "UIDS", "ESSD"))
    for (key in c("SIDS", "UIDS", "ESSD")) {
      # ESSD of anchor items is 0 / sd = 0 in both.
      expect_equal(effect(p, key, rownames(ref)), ref[[key]], tolerance = 1e-6,
                   label = paste(name, key))
    }
  }
})

test_that("the item with simulated DIF stands out", {
  # Known truth: only item 5 differs; it is harder in "new", the second half
  # of the data. With reference "old", its signed difference is negative.
  p <- difPlot(test_model("groups"), reference = "old")
  uids <- effect(p, "UIDS", paste0("Item_", 1:6))
  expect_equal(which.max(uids), 5)
  expect_lt(effect(p, "SIDS", "Item_5"), -.1)
  # Anchors have the same parameters in both groups.
  expect_equal(uids[1:2], c(0, 0))
})

test_that("every other group is compared with the reference", {
  m <- test_model("groups3")
  p <- difPlot(m)
  expect_equal(levels(p$data$focal), c("B", "C"))
  expect_equal(rlang::as_label(p$mapping$colour), "focal")
  # 6 items x 2 focal groups x 2 effect sizes.
  expect_equal(nrow(p$data), 24)
  expect_equal(levels(difPlot(m, reference = "B")$data$focal), c("A", "C"))
})

test_that("items are selected and listed from top to bottom", {
  p <- difPlot(test_model("groups"), items = c(5, 3))
  expect_equal(levels(p$data$item), c("Item_3", "Item_5"))
  expect_error(difPlot(test_model("groups"), items = "nope"), "Unknown item")
})

test_that("ESSD shows only the benchmarks near the data", {
  # Spec: .2, .5, .8, but not those beyond the largest effect (.2 always).
  p <- difPlot(test_model("groups_free"), effect_size = "ESSD") |>
    suppressWarnings()
  lines <- find_layer(p, "GeomVline")$data$value
  largest <- max(abs(p$data$value))
  expected <- c(.2, .5, .8)[c(TRUE, c(.5, .8) <= largest)]
  expect_equal(sort(lines), sort(c(-expected, expected)))
})

test_that("a model that does not link the groups gives a warning", {
  expect_warning(difPlot(test_model("groups_free")), "latent means are fixed")
  expect_no_warning(difPlot(test_model("groups")))
  # Nothing is estimated here, but the fixed means differ (0 and 0.5).
  expect_no_warning(difPlot(test_model("known_groups")))
})

test_that("invalid input gives a clear error", {
  m <- test_model("groups")
  expect_error(difPlot(test_model("2PL")), "multipleGroup", fixed = TRUE)
  expect_error(difPlot(data.frame()), "multipleGroup", fixed = TRUE)
  expect_error(difPlot(m, effect_size = "d"), "`effect_size` must contain")
  expect_error(difPlot(m, effect_size = character()), "`effect_size` must contain")
  expect_error(difPlot(m, reference = "x"), "one of the groups of the model: new, old")
})
