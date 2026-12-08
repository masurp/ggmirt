test_that("check_model rejects non-mirt objects and multidimensional models", {
  expect_error(check_model(lm(dist ~ speed, cars)), "SingleGroupClass")
  expect_error(check_model(test_model("2dim")), "unidimensional")
  expect_silent(check_model(test_model("2dim"), unidimensional = FALSE))
})

test_that("theta_grid validates its input", {
  expect_equal(range(theta_grid(c(-2, 2))), c(-2, 2))
  expect_error(theta_grid(c(2, -2)), "increasing")
  expect_error(theta_grid(1), "increasing")
})

test_that("resolve_items accepts indices and names", {
  m <- test_model("graded")
  expect_equal(resolve_items(m, NULL), 1:4)
  expect_equal(resolve_items(m, c(3, 1)), c(3L, 1L))
  expect_equal(resolve_items(m, c("Work", "Comfort")), c(2L, 1L))
  expect_error(resolve_items(m, "Nope"), "Unknown item")
  expect_error(resolve_items(m, 9), "between 1 and 4")
})

test_that("trace probabilities sum to one per item and theta", {
  for (name in c(ordered_models, "nominal")) {
    d <- trace_data(test_model(name), theta_grid(c(-3, 3), by = .5))
    sums <- tapply(d$prob, list(d$item, d$theta), sum)
    expect_equal(as.vector(sums), rep(1, length(sums)), tolerance = 1e-8,
                 label = paste("probability sums for", name))
  }
})

test_that("trace_data labels categories with the observed response values", {
  d <- trace_data(test_model("mixed"), 0)
  expect_equal(as.character(d$category[d$item == "Comfort"]), c("1", "2", "3", "4"))
  expect_equal(as.character(d$category[d$item == "Item.1"]), c("0", "1"))
  expect_true(all(d$dichotomous[d$item == "Item.1"]))
  expect_equal(sum(d$top), 7)
})

test_that("trace_data and info_data keep real item names and requested order", {
  m <- test_model("2PL")
  expect_equal(levels(trace_data(m, 0, items = c(5, 2))$item), c("Item.5", "Item.2"))
  expect_equal(levels(info_data(m, 0, items = c(5, 2))$item), c("Item.5", "Item.2"))
})

test_that("item information sums to test information", {
  for (name in ordered_models) {
    m <- test_model(name)
    theta <- theta_grid(c(-2, 2), by = .5)
    d <- info_data(m, theta)
    expect_equal(as.vector(tapply(d$info, d$theta, sum)),
                 as.vector(mirt::testinfo(m, matrix(theta))),
                 tolerance = 1e-8, label = paste("information for", name))
  }
})

test_that("location_data returns thresholds and explains unsupported models", {
  expect_setequal(unique(location_data(test_model("2PL"))$parameter), "b")
  expect_setequal(unique(location_data(test_model("graded"))$parameter),
                  c("b1", "b2", "b3"))
  expect_setequal(unique(location_data(test_model("mixed"))$parameter),
                  c("b", "b1", "b2", "b3"))
  expect_error(location_data(test_model("nominal")), "no item location")
})

test_that("widen_theta_range widens outward to whole numbers only when needed", {
  expect_equal(widen_theta_range(c(-4, 4), c(-2, 3)), c(-4, 4))
  expect_equal(widen_theta_range(c(-4, 4), c(-4.67, 1)), c(-5, 4))
  expect_equal(widen_theta_range(c(-4, 4), c(-1, 5.2)), c(-4, 6))
  expect_equal(widen_theta_range(c(-2.5, 2.5), c(-2.6, 2.6)), c(-3, 3))
  expect_equal(widen_theta_range(c(-4, 4), numeric(0)), c(-4, 4))
  expect_equal(widen_theta_range(c(-4, 4), c(NA, -5.5, Inf)), c(-6, 4))
})

test_that("widen_theta_range stops at +/-6 but keeps wider user ranges", {
  expect_equal(widen_theta_range(c(-4, 4), c(-1, 13.2)), c(-4, 6))
  expect_equal(widen_theta_range(c(-4, 4), c(-20, 1)), c(-6, 4))
  expect_equal(widen_theta_range(c(-8, 8), c(-20, 13.2)), c(-8, 8))
  expect_equal(widen_theta_range(c(-4, 4), c(-5.5, 5.5), cap = 5), c(-5, 5))
})
