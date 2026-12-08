test_that("returns a tibble of 0/1 responses with V1, V2, ... columns", {
  d <- sim_irt(50, 6, seed = 1)
  expect_s3_class(d, "tbl_df")
  expect_equal(dim(d), c(50, 6))
  expect_named(d, paste0("V", 1:6))
  expect_true(all(unlist(d) %in% c(0, 1)))
})

test_that("seed makes the simulation reproducible", {
  expect_equal(sim_irt(50, 6, seed = 1), sim_irt(50, 6, seed = 1))
  expect_false(identical(sim_irt(50, 6, seed = 1), sim_irt(50, 6, seed = 2)))
})

test_that("difficulties and abilities can be given as vectors", {
  # Very easy items for very able persons: everyone solves everything.
  d <- sim_irt(n.obs = rep(5, 20), n.items = rep(-5, 3), cut = .5)
  expect_equal(dim(d), c(20, 3))
  expect_true(all(unlist(d) == 1))
})

test_that("a numeric cut gives deterministic responses", {
  d1 <- sim_irt(30, 4, seed = 1, cut = .5)
  d2 <- sim_irt(30, 4, seed = 1, cut = .5)
  expect_equal(d1, d2)
  expect_true(all(unlist(d1) %in% c(0, 1)))
})

test_that("discriminations can be given as a vector", {
  d <- sim_irt(n.obs = c(-1, 1), n.items = c(0, 0), discrimination = c(50, 50),
               cut = .5)
  expect_equal(unname(unlist(d[1, ])), c(0, 0))
  expect_equal(unname(unlist(d[2, ])), c(1, 1))
})
