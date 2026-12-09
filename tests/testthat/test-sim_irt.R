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

test_that("responses follow the 2PL model for given abilities and difficulties", {
  # Hand calculation with a = 1 and cut = .5: a response is 1 if
  # logistic(ability - difficulty) > .5, i.e. if ability > difficulty.
  #   ability -1: below both difficulties (-.5, .5)  -> 0, 0
  #   ability  0: above -.5, below .5                -> 1, 0
  #   ability  1: above both                         -> 1, 1
  d <- sim_irt(n.obs = c(-1, 0, 1), n.items = c(-.5, .5), cut = .5)
  expect_equal(unname(as.matrix(d)), rbind(c(0, 0), c(1, 0), c(1, 1)))
})

test_that("cut is the probability above which an item is solved", {
  # Same persons and items, P = logistic(ability - difficulty):
  #   ability  0: logistic(.5)  = .62, logistic(-.5) = .38
  #   ability  1: logistic(1.5) = .82, logistic(.5)  = .62
  # With cut = .7 only the .82 counts as solved.
  d <- sim_irt(n.obs = c(-1, 0, 1), n.items = c(-.5, .5), cut = .7)
  expect_equal(unname(as.matrix(d)), rbind(c(0, 0), c(0, 0), c(1, 0)))
})

test_that("discrimination scales the distance between ability and difficulty", {
  # Ability .5, difficulty 0, cut = .7: logistic(a * .5) is .62 for a = 1
  # (not solved) and .82 for a = 3 (solved).
  d <- sim_irt(n.obs = c(.5, .5), n.items = c(0, 0), discrimination = c(1, 3),
               cut = .7)
  expect_equal(unname(as.matrix(d)), rbind(c(0, 1), c(0, 1)))
})

test_that("random responses recover the model probabilities", {
  # Known-truth simulation: 20000 persons with ability 0 and items with
  # difficulties -1, 0, 1 have P = logistic(1) = .731, .5, logistic(-1) = .269.
  # Tolerance: three standard errors of a proportion at its largest,
  # 3 * sqrt(.25 / 20000) = .0106.
  d <- sim_irt(n.obs = rep(0, 20000), n.items = c(-1, 0, 1), seed = 1)
  expect_equal(unname(colMeans(d)), c(.7310586, .5, .2689414), tolerance = .0106)
})

test_that("random responses reflect the discrimination", {
  # Ability .5 and difficulty 0: P = logistic(2 * .5) = .731 with a = 2, as
  # opposed to logistic(.5) = .622 with a = 1. Same tolerance as above.
  d <- sim_irt(n.obs = rep(.5, 20000), n.items = c(0, 0),
               discrimination = c(2, 1), seed = 1)
  expect_equal(unname(colMeans(d)), c(.7310586, .6224593), tolerance = .0106)
})

test_that("random responses differ between persons and items", {
  # A simulated data set that is constant cannot be used to fit a model.
  d <- sim_irt(200, 5, seed = 1)
  expect_true(all(vapply(d, function(x) length(unique(x)) == 2, logical(1))))
  expect_gt(nrow(unique(d)), 5)
})

test_that("the defaults give 100 persons and 10 items", {
  expect_equal(dim(sim_irt(seed = 1)), c(100, 10))
})
