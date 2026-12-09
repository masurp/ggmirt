test_that("each model gets its own information curve, in the order given", {
  # known_flat has I(0) = 4 (see helper-models.R). known_dich at theta = 0,
  # by hand (information derived per item in test-helpers.R style):
  #   easy:  P = logistic(1) = .7310586,     1 * P(1 - P)        = .1966119
  #   mid:   P = .5,                         4 * .25             = 1
  #   hard:  P = logistic(-.75) = .3208213,  .25 * P(1 - P)      = .0544738
  #   guess: P = .2 + .8 * .3208213 = .4566570,
  #          2.25 * (P - .2)^2 (1 - P) / (.64 P)                 = .2755453
  # Sum: 1.5266310.
  flat <- test_model("known_flat")
  dich <- test_model("known_dich")
  at_zero <- function(p) {
    d <- p$data[at_theta(p$data$Theta, 0), ]
    stats::setNames(d$value, d$model)
  }
  expect_equal(at_zero(testInfoCompare(flat, dich)),
               c(flat = 4, dich = 1.5266310), tolerance = 1e-6)
  # Swapping the arguments swaps the curves.
  expect_equal(at_zero(testInfoCompare(dich, flat)),
               c(dich = 1.5266310, flat = 4), tolerance = 1e-6)
})

test_that("information curves match the closed-form information of both models", {
  m1 <- test_model("2PL")
  m2 <- test_model("Rasch")
  p <- testInfoCompare(m1, m2, theta_range = c(-1, 1))
  theta <- unique(p$data$Theta)
  expect_equal(p$data$value[p$data$model == "m1"],
               rowSums(ref_model(m1, theta)$info), tolerance = 1e-8)
  expect_equal(p$data$value[p$data$model == "m2"],
               rowSums(ref_model(m2, theta)$info), tolerance = 1e-8)
  # 201 grid points per model.
  expect_equal(nrow(p$data), 402)
})

test_that("models are labelled by their expressions or by labels", {
  mod_a <- test_model("2PL")
  mod_b <- test_model("Rasch")
  expect_equal(levels(testInfoCompare(mod_a, mod_b)$data$model),
               c("mod_a", "mod_b"))
  expect_equal(levels(testInfoCompare(mod_a, mod_b, labels = c("A", "B"))$data$model),
               c("A", "B"))
})

test_that("identical labels are made unique", {
  m <- test_model("2PL")
  expect_equal(levels(testInfoCompare(m, m)$data$model), c("m 1", "m 2"))
  expect_equal(levels(testInfoCompare(m, m, labels = c("X", "X"))$data$model),
               c("X 1", "X 2"))
})

test_that("labels must have length 2", {
  m <- test_model("2PL")
  expect_error(testInfoCompare(m, m, labels = "x"), "length 2")
  expect_error(testInfoCompare(m, m, labels = c("a", "b", "c")),
               "`labels` must have length 2.", fixed = TRUE)
  expect_error(testInfoCompare(m, m, labels = character(0)),
               "`labels` must have length 2.", fixed = TRUE)
})

test_that("errors name the offending argument", {
  expect_error(testInfoCompare(test_model("2PL"), test_model("2dim")), "model2")
  expect_error(testInfoCompare(test_model("2dim"), test_model("2PL")), "model1")
  expect_error(testInfoCompare(test_model("2PL"), "no model"),
               "`model2` must be a model fitted with", fixed = TRUE)
})

test_that("areas are filled in the line colors unless fill = FALSE", {
  m1 <- test_model("2PL")
  m2 <- test_model("Rasch")
  p <- testInfoCompare(m1, m2)
  expect_false(is.null(find_layer(p, "GeomArea")))
  expect_setequal(unique(ggplot2::layer_data(p, 1)$fill), ggmirt_categorical[1:2])
  expect_renders(p)

  p <- testInfoCompare(m1, m2, fill = FALSE)
  expect_false(any(vapply(p$layers, function(l) inherits(l$geom, "GeomArea"),
                          logical(1))))
})

test_that("areas are not stacked on top of each other", {
  # Silent wrongness: geom_area() stacks by default, which would draw the
  # second area at the sum of both curves. Each area must end at its own curve.
  flat <- test_model("known_flat")
  dich <- test_model("known_dich")
  areas <- ggplot2::layer_data(testInfoCompare(flat, dich), 1)
  top <- tapply(areas$y[at_theta(areas$x, 0)], areas$group[at_theta(areas$x, 0)], max)
  expect_equal(sort(as.vector(top)), c(1.5266310, 4), tolerance = 1e-6)
})

test_that("title and subtitle can be set", {
  m <- test_model("2PL")
  p <- testInfoCompare(m, m, title = "T", subtitle = "S")
  expect_equal(p$labels$title, "T")
  expect_equal(p$labels$subtitle, "S")
})
