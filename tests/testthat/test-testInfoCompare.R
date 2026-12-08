test_that("information curves match mirt::testinfo for both models", {
  m1 <- test_model("2PL")
  m2 <- test_model("Rasch")
  p <- testInfoCompare(m1, m2, theta_range = c(-1, 1))
  theta <- unique(p$data$Theta)
  expect_equal(p$data$value[p$data$model == "m1"],
               as.vector(mirt::testinfo(m1, matrix(theta))))
  expect_equal(p$data$value[p$data$model == "m2"],
               as.vector(mirt::testinfo(m2, matrix(theta))))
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
})

test_that("labels must have length 2", {
  m <- test_model("2PL")
  expect_error(testInfoCompare(m, m, labels = "x"), "length 2")
})

test_that("errors name the offending argument", {
  expect_error(testInfoCompare(test_model("2PL"), test_model("2dim")), "model2")
})
