test_that("expected scores match mirt::expected.test", {
  for (name in c("2PL", "graded", "mixed")) {
    m <- test_model(name)
    p <- scaleCharPlot(m, theta_range = c(-2, 2))
    expect_equal(p$data$score,
                 as.vector(mirt::expected.test(m, matrix(p$data$theta))))
  }
})

test_that("expected score increases with theta and stays within the scale range", {
  m <- test_model("graded")
  d <- scaleCharPlot(m, theta_range = c(-6, 6))$data
  expect_true(all(diff(d$score) > 0))
  # Science items are scored 1-4, so sum scores range from 4 to 16.
  expect_true(all(d$score > 4 & d$score < 16))
})

test_that("color sets the line color", {
  p <- scaleCharPlot(test_model("2PL"), color = "blue")
  expect_equal(p$layers[[1]]$aes_params$colour, "blue")
})
