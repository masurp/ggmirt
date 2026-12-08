test_that("the magrittr pipe is re-exported", {
  expect_equal(c(1, 4) %>% sum(), 5)
})
