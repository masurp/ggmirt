test_that("standardized statistics are flagged outside +/-1.96", {
  m <- test_model("2PL")
  p <- personfitPlot(m)
  fit <- mirt::personfit(m)
  expect_setequal(unique(p$data$key), c("z.infit", "z.outfit"))
  expect_equal(p$data$value[p$data$key == "z.infit"], fit$z.infit)
  expect_equal(p$data$misfit, abs(p$data$value) > 1.96)
})

test_that("mean-square statistics are flagged outside 0.5-1.5", {
  p <- personfitPlot(test_model("2PL"), std = FALSE)
  expect_setequal(unique(p$data$key), c("infit", "outfit"))
  expect_equal(p$data$misfit, p$data$value < .5 | p$data$value > 1.5)
})

test_that("misfitting persons are red and others grey, with a legend", {
  p <- personfitPlot(test_model("2PL"))
  fills <- unique(ggplot2::layer_data(p)$fill)
  expect_true(all(fills %in% c(ggmirt_colors$neutral, ggmirt_colors$critical)))
  # Color is not the only cue: the legend names both groups.
  expect_equal(p$theme$legend.position, "top")
  expect_equal(p$scales$get_scales("fill")$labels[["TRUE"]], "Misfit")
})

test_that("no histogram bin straddles a cut-off (regression)", {
  for (std in c(TRUE, FALSE)) {
    for (name in c("2PL", "graded")) {
      p <- personfitPlot(test_model(name), std = std)
      cutoffs <- if (std) c(-1.96, 1.96) else c(.5, 1.5)
      bins <- ggplot2::layer_data(p, 1)
      for (cut in cutoffs) {
        straddles <- bins$xmin < cut - 1e-9 & bins$xmax > cut + 1e-9
        expect_false(any(straddles), label = paste(name, "std =", std, "cut", cut))
      }
      # Each non-empty bin is entirely red or entirely grey.
      filled <- bins[bins$count > 0, ]
      expect_equal(nrow(unique(filled[, c("xmin", "fill")])),
                   length(unique(filled$xmin)))
    }
  }
})
