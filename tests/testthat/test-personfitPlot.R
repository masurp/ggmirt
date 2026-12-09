# Reference person fit for known_dich: EAP estimates, model probabilities and
# fit statistics, all from the parameters in helper-models.R via the formulas
# in helper-reference.R.
known_dich_personfit <- function() {
  X <- as.matrix(expand.grid(easy = 0:1, mid = 0:1, hard = 0:1, guess = 0:1))
  pars <- known_dich_pars
  theta <- ref_eap(X, pars$a, -pars$a * pars$b, pars$g)
  P <- vapply(seq_len(nrow(pars)), function(j) {
    ref_dich(theta, pars$a[j], -pars$a[j] * pars$b[j], pars$g[j])$prob[, 2]
  }, numeric(length(theta)))
  ref_fit(X, P)
}

test_that("mean-square fit follows its definition for known parameters", {
  # Tolerance 1e-4: the reference integrates the EAP estimates on a finer
  # grid than mirt's quadrature.
  ref <- known_dich_personfit()
  p <- personfitPlot(test_model("known_dich"), std = FALSE)
  expect_equal(p$data$value[p$data$key == "infit"], unname(ref$person_infit),
               tolerance = 1e-4)
  expect_equal(p$data$value[p$data$key == "outfit"], unname(ref$person_outfit),
               tolerance = 1e-4)
  # 16 persons x 2 statistics.
  expect_equal(nrow(p$data), 32)
})

test_that("standardized fit follows its definition for known parameters", {
  ref <- known_dich_personfit()
  p <- personfitPlot(test_model("known_dich"))
  expect_equal(p$data$value[p$data$key == "z.infit"], unname(ref$person_z_infit),
               tolerance = 1e-4)
  expect_equal(p$data$value[p$data$key == "z.outfit"], unname(ref$person_z_outfit),
               tolerance = 1e-4)
})

test_that("standardized statistics are flagged outside +/-1.96", {
  m <- test_model("2PL")
  p <- personfitPlot(m)
  expect_setequal(unique(p$data$key), c("z.infit", "z.outfit"))
  # Spec: a person misfits if the statistic lies outside -1.96 to 1.96.
  expect_true(all(abs(p$data$value[p$data$misfit]) > 1.96))
  expect_true(all(abs(p$data$value[!p$data$misfit]) <= 1.96))
  # Most persons fit.
  expect_true(any(p$data$value[p$data$misfit] > 1.96))
  expect_gt(sum(!p$data$misfit), sum(p$data$misfit))
  # One row per person (1000 in LSAT7) and statistic.
  expect_equal(as.vector(table(p$data$key)), c(1000, 1000))

  # LSAT7 has no person below -1.96; the 14-item model has persons in both
  # tails, and both are flagged.
  d <- personfitPlot(test_model("many"))$data
  expect_true(any(d$value < -1.96))
  expect_true(any(d$value > 1.96))
  expect_true(all(abs(d$value[d$misfit]) > 1.96))
  expect_true(all(abs(d$value[!d$misfit]) <= 1.96))
})

test_that("mean-square statistics are flagged outside 0.5-1.5", {
  p <- personfitPlot(test_model("2PL"), std = FALSE)
  expect_setequal(unique(p$data$key), c("infit", "outfit"))
  flagged <- p$data$value[p$data$misfit]
  kept <- p$data$value[!p$data$misfit]
  expect_true(all(flagged < .5 | flagged > 1.5))
  expect_true(all(kept >= .5 & kept <= 1.5))
  expect_true(any(flagged < .5))
  expect_true(any(flagged > 1.5))
})

test_that("the cut-offs are drawn where persons are flagged", {
  lines <- function(p) {
    sort(unname(unlist(lapply(p$layers, function(l) {
      if (inherits(l$geom, "GeomVline")) l$data$xintercept
    }))))
  }
  expect_equal(lines(personfitPlot(test_model("2PL"))), c(-1.96, 0, 1.96))
  expect_equal(lines(personfitPlot(test_model("2PL"), std = FALSE)), c(.5, 1, 1.5))
})

test_that("misfitting persons are red and others grey, with a legend", {
  p <- personfitPlot(test_model("2PL"))
  fills <- unique(ggplot2::layer_data(p)$fill)
  expect_true(all(fills %in% c(ggmirt_colors$neutral, ggmirt_colors$critical)))
  # The color follows the flag: red bars are the misfitting persons.
  bars <- ggplot2::layer_data(p)
  expect_equal(sum(bars$count[bars$fill == ggmirt_colors$critical]),
               sum(p$data$misfit))
  expect_equal(sum(bars$count), nrow(p$data))
  # Color is not the only cue: the legend names both groups.
  expect_equal(p$theme$legend.position, "top")
  expect_equal(p$scales$get_scales("fill")$labels[["TRUE"]], "Misfit")
  expect_equal(p$scales$get_scales("fill")$labels[["FALSE"]], "Within -1.96 to 1.96")
  expect_equal(personfitPlot(test_model("2PL"), std = FALSE)$scales$
                 get_scales("fill")$labels[["FALSE"]], "Within 0.5 to 1.5")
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
