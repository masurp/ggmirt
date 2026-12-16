# Fitted models shared by all tests. Fitting is done once per test run and
# cached, since several test files use the same models.

.model_cache <- new.env(parent = emptyenv())

fit_quiet <- function(...) {
  suppressWarnings(suppressMessages(mirt::mirt(..., verbose = FALSE)))
}

test_model <- function(name) {
  if (is.null(.model_cache[[name]])) {
    lsat <- mirt::expand.table(mirt::LSAT7)
    science <- mirt::Science
    .model_cache[[name]] <- switch(
      name,
      `2PL` = fit_quiet(lsat, 1),
      Rasch = fit_quiet(lsat, 1, itemtype = "Rasch"),
      `3PL` = fit_quiet(sim_irt(800, 8, seed = 2), 1, itemtype = "3PL"),
      graded = fit_quiet(science, 1, itemtype = "graded"),
      gpcm = fit_quiet(science, 1, itemtype = "gpcm"),
      PCM = fit_quiet(science, 1, itemtype = "Rasch"),
      nominal = fit_quiet(science, 1, itemtype = "nominal"),
      grsm = fit_quiet(science, 1, itemtype = "grsm"),
      sequential = fit_quiet(science, 1, itemtype = "sequential"),
      mixed = {
        set.seed(1)
        fit_quiet(cbind(science, lsat[sample(nrow(lsat), nrow(science)), 1:3]), 1)
      },
      many = fit_quiet(sim_irt(500, 14, seed = 4), 1),
      `2dim` = fit_quiet(sim_irt(500, 8, seed = 3), 2),
      known_flat = known_flat(),
      known_dich = known_dich(),
      known_poly = known_poly(),
      known_extreme = known_extreme(),
      known_2dim = known_2dim(),
      known_3dim = known_3dim(),
      known_groups = known_groups(),
      # The same models with standard errors, for confidence intervals.
      `2PL_se` = fit_quiet(lsat, 1, SE = TRUE),
      Rasch_se = fit_quiet(lsat, 1, itemtype = "Rasch", SE = TRUE),
      `3PL_se` = fit_quiet(guessing_data(), 1, itemtype = c("3PL", rep("2PL", 5)),
                           SE = TRUE),
      graded_se = fit_quiet(science, 1, itemtype = "graded", SE = TRUE),
      gpcm_se = fit_quiet(science, 1, itemtype = "gpcm", SE = TRUE),
      mixed_se = {
        set.seed(1)
        fit_quiet(cbind(science, lsat[sample(nrow(lsat), nrow(science)), 1:3]), 1,
                  SE = TRUE)
      },
      # Discriminations of items 1 to 5 constrained to be equal.
      equal_a_se = fit_quiet(lsat, mirt::mirt.model("F = 1-5\nCONSTRAIN = (1-5, a1)"),
                             SE = TRUE),
      groups = fit_groups(group_data(), group_labels(), SE = TRUE,
                          invariance = c("free_means", "free_var", "Item_1", "Item_2")),
      groups_free = fit_groups(group_data(), group_labels()),
      groups3 = fit_groups(group_data(), rep(c("A", "B", "C"), each = 400),
                           invariance = c("free_means", "free_var",
                                          "Item_1", "Item_2")),
      groups_graded = fit_groups(science, rep(c("B", "A"), length.out = nrow(science)),
                                 SE = TRUE,
                                 invariance = c("free_means", "free_var",
                                                "Comfort", "Work")),
      stop("Unknown test model: ", name)
    )
  }
  .model_cache[[name]]
}

# Models with known parameters --------------------------------------------------
#
# Nothing is estimated in these models: every parameter is set by hand (in
# mirt's slope-intercept form, a * theta + d) and the data only define the
# response categories. Expected values in the tests can therefore be derived
# by hand from the parameters below, independently of mirt and of ggmirt.

fixed_model <- function(data, itemtype, pars, latent_var = 1, nfact = 1) {
  values <- mirt::mirt(data, nfact, itemtype = itemtype, pars = "values")
  for (item in names(pars)) {
    for (par in names(pars[[item]])) {
      row <- values$item == item & values$name == par
      stopifnot(sum(row) == 1)
      values$value[row] <- pars[[item]][[par]]
    }
  }
  values$value[values$name == "COV_11"] <- latent_var
  values$est <- FALSE
  fit_quiet(data, nfact, itemtype = itemtype, pars = values)
}

# Four identical 2PL items with a = 2 and b = 0, latent variance 0.25.
# At theta = 0: P = .5 for each item, so
#   item information  = a^2 * P * (1 - P) = 4 * .25 = 1
#   test information  = 4 * 1 = 4
#   standard error    = 1 / sqrt(4) = .5
#   expected score    = 4 * .5 = 2
#   reliability       = 4 / (4 + 1 / .25) = .5
known_flat <- function() {
  data <- expand.grid(I1 = 0:1, I2 = 0:1, I3 = 0:1, I4 = 0:1)
  pars <- list(a1 = 2, d = 0)
  fixed_model(data, "2PL", list(I1 = pars, I2 = pars, I3 = pars, I4 = pars),
              latent_var = .25)
}

# Three 2PL items and one 3PL item; b = -d / a.
#   item   a    d      b     g
#   easy   1    1     -1     0
#   mid    2    0      0     0
#   hard   0.5 -0.75   1.5   0
#   guess  1.5 -0.75   0.5   0.2
# The data are all 16 response patterns, one person each.
known_dich_pars <- data.frame(
  item = c("easy", "mid", "hard", "guess"),
  a = c(1, 2, .5, 1.5),
  b = c(-1, 0, 1.5, .5),
  g = c(0, 0, 0, .2)
)

known_dich <- function() {
  data <- expand.grid(easy = 0:1, mid = 0:1, hard = 0:1, guess = 0:1)
  fixed_model(
    data, c("2PL", "2PL", "2PL", "3PL"),
    list(easy = list(a1 = 1, d = 1), mid = list(a1 = 2, d = 0),
         hard = list(a1 = .5, d = -.75),
         guess = list(a1 = 1.5, d = -.75, g = .2))
  )
}

# A graded, a generalized partial credit and a 2PL item.
#   G1 (graded, scored 1-4): a = 2, d = 2, 0, -2      -> b_k = -d_k / a = -1, 0, 1
#   G2 (gpcm, scored 1-4):   a = 1, d = 0, 1, 1.5, 0  -> b_k = -(d_k - d_(k-1)) / a
#                                                         = -1, -0.5, 1.5
#   B  (2PL, scored 0/1):    a = 1, d = -0.5          -> b = 0.5
known_poly <- function() {
  data <- data.frame(G1 = rep(1:4, 4), G2 = rep(1:4, each = 4), B = rep(0:1, 8))
  fixed_model(
    data, c("graded", "gpcm", "2PL"),
    list(G1 = list(a1 = 2, d1 = 2, d2 = 0, d3 = -2),
         G2 = list(a1 = 1, d1 = 1, d2 = 1.5, d3 = 0),
         B = list(a1 = 1, d = -.5))
  )
}

# Locations far outside the plotted range (all a = 1, so b = -d exactly).
#   low  (graded): b = -20, -7.3, 5   mean -7.43; drawn at -6, -6, 5 (mean -2.33)
#   mid  (2PL):    b = -3
#   high (2PL):    b = 13.2
known_extreme <- function() {
  data <- data.frame(low = rep(1:4, 2), mid = rep(0:1, 4), high = rep(0:1, each = 4))
  fixed_model(
    data, c("graded", "2PL", "2PL"),
    list(low = list(a1 = 1, d1 = 20, d2 = 7.3, d3 = -5),
         mid = list(a1 = 1, d = 3), high = list(a1 = 1, d = -13.2))
  )
}

# Two latent dimensions. P = logistic(a1 * theta1 + a2 * theta2 + d); for the
# graded item, P(X >= k) = logistic(a1 * theta1 + a2 * theta2 + d_k).
#   item    a1    a2    d
#   first   1     0     0          depends on theta1 only
#   both    1     1     0          P = .5 wherever theta1 = -theta2
#   neg     0.5  -1     1          falls along theta2
#   G       1     2     2, 0, -2   graded, scored 1-4
known_2dim <- function() {
  data <- expand.grid(first = 0:1, both = 0:1, neg = 0:1, G = 1:4)
  fixed_model(
    data, c("2PL", "2PL", "2PL", "graded"),
    list(first = list(a1 = 1, a2 = 0, d = 0),
         both = list(a1 = 1, a2 = 1, d = 0),
         neg = list(a1 = .5, a2 = -1, d = 1),
         G = list(a1 = 1, a2 = 2, d1 = 2, d2 = 0, d3 = -2)),
    nfact = 2
  )
}

# Three latent dimensions, 2PL items with d = 0.
#   item   a1   a2   a3
#   u      1    0    2
#   v      0    1    0
#   w      1    1    1
known_3dim <- function() {
  data <- expand.grid(u = 0:1, v = 0:1, w = 0:1)
  fixed_model(
    data, "2PL",
    list(u = list(a1 = 1, a2 = 0, a3 = 2, d = 0),
         v = list(a1 = 0, a2 = 1, a3 = 0, d = 0),
         w = list(a1 = 1, a2 = 1, a3 = 1, d = 0)),
    nfact = 3
  )
}

# Multiple groups ---------------------------------------------------------------

fit_groups <- function(data, group, ...) {
  suppressWarnings(suppressMessages(
    mirt::multipleGroup(data, 1, group = group, verbose = FALSE, ...)
  ))
}

# 1200 simulated persons, six 2PL items; the second half differs in item 5 (more
# difficult) and has a higher latent mean.
group_data <- function() {
  set.seed(11)
  a <- matrix(rep(1.2, 6))
  d <- matrix(c(-1, -.5, 0, .5, 1, 0))
  d2 <- replace(d, 5, 0)
  rbind(mirt::simdata(a, d, 600, "2PL"), mirt::simdata(a, d2, 600, "2PL", mu = .5))
}
# The group order in the model is alphabetical: "new", then "old".
group_labels <- function() rep(c("old", "new"), each = 600)

# Six items, the first with a guessing parameter of .3.
guessing_data <- function() {
  set.seed(12)
  mirt::simdata(matrix(rep(1.5, 6)), matrix(c(-1, -.5, 0, .5, 1, 0)), 2000, "3PL",
                guess = c(.3, rep(0, 5)))
}

# Two groups with known parameters (2PL, nothing estimated).
#            group R (N(0, 1))    group F (N(0.5, 2.25))
#   item      a     d             a     d
#   same      1     0             1     0      no DIF
#   shift     1     0             1    -1      uniform DIF, F scores lower
#   cross     2     0             0.5   0      non-uniform, curves cross at 0
# The data are all 8 response patterns, once per group.
known_groups <- function() {
  patterns <- expand.grid(same = 0:1, shift = 0:1, cross = 0:1)
  data <- rbind(patterns, patterns)
  group <- factor(rep(c("R", "F"), each = 8), levels = c("R", "F"))
  values <- mirt::multipleGroup(data, 1, group = group, pars = "values")
  set <- function(g, item, name, value) {
    row <- values$group == g & values$item == item & values$name == name
    stopifnot(sum(row) == 1)
    values$value[row] <<- value
  }
  for (g in c("R", "F")) set(g, "same", "a1", 1)
  for (g in c("R", "F")) set(g, "same", "d", 0)
  set("R", "shift", "a1", 1);  set("R", "shift", "d", 0)
  set("F", "shift", "a1", 1);  set("F", "shift", "d", -1)
  set("R", "cross", "a1", 2);  set("R", "cross", "d", 0)
  set("F", "cross", "a1", .5); set("F", "cross", "d", 0)
  set("F", "GROUP", "MEAN_1", .5)
  set("F", "GROUP", "COV_11", 2.25)
  values$est <- FALSE
  fit_groups(data, group, pars = values)
}

# A 2PL model with `n` items (V1, V2, ...) at mirt's starting values, for
# tests that depend only on the number of items.
model_with_items <- function(n) {
  fixed_model(sim_irt(60, n, seed = 5), "2PL", list())
}

# Unidimensional models with ordered categories: every plot must work.
ordered_models <- c("2PL", "Rasch", "3PL", "graded", "gpcm", "PCM", "mixed")

# Unidimensional models without IRT-parameterized locations: everything except
# the location-based plots (itemDist, itempersonMap, summaryPlot) must work.
no_location_models <- c("nominal", "grsm", "sequential")

# Draw a plot on a null device, so errors that only appear when ggplot builds
# the plot (missing columns, scale problems) are caught.
expect_renders <- function(p) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(suppressWarnings(print(p)))
  invisible(p)
}

# Layer of a ggplot whose geom has the given class, e.g. "GeomText".
find_layer <- function(p, geom) {
  for (layer in p$layers) {
    if (inherits(layer$geom, geom)) return(layer)
  }
  NULL
}

# The n-th layer of a ggplot whose geom has the given class.
find_layer_n <- function(p, geom, n) {
  Filter(function(layer) inherits(layer$geom, geom), p$layers)[[n]]
}

# Tick labels of the axes on one side ("b" bottom, "l" left) of every panel,
# one character vector per panel. Works for single ggplots and for the grids
# returned by itempersonMap() and summaryPlot(), whose panels are only
# reachable as drawn grobs. Axes without labels are left out.
axis_labels <- function(p, side = "b") {
  found <- list()
  first_label <- function(grob) {
    if (!is.null(grob$label)) return(as.character(grob$label))
    for (child in c(grob$grobs, grob$children)) {
      label <- first_label(child)
      if (!is.null(label)) return(label)
    }
    NULL
  }
  walk <- function(grob) {
    if (inherits(grob, "gtable")) {
      for (i in seq_along(grob$grobs)) {
        if (grepl(paste0("^axis-", side), grob$layout$name[i])) {
          label <- first_label(grob$grobs[[i]])
          if (!is.null(label)) found[[length(found) + 1]] <<- label
        } else {
          walk(grob$grobs[[i]])
        }
      }
    } else if (inherits(grob, "gTree")) {
      for (child in grob$children) walk(child)
    }
  }
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  drawn <- Filter(Negate(is.null), lapply(p$layers, function(l) l$geom_params$grob))
  if (length(drawn) > 0) {
    for (grob in drawn) walk(grob)
  } else {
    walk(suppressWarnings(ggplot2::ggplotGrob(p)))
  }
  found
}

# Number of drawn grobs whose name matches `pattern`, in single plots and in
# composite ones. Used to check that a layer is really drawn.
count_grobs <- function(p, pattern) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grob <- suppressWarnings(ggplot2::ggplotGrob(p))
  count <- function(g) {
    n <- if (!is.null(g$name)) sum(grepl(pattern, g$name)) else 0
    for (child in c(g$grobs, g$children)) n <- n + count(child)
    n
  }
  count(grob)
}

# The theta axis is the bottom axis. Used to check that composite plots
# really share one axis.
theta_axis_labels <- function(p) axis_labels(p, "b")

# Rows of a plot's data at one value of theta (the grid is built with seq(),
# so values are only equal up to floating-point error).
at_theta <- function(theta, value) abs(theta - value) < 1e-8
