# Independent reference implementations of the quantities the plots show.
#
# These are the textbook formulas, written out here so that expected values
# do not come from the mirt functions the package itself calls (probtrace(),
# iteminfo(), testinfo(), expected.test(), itemfit(), personfit(), fscores()).
# Parameters are in mirt's slope-intercept form: a * theta + d.

ref_logistic <- function(x) 1 / (1 + exp(-x))

# Dichotomous items (1PL-4PL): P = g + (u - g) * logistic(a * theta + d).
# Information: a^2 (P - g)^2 (u - P)^2 / ((u - g)^2 P (1 - P)), which reduces
# to a^2 P (1 - P) for g = 0, u = 1 (Birnbaum, 1968).
ref_dich <- function(theta, a, d, g = 0, u = 1) {
  p <- g + (u - g) * ref_logistic(a * theta + d)
  list(
    prob = cbind(1 - p, p),
    info = a^2 * (p - g)^2 * (u - p)^2 / ((u - g)^2 * p * (1 - p))
  )
}

# Graded response model (Samejima, 1969): P(X >= k) = logistic(a * theta + d_k),
# category probabilities are differences of adjacent cumulative probabilities.
# Information: sum_k (P*'_(k-1) - P*'_k)^2 / P_k with P*' = a P* (1 - P*).
ref_graded <- function(theta, a, d) {
  cum <- cbind(1, outer(theta, d, function(t, dk) ref_logistic(a * t + dk)), 0)
  K <- ncol(cum) - 1
  prob <- cum[, 1:K, drop = FALSE] - cum[, 2:(K + 1), drop = FALSE]
  slope <- a * cum * (1 - cum)
  dprob <- slope[, 1:K, drop = FALSE] - slope[, 2:(K + 1), drop = FALSE]
  list(prob = prob, info = rowSums(dprob^2 / prob))
}

# Generalized partial credit model (Muraki, 1992), d = c(0, d_1, ..., d_(K-1)):
# P_k is proportional to exp(k * a * theta + d_k), k = 0, ..., K - 1.
# Information: a^2 * Var(k | theta).
ref_gpcm <- function(theta, a, d) {
  k <- seq_along(d) - 1
  z <- outer(theta, k, function(t, kk) kk * a * t) +
    matrix(d, length(theta), length(d), byrow = TRUE)
  prob <- exp(z) / rowSums(exp(z))
  list(
    prob = prob,
    info = as.vector(a^2 * (prob %*% k^2 - (prob %*% k)^2))
  )
}

# Curves of a whole model from its slope-intercept parameters. Returns
#   prob:  list (by item name) of theta x category probability matrices
#   info:  theta x item matrix of item information
#   score: expected sum score, with categories scored from each item's minimum
ref_model <- function(model, theta) {
  pars <- mirt::coef(model, simplify = TRUE)$items
  names <- mirt::extract.mirt(model, "itemnames")
  K <- mirt::extract.mirt(model, "K")
  mins <- mirt::extract.mirt(model, "mins")
  type <- mirt::extract.mirt(model, "itemtype")

  items <- lapply(seq_along(names), function(i) {
    par <- function(nm) unname(pars[i, nm])
    if (K[i] == 2) {
      ref_dich(theta, par("a1"), par("d"), par("g"), par("u"))
    } else if (type[i] == "graded") {
      ref_graded(theta, par("a1"), par(paste0("d", 1:(K[i] - 1))))
    } else if (type[i] %in% c("gpcm", "Rasch")) {
      ref_gpcm(theta, par("a1"), par(paste0("d", 0:(K[i] - 1))))
    } else {
      stop("No reference implementation for item type ", type[i])
    }
  })
  names(items) <- names

  score <- rep(0, length(theta))
  for (i in seq_along(items)) {
    score <- score + as.vector(items[[i]]$prob %*% (mins[i] + 0:(K[i] - 1)))
  }
  info <- vapply(items, function(x) x$info, numeric(length(theta)))
  list(
    prob = lapply(items, function(x) x$prob),
    info = matrix(info, nrow = length(theta), dimnames = list(NULL, names)),
    score = score
  )
}

# Infit and outfit statistics for dichotomous data (Wright & Masters, 1982).
# X: persons x items responses, P: matching matrix of P(X = 1).
#   outfit = mean of squared standardized residuals
#   infit  = sum of squared residuals / sum of variances
# Standardized versions use the Wilson-Hilferty cube-root transformation,
#   z = (MS^(1/3) - 1) * 3 / q + q / 3,
# with q the model standard deviation of the mean-square.
ref_fit <- function(X, P) {
  W <- P * (1 - P)                      # variance of a response
  C <- W * (P^3 + (1 - P)^3)            # fourth central moment
  R2 <- (X - P)^2
  z <- function(ms, q) (ms^(1 / 3) - 1) * 3 / q + q / 3
  n_items <- ncol(X)
  person_outfit <- rowMeans(R2 / W)
  person_infit <- rowSums(R2) / rowSums(W)
  list(
    item_outfit = colMeans(R2 / W),
    item_infit = colSums(R2) / colSums(W),
    person_outfit = person_outfit,
    person_infit = person_infit,
    person_z_outfit = z(person_outfit,
                        sqrt(rowSums(C / W^2) / n_items^2 - 1 / n_items)),
    person_z_infit = z(person_infit, sqrt(rowSums(C - W^2) / rowSums(W)^2))
  )
}

# Expected a posteriori (EAP) estimate of theta for dichotomous response
# patterns: the posterior mean under a N(0, sd^2) prior, by numerical
# integration on a fine grid.
ref_eap <- function(X, a, d, g = rep(0, length(a)), sd = 1) {
  grid <- seq(-8, 8, by = .01)
  prior <- stats::dnorm(grid, 0, sd)
  P <- vapply(seq_along(a), function(j) ref_dich(grid, a[j], d[j], g[j])$prob[, 2],
              numeric(length(grid)))
  apply(as.matrix(X), 1, function(x) {
    likelihood <- apply(P, 1, function(p) prod(p^x * (1 - p)^(1 - x)))
    sum(grid * likelihood * prior) / sum(likelihood * prior)
  })
}

# Observed proportions at theta = t, weighted by every person's posterior density
# at t (Stone, 2000), for dichotomous items and a N(mean, sd^2) prior. Written
# person by person, with the marginal likelihood from stats::integrate().
# `se` is the linearized standard error of the ratio sum(w x) / sum(w).
ref_empirical <- function(X, item, t, a, d, g = rep(0, length(a)), mean = 0, sd = 1) {
  X <- as.matrix(X)
  joint <- function(x, theta) {
    density <- stats::dnorm(theta, mean, sd)
    for (j in which(!is.na(x))) {
      p <- g[j] + (1 - g[j]) * ref_logistic(a[j] * theta + d[j])
      density <- density * (if (x[j] == 1) p else 1 - p)
    }
    density
  }
  w <- apply(X, 1, function(x) {
    joint(x, t) / stats::integrate(function(th) joint(x, th), mean - 10 * sd,
                                   mean + 10 * sd, rel.tol = 1e-10)$value
  })
  keep <- !is.na(X[, item])
  w <- w[keep]
  x <- X[keep, item]
  prob <- sum(w * x) / sum(w)
  list(prob = prob, se = sqrt(sum((w * (x - prob))^2)) / sum(w))
}
