# Confidence intervals for curves, by the delta method.
#
# Every curve is a function of the item parameters. Its standard error follows
# from the covariance matrix of the estimates, V, and the gradient G of the
# curve with respect to the estimates: SE = sqrt(diag(G V G')). The gradient is
# computed numerically from mirt's item objects, so this works for every item
# type. Item objects and V use the same scale (guessing parameters, for
# example, are logits in both).

check_ci_level <- function(ci_level) {
  if (!is.numeric(ci_level) || length(ci_level) != 1 || is.na(ci_level) ||
      ci_level <= 0 || ci_level >= 1) {
    stop("`ci_level` must be a number between 0 and 1, e.g. `.95`.",
         call. = FALSE)
  }
  invisible(ci_level)
}

# The level to pass to the data helpers: NULL if no intervals are requested.
requested_level <- function(ci, ci_level) {
  if (!is.logical(ci) || length(ci) != 1 || is.na(ci)) {
    stop("`ci` must be `TRUE` or `FALSE`.", call. = FALSE)
  }
  check_ci_level(ci_level)
  if (ci) ci_level else NULL
}

# Covariance matrix `V` of the estimates and the parameter table `values`, whose
# `column` says which column of `V` each parameter belongs to (NA if fixed).
# Parameters constrained to be equal share one column. NULL without `ci_level`.
parameter_uncertainty <- function(model, ci_level) {
  if (is.null(ci_level)) {
    return(NULL)
  }
  V <- mirt::extract.mirt(model, "vcov")
  values <- mirt::mod2values(model)
  if (is.null(colnames(V))) {
    stop(
      "Confidence intervals need standard errors, but the model was fitted ",
      "without them. Refit it with `SE = TRUE`.",
      if (is_extracted_group(model)) paste(
        " Models taken from a multiple-group model with",
        "`mirt::extract.group()` have none; pass the multiple-group model."
      ),
      call. = FALSE
    )
  }
  if (any(!is.finite(V)) || any(diag(V) < 0)) {
    stop(
      "Confidence intervals are not available because mirt could not compute ",
      "valid standard errors for this model. Check whether it converged.",
      call. = FALSE
    )
  }

  values$column <- vcov_columns(colnames(V), values)
  if (anyNA(values$column[values$est]) ||
      (!is.null(values$nconst) && any(values$nconst != "none"))) {
    stop("Confidence intervals are not supported for the constraints ",
         "used in this model.", call. = FALSE)
  }
  list(V = V, values = values)
}

# Columns of the covariance matrix are named "<name>.<number>", with several
# numbers if parameters are constrained to be equal (e.g. "a1.1.5").
vcov_columns <- function(columns, values) {
  out <- rep(NA_integer_, nrow(values))
  parameter_names <- unique(values$name)
  for (k in seq_along(columns)) {
    prefix <- parameter_names[startsWith(columns[k], paste0(parameter_names, "."))]
    prefix <- prefix[which.max(nchar(prefix))]
    numbers <- substring(columns[k], nchar(prefix) + 2)
    numbers <- as.integer(strsplit(numbers, ".", fixed = TRUE)[[1]])
    out[values$parnum %in% numbers & values$est] <- k
  }
  out
}

# Column of `V` that belongs to a parameter of the latent distribution.
group_parameter_column <- function(uncertainty, name, g) {
  values <- uncertainty$values
  groups <- unique(values$group)
  values$column[values$group == groups[g] & values$item == "GROUP" &
                  values$name == name]
}

# Gradient of `f(item)`, a vector, with respect to all estimated parameters:
# one row per element of the vector, one column per column of `V`. Central
# differences. `i` and `g` are the indices of the item and the group.
item_gradient <- function(item, f, uncertainty, i, g) {
  values <- uncertainty$values
  groups <- unique(values$group)
  in_group <- values[values$group == groups[g], ]
  column <- in_group$column[in_group$item == unique(in_group$item)[i]]
  stopifnot(length(column) == length(item@par))

  G <- matrix(0, length(f(item)), ncol(uncertainty$V))
  for (k in which(!is.na(column))) {
    h <- 1e-5 * max(1, abs(item@par[k]))
    up <- down <- item
    up@par[k] <- item@par[k] + h
    down@par[k] <- item@par[k] - h
    G[, column[k]] <- G[, column[k]] + (f(up) - f(down)) / (2 * h)
  }
  G
}

gradient_se <- function(G, uncertainty) {
  sqrt(pmax(rowSums((G %*% uncertainty$V) * G), 0))
}

# Intervals are computed on a transformed scale and transformed back, so they
# never leave the possible range: log odds for quantities between `min` and
# `max` (probabilities, scores), logarithms for positive ones (information).
# At the limit of the range itself, the interval collapses to the estimate.
limits_bounded <- function(estimate, se, ci_level, min, max) {
  z <- stats::qnorm(1 - (1 - ci_level) / 2)
  p <- (estimate - min) / (max - min)
  inside <- p > 0 & p < 1
  half <- ifelse(inside, z * se / (max - min) / (p * (1 - p)), 0)
  logit <- stats::qlogis(pmin(pmax(p, 0), 1))
  data.frame(lower = min + (max - min) * stats::plogis(logit - half),
             upper = min + (max - min) * stats::plogis(logit + half))
}

limits_positive <- function(estimate, se, ci_level) {
  z <- stats::qnorm(1 - (1 - ci_level) / 2)
  half <- ifelse(estimate > 0, z * se / estimate, 0)
  data.frame(lower = estimate * exp(-half), upper = estimate * exp(half))
}
