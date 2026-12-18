# Internal helpers that turn a fitted mirt model into tidy data frames.
#
# Every plot function in the package goes through these helpers instead of
# reading model slots itself, so that support for an item type is decided in
# one place. They rely on mirt's item-level API (extract.item(), probtrace(),
# iteminfo()), which works for every item type mirt can fit.

# Validate the model object -------------------------------------------------

# `groups`: whether the calling function supports multiple-group models.
check_model <- function(model, unidimensional = TRUE, groups = FALSE,
                        arg = deparse(substitute(model))) {
  if (is_multigroup(model)) {
    if (!groups) {
      stop(
        "This function does not support multiple-group models. Use ",
        "`mirt::extract.group()` to plot one group at a time.",
        call. = FALSE
      )
    }
  } else if (!inherits(model, "SingleGroupClass")) {
    stop(
      "`", arg, "` must be a model fitted with `mirt::mirt()` ",
      "(class `SingleGroupClass`)",
      if (groups) " or `mirt::multipleGroup()` (class `MultipleGroupClass`)",
      ", not an object of class `", class(model)[1], "`.",
      call. = FALSE
    )
  }
  nfact <- mirt::extract.mirt(model, "nfact")
  if (unidimensional && nfact > 1) {
    stop(
      "This function supports only unidimensional models, but `", arg,
      "` has ", nfact, " latent dimensions.",
      call. = FALSE
    )
  }
  invisible(model)
}

is_multigroup <- function(model) inherits(model, "MultipleGroupClass")

# mirt::extract.group() rebuilds the model of one group with a single quadrature
# point and, if the lowest response category of an item is not 0, with a
# miscoded response table. Curves, person estimates, S-X2 and Q3 are not
# affected, but (as of mirt 1.45) these are wrong, without any message:
# - LD residuals, which need the quadrature (any model)
# - infit, outfit, X2, G2, PV-Q1 and person fit (lowest category not 0)
# All of them are correct for the full multiple-group model.
is_extracted_group <- function(model) {
  !is_multigroup(model) && nrow(model@Model$Theta) == 1
}

check_extracted_group <- function(model, needs = c("responses", "quadrature")) {
  needs <- match.arg(needs)
  affected <- is_extracted_group(model) &&
    (needs == "quadrature" || any(mirt::extract.mirt(model, "mins") != 0))
  if (affected) {
    stop(
      "mirt computes wrong values of this statistic for groups taken from a ",
      "multiple-group model with `mirt::extract.group()`. Pass the full ",
      "multiple-group model instead; all groups are then shown.",
      call. = FALSE
    )
  }
  invisible(model)
}

# Groups ----------------------------------------------------------------------

# Group names in the order of the model; "all" for single-group models. All
# data helpers return a factor column `group` with these levels.
group_names <- function(model) {
  if (is_multigroup(model)) mirt::extract.mirt(model, "groupNames") else "all"
}

# Item `i` of the group with index `g`.
get_item <- function(model, i, g = 1) {
  if (is_multigroup(model)) {
    mirt::extract.item(model, i, group = g)
  } else {
    mirt::extract.item(model, i)
  }
}

# One call of `f(g)` per group; the resulting data frames are stacked and
# labelled with the group.
by_group <- function(model, f) {
  groups <- group_names(model)
  out <- lapply(seq_along(groups), function(g) {
    d <- f(g)
    d$group <- rep(groups[g], nrow(d))
    d
  })
  out <- do.call(rbind, out)
  out$group <- factor(out$group, levels = groups)
  rownames(out) <- NULL
  out
}

# Theta grid ------------------------------------------------------------------

theta_grid <- function(theta_range, by = .01) {
  if (!is.numeric(theta_range) || length(theta_range) != 2 ||
      anyNA(theta_range) || theta_range[1] >= theta_range[2]) {
    stop(
      "`theta_range` must be two increasing numbers, e.g. `c(-4, 4)`.",
      call. = FALSE
    )
  }
  seq(theta_range[1], theta_range[2], by = by)
}

# Widen `theta_range` outward to whole numbers so that it contains all
# `values` (e.g. item thresholds), but not beyond +/- `cap`: a single badly
# estimated item (b = 13, say) would otherwise squash every other item. Values
# beyond the cap are drawn at the edge by itemDist(). Ranges that already
# contain the values, or that the user set beyond the cap, are kept.
widen_theta_range <- function(theta_range, values, cap = 6) {
  values <- values[is.finite(values)]
  if (length(values) == 0) {
    return(theta_range)
  }
  c(min(theta_range[1], max(floor(min(values)), -cap)),
    max(theta_range[2], min(ceiling(max(values)), cap)))
}

# Item metadata -----------------------------------------------------------------

# One row per item: name, number of response categories, lowest observed
# response value, and mirt item type.
item_meta <- function(model) {
  data.frame(
    item = mirt::extract.mirt(model, "itemnames"),
    K = mirt::extract.mirt(model, "K"),
    min = mirt::extract.mirt(model, "mins"),
    itemtype = mirt::extract.mirt(model, "itemtype"),
    stringsAsFactors = FALSE
  )
}

# Turn the user's `items` argument (NULL, indices, or names) into indices.
resolve_items <- function(model, items) {
  nms <- mirt::extract.mirt(model, "itemnames")
  if (is.null(items)) {
    return(seq_along(nms))
  }
  if (is.character(items)) {
    unknown <- setdiff(items, nms)
    if (length(unknown) > 0) {
      stop(
        "Unknown item name(s) in `items`: ",
        paste(unknown, collapse = ", "), ".",
        call. = FALSE
      )
    }
    return(match(items, nms))
  }
  if (is.numeric(items)) {
    if (any(items < 1 | items > length(nms) | items %% 1 != 0)) {
      stop(
        "`items` must be whole numbers between 1 and ", length(nms), ".",
        call. = FALSE
      )
    }
    return(as.integer(items))
  }
  stop("`items` must be a numeric or character vector.", call. = FALSE)
}

# Curves along theta ------------------------------------------------------------

# Long data frame of category response probabilities: item, theta, category
# (the response value as mirt scores it, e.g. "0"/"1" or "1".."5"; mirt recodes
# items with unused response options to consecutive values and does not keep
# the originals, so neither can we), prob, whether the item is
# dichotomous, whether the row is the item's highest category (`top`), and
# group. With `ci_level`, also the pointwise confidence limits `lower` and
# `upper`. Item is a factor in the order the items were requested.
trace_data <- function(model, theta, items = NULL, ci_level = NULL) {
  idx <- resolve_items(model, items)
  meta <- item_meta(model)
  Theta <- matrix(theta)
  uncertainty <- parameter_uncertainty(model, ci_level)

  out <- by_group(model, function(g) {
    do.call(rbind, lapply(idx, function(i) {
      item <- get_item(model, i, g)
      f <- function(item) as.vector(mirt::probtrace(item, Theta))
      prob <- f(item)
      categories <- meta$min[i] + seq_len(meta$K[i]) - 1
      d <- data.frame(
        item = meta$item[i],
        theta = rep(theta, times = meta$K[i]),
        category = rep(as.character(categories), each = length(theta)),
        prob = prob,
        dichotomous = meta$K[i] == 2,
        top = rep(categories == max(categories), each = length(theta)),
        stringsAsFactors = FALSE
      )
      if (!is.null(ci_level)) {
        se <- gradient_se(item_gradient(item, f, uncertainty, i, g), uncertainty)
        d <- cbind(d, limits_bounded(prob, se, ci_level, 0, 1))
      }
      d
    }))
  })
  out$item <- factor(out$item, levels = meta$item[idx])
  out$category <- factor(
    out$category,
    levels = unique(out$category[order(as.numeric(out$category))])
  )
  out
}

# Category response probabilities over two latent dimensions, for models with
# at least two of them: item, category, panel, theta1, theta2, prob. `nodes`
# are the values of both plotted dimensions (`dims`); all other dimensions are
# held at `fixed`. As on a trace line, dichotomous items are reduced to their
# higher (correct) category; polytomous items keep all categories. `panel`
# identifies one surface: the item name, plus the category for polytomous
# items. Rows are ordered with theta1 varying fastest within theta2.
surface_data <- function(model, nodes, items = NULL, dims = c(1, 2), fixed = 0) {
  idx <- resolve_items(model, items)
  meta <- item_meta(model)
  grid <- expand.grid(theta1 = nodes, theta2 = nodes)
  Theta <- matrix(fixed, nrow(grid), mirt::extract.mirt(model, "nfact"))
  Theta[, dims[1]] <- grid$theta1
  Theta[, dims[2]] <- grid$theta2

  out <- lapply(idx, function(i) {
    P <- mirt::probtrace(mirt::extract.item(model, i), Theta)
    categories <- meta$min[i] + seq_len(ncol(P)) - 1
    keep <- if (meta$K[i] == 2) ncol(P) else seq_len(ncol(P))
    data.frame(
      item = meta$item[i],
      category = rep(as.character(categories[keep]), each = nrow(grid)),
      panel = rep(
        if (meta$K[i] == 2) meta$item[i] else
          paste0(meta$item[i], ": ", categories[keep]),
        each = nrow(grid)
      ),
      theta1 = grid$theta1,
      theta2 = grid$theta2,
      prob = as.vector(P[, keep]),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, out)
  out$item <- factor(out$item, levels = meta$item[idx])
  out$panel <- factor(out$panel, levels = unique(out$panel))
  out
}

# Long data frame of item information: item, theta, info, group, and with
# `ci_level` the pointwise confidence limits `lower` and `upper`.
info_data <- function(model, theta, items = NULL, ci_level = NULL) {
  item_curve_data(
    model, items, ci_level, name = "info", theta = theta,
    value = function(item, i) item_information(item, theta),
    limits = function(info, se, i) limits_positive(info, se, ci_level)
  )
}

# Information of one item at `theta`. mirt has closed forms for its common
# item classes. For the others (rating scale, sequential, ideal point, spline,
# ...) it differentiates numerically one point at a time, which takes seconds
# per item. Those get the general formula for an item with category
# probabilities P_k, sum_k P_k'^2 / P_k, with central differences for P_k'.
item_information <- function(item, theta) {
  if (class(item)[1] %in% c("dich", "graded", "gpcm", "gpcmIRT", "nominal")) {
    return(as.vector(mirt::iteminfo(item, matrix(theta))))
  }
  general_information(item, theta)
}

general_information <- function(item, theta, h = 1e-4) {
  P <- mirt::probtrace(item, matrix(theta))
  slope <- (mirt::probtrace(item, matrix(theta + h)) -
              mirt::probtrace(item, matrix(theta - h))) / (2 * h)
  # mirt keeps probabilities above zero, so this is finite everywhere.
  rowSums(slope^2 / P)
}

# Long data frame of expected item scores: item, theta, score, group, and with
# `ci_level` the pointwise confidence limits `lower` and `upper`.
score_data <- function(model, theta, items = NULL, ci_level = NULL) {
  meta <- item_meta(model)
  item_curve_data(
    model, items, ci_level, name = "score", theta = theta,
    value = function(item, i) expected_score(item, theta, meta$min[i]),
    limits = function(score, se, i) {
      limits_bounded(score, se, ci_level, meta$min[i], meta$min[i] + meta$K[i] - 1)
    }
  )
}

# Expected response to an item whose categories are scored min, min + 1, ...
expected_score <- function(item, theta, min) {
  P <- mirt::probtrace(item, matrix(theta))
  as.vector(P %*% (min + seq_len(ncol(P)) - 1))
}

# Shared by info_data() and score_data(): one curve per item and group.
# `value(item, i)` computes the curve, `limits(value, se, i)` its interval.
item_curve_data <- function(model, items, ci_level, name, theta, value, limits) {
  idx <- resolve_items(model, items)
  meta <- item_meta(model)
  uncertainty <- parameter_uncertainty(model, ci_level)

  out <- by_group(model, function(g) {
    do.call(rbind, lapply(idx, function(i) {
      item <- get_item(model, i, g)
      d <- data.frame(item = meta$item[i], theta = theta,
                      stringsAsFactors = FALSE)
      d[[name]] <- value(item, i)
      if (!is.null(ci_level)) {
        gradient <- item_gradient(item, function(x) value(x, i), uncertainty, i, g)
        d <- cbind(d, limits(d[[name]], gradient_se(gradient, uncertainty), i))
      }
      d
    }))
  })
  out$item <- factor(out$item, levels = meta$item[idx])
  out
}

# Test-level curves: theta, value, group, and with `ci_level` the pointwise
# limits `lower` and `upper`. `what` is one of
#   "info"        test information (sum of the item information)
#   "se"          standard error of measurement, 1 / sqrt(information)
#   "reliability" information / (information + 1 / latent variance)
#   "score"       expected sum score (sum of the expected item scores)
test_data <- function(model, theta, what, ci_level = NULL) {
  meta <- item_meta(model)
  uncertainty <- parameter_uncertainty(model, ci_level)

  by_group(model, function(g) {
    curve <- if (what == "score") {
      function(item, i) expected_score(item, theta, meta$min[i])
    } else {
      function(item, i) item_information(item, theta)
    }
    total <- numeric(length(theta))
    gradient <- 0
    for (i in seq_len(nrow(meta))) {
      item <- get_item(model, i, g)
      total <- total + curve(item, i)
      if (!is.null(ci_level)) {
        gradient <- gradient +
          item_gradient(item, function(x) curve(x, i), uncertainty, i, g)
      }
    }
    variance <- latent_variance(model, g)
    d <- data.frame(theta = theta, value = switch(
      what,
      info = total,
      se = 1 / sqrt(total),
      reliability = total / (total + 1 / variance),
      score = total
    ))
    if (is.null(ci_level)) return(d)

    if (what == "score") {
      limits <- limits_bounded(total, gradient_se(gradient, uncertainty), ci_level,
                               sum(meta$min), sum(meta$min + meta$K - 1))
    } else if (what == "reliability") {
      # The odds of the reliability are information * variance, so the
      # (estimated) latent variance contributes to the uncertainty as well.
      gradient <- gradient * variance
      column <- group_parameter_column(uncertainty, "COV_11", g)
      if (!is.na(column)) {
        gradient[, column] <- gradient[, column] + total
      }
      odds <- limits_positive(total * variance,
                              gradient_se(gradient, uncertainty), ci_level)
      limits <- odds / (1 + odds)
    } else {
      limits <- limits_positive(total, gradient_se(gradient, uncertainty), ci_level)
      if (what == "se") {
        limits <- data.frame(lower = 1 / sqrt(limits$upper),
                             upper = 1 / sqrt(limits$lower))
      }
    }
    cbind(d, limits)
  })
}

latent_variance <- function(model, g = 1) latent_distribution(model, g)$cov[1, 1]

latent_mean <- function(model, g = 1) latent_distribution(model, g)$means[[1]]

latent_distribution <- function(model, g) {
  pars <- mirt::coef(model, simplify = TRUE)
  if (is_multigroup(model)) pars[[g]] else pars
}

# Persons -----------------------------------------------------------------------

# Person estimates and responses: list of `theta` (persons x dimensions), `data`
# (persons x items) and `group` (factor). mirt drops respondents without any
# response from the data but returns NA scores for them; they are removed here
# so that the rows of all three belong to the same persons.
person_data <- function(model) {
  data <- mirt::extract.mirt(model, "data")
  # Quasi-Monte Carlo integration is only needed with many dimensions. With one
  # or two it is less exact than the default quadrature, and for multiple-group
  # models its estimates are clearly off.
  qmc <- mirt::extract.mirt(model, "nfact") > 2 && !is_multigroup(model)
  theta <- mirt::fscores(model, QMC = qmc)
  if (nrow(theta) > nrow(data)) {
    theta <- theta[rowSums(!is.na(theta)) > 0, , drop = FALSE]
  }
  if (nrow(theta) != nrow(data)) {
    stop("The person estimates cannot be matched to the responses.",
         call. = FALSE)
  }
  groups <- group_names(model)
  group <- if (is_multigroup(model)) {
    as.character(mirt::extract.mirt(model, "group"))
  } else {
    rep(groups, nrow(data))
  }
  list(theta = theta, data = data, group = factor(group, levels = groups))
}

# Observed response proportions at `points` values of theta, to compare with
# the model's curves (Stone, 2000). The values are spread evenly over the
# latent mean +/- 2 standard deviations of each group.
#
# Theta is not observed, so every person contributes to every value t with the
# posterior density of their theta at t:
#   prob = sum_p w_p(t) [x_p = k] / sum_p w_p(t),   w_p(t) = p(t | responses of p).
# If the model is correct, the expected value of this proportion is exactly the
# curve. Grouping persons by their theta estimates instead looks simpler, but
# gives points that are steeper than the curve even for a correct model,
# because the estimates are pulled toward the mean and depend on the item.
#
# One row per group, item, value of theta and category: prob, and lower and
# upper from the standard error of a ratio of sums over persons.
empirical_data <- function(model, items = NULL, points = 10, ci_level = .95) {
  if (!is.numeric(points) || length(points) != 1 || is.na(points) ||
      points < 2 || points %% 1 != 0) {
    stop("`points` must be a whole number of at least 2.", call. = FALSE)
  }
  if (!identical(model@Options$dentype, "Gaussian") ||
      length(model@Model$lrPars) > 0) {
    stop("`empirical = TRUE` supports only models with a normal latent ",
         "distribution and without predictors of theta.", call. = FALSE)
  }
  idx <- resolve_items(model, items)
  meta <- item_meta(model)
  responses <- mirt::extract.mirt(model, "data")
  group <- if (is_multigroup(model)) {
    match(mirt::extract.mirt(model, "group"), group_names(model))
  } else {
    rep(1L, nrow(responses))
  }

  out <- by_group(model, function(g) {
    x <- responses[group == g, , drop = FALSE]
    sd <- sqrt(latent_variance(model, g))
    mean <- latent_mean(model, g)
    at <- mean + sd * seq(-2, 2, length.out = points)
    grid <- mean + sd * seq(-6, 6, length.out = 121)

    # Log-likelihood of every person's responses (rows) at `theta` (columns).
    loglik <- function(theta) {
      total <- matrix(0, nrow(x), length(theta))
      for (i in seq_len(nrow(meta))) {
        P <- mirt::probtrace(get_item(model, i, g), matrix(theta))
        answered <- !is.na(x[, i])
        total[answered, ] <- total[answered, ] +
          t(log(P))[x[answered, i] - meta$min[i] + 1, , drop = FALSE]
      }
      total
    }
    # Posterior density at `at`, up to a factor that is the same for all
    # persons. Scaled by the maximum of each row against underflow.
    on_grid <- loglik(grid)
    scale <- apply(on_grid, 1, max)
    marginal <- as.vector(exp(on_grid - scale) %*% stats::dnorm(grid, mean, sd))
    weight <- exp(loglik(at) - scale) / marginal

    do.call(rbind, lapply(idx, function(i) {
      answered <- !is.na(x[, i])
      w <- weight[answered, , drop = FALSE]
      do.call(rbind, lapply(seq_len(meta$K[i]), function(k) {
        chosen <- x[answered, i] == meta$min[i] + k - 1
        prob <- colSums(w * chosen) / colSums(w)
        residual <- w * outer(chosen, prob, "-")
        se <- sqrt(colSums(residual^2)) / colSums(w)
        cbind(
          data.frame(
            item = meta$item[i], theta = at,
            category = as.character(meta$min[i] + k - 1), prob = prob,
            dichotomous = meta$K[i] == 2, top = k == meta$K[i],
            stringsAsFactors = FALSE
          ),
          limits_bounded(prob, se, ci_level, 0, 1)
        )
      }))
    }))
  })
  out$item <- factor(out$item, levels = meta$item[idx])
  out$category <- factor(
    out$category,
    levels = unique(out$category[order(as.numeric(out$category))])
  )
  out
}

# Item parameters ---------------------------------------------------------------

# Long data frame of all item parameters in the IRT parameterization: item,
# parameter ("a"; "b" for dichotomous items, "b1", "b2", ... for thresholds of
# polytomous items; "g" and "u" for the asymptotes), value, whether it was fixed
# rather than estimated, and group. With `ci_level`, also the confidence limits
# `lower` and `upper` (NA for fixed parameters). Items without locations in a
# model that has others with locations (e.g. nominal ones) have no rows.
parameter_data <- function(model, ci_level = NULL) {
  pars <- tryCatch(
    mirt::coef(model, IRTpars = TRUE, simplify = TRUE),
    error = function(e) NULL
  )
  meta <- item_meta(model)
  types <- paste(unique(meta$itemtype), collapse = ", ")

  if (is.null(pars)) {
    stop(
      "mirt cannot convert this model to the IRT parameterization ",
      "(item types: ", types, "), so item locations are not available.",
      call. = FALSE
    )
  }
  if (!is_multigroup(model)) pars <- list(pars)

  columns <- colnames(pars[[1]]$items)
  if (!any(grepl("^b[0-9]*$", columns))) {
    stop(
      "This model has no item location (difficulty or threshold) ",
      "parameters (item types: ", types, "). ",
      "Nominal-response items, for example, have unordered categories ",
      "and therefore no difficulties.",
      call. = FALSE
    )
  }
  # mirt calls the discrimination of gpcmIRT items "a1". In nominal items, "a1"
  # is something else: the slope of the first category.
  slope_a1 <- meta$item[meta$itemtype == "gpcmIRT"]
  columns <- grep("^(a1?|b[0-9]*|g|u)$", columns, value = TRUE)

  uncertainty <- parameter_uncertainty(model, ci_level)
  if (!is.null(ci_level)) {
    intervals <- mirt::coef(model, IRTpars = TRUE, CI = ci_level)
    if (!is_multigroup(model)) intervals <- list(intervals)
  }
  values <- mirt::mod2values(model)

  by_group(model, function(g) {
    items <- pars[[g]]$items
    out <- data.frame(
      item = rep(rownames(items), times = length(columns)),
      column = rep(columns, each = nrow(items)),
      value = as.vector(items[, columns, drop = FALSE]),
      stringsAsFactors = FALSE
    )
    out <- out[!is.na(out$value) &
                 (out$column != "a1" | out$item %in% slope_a1), , drop = FALSE]
    out$parameter <- sub("^a1$", "a", out$column)

    in_group <- values[values$group == unique(values$group)[g], ]
    out$fixed <- mapply(function(item, parameter) {
      rows <- in_group[in_group$item == item, ]
      # A location depends on both the slope and the intercepts.
      rows <- rows[if (startsWith(parameter, "b")) !rows$name %in% c("g", "u")
                   else rows$name == c(a = "a1", g = "g", u = "u")[[parameter]], ]
      !any(rows$est)
    }, out$item, out$parameter, USE.NAMES = FALSE)

    if (!is.null(ci_level)) {
      # One matrix per item: rows estimate, lower limit, upper limit.
      limit <- function(row) {
        as.numeric(mapply(function(item, column) {
          intervals[[g]][[item]][row, column]
        }, out$item, out$column, USE.NAMES = FALSE))
      }
      out$lower <- limit(2)
      out$upper <- limit(3)
      # mirt's symmetric intervals for the asymptotes can leave the range from 0
      # to 1. The covariance matrix refers to their logits.
      for (row in which(out$parameter %in% c("g", "u") & !out$fixed)) {
        k <- uncertainty$values$column[
          uncertainty$values$group == in_group$group[1] &
            uncertainty$values$item == out$item[row] &
            uncertainty$values$name == out$parameter[row]
        ]
        value <- out$value[row]
        se <- sqrt(uncertainty$V[k, k]) * value * (1 - value)
        out[row, c("lower", "upper")] <- limits_bounded(value, se, ci_level, 0, 1)
      }
    }
    out$column <- NULL
    out
  })
}

# The location parameters (b, b1, b2, ...) only.
location_data <- function(model, ci_level = NULL) {
  d <- parameter_data(model, ci_level)
  d <- d[startsWith(d$parameter, "b"), , drop = FALSE]
  rownames(d) <- NULL
  d
}

# Threshold names in order: "b" first, then "b1", "b2", ..., "b10".
threshold_levels <- function(parameter) {
  unique(parameter[order(nchar(parameter), parameter)])
}

# Several models ------------------------------------------------------------------

# The models to compare, as a list named by their labels. They are given either
# one by one (`first`, `second` and `further`, with the `expressions` they were
# passed as) or as a list in `first`.
compared_models <- function(first, second, further, expressions, labels = NULL) {
  if (is.list(first) && !is.data.frame(first)) {
    if (!is.null(second) || length(further) > 0) {
      stop("Pass the models either one by one or as a single list, not both.",
           call. = FALSE)
    }
    models <- first
    args <- paste0("model1[[", seq_along(models), "]]")
    default <- names(models)
    if (is.null(default)) default <- rep("", length(models))
    default[default == ""] <- paste("Model", seq_along(models))[default == ""]
  } else {
    is_model <- vapply(further, inherits, logical(1),
                       what = c("SingleGroupClass", "MultipleGroupClass"))
    if (!all(is_model)) {
      stop(
        "All unnamed arguments must be models. Name the other arguments, ",
        "e.g. `theta_range = c(-3, 3)`.",
        call. = FALSE
      )
    }
    models <- c(if (!is.null(first)) list(first),
                if (!is.null(second)) list(second), unname(further))
    args <- paste0("model", seq_along(models))
    default <- expressions
    given <- names(further)
    if (!is.null(given)) {
      at <- length(models) - length(further) + which(given != "")
      default[at] <- given[given != ""]
    }
  }
  if (length(models) < 2) {
    stop("At least two models are needed for a comparison.", call. = FALSE)
  }
  if (length(models) > length(ggmirt_categorical)) {
    stop("At most ", length(ggmirt_categorical), " models can be compared, as ",
         "more colors cannot be told apart.", call. = FALSE)
  }
  for (i in seq_along(models)) check_model(models[[i]], arg = args[i])

  if (is.null(labels)) labels <- default
  if (length(labels) != length(models)) {
    stop("`labels` must have length ", length(models), ".", call. = FALSE)
  }
  labels <- as.character(labels)
  # Models with the same label are numbered.
  for (label in unique(labels[duplicated(labels)])) {
    same <- labels == label
    labels[same] <- paste(label, seq_len(sum(same)))
  }
  stats::setNames(models, labels)
}

# The expressions that the models were passed as, for their default labels.
# `call` is the matched call of a function with the arguments model1, model2
# and `...`, `arguments` the names of all of its arguments.
model_expressions <- function(call, arguments) {
  args <- as.list(call)[-1]
  named <- names(args)
  if (is.null(named)) named <- rep("", length(args))
  keep <- named %in% c("model1", "model2") |
    !named %in% arguments
  # match.call() puts model1 and model2 first, whatever the order in the call.
  vapply(args[keep], deparse1, character(1), USE.NAMES = FALSE)
}
