# Internal helpers that turn a fitted mirt model into tidy data frames.
#
# Every plot function in the package goes through these helpers instead of
# reading model slots itself, so that support for an item type is decided in
# one place. They rely on mirt's item-level API (extract.item(), probtrace(),
# iteminfo()), which works for every item type mirt can fit.

# Validate the model object -------------------------------------------------

check_model <- function(model, unidimensional = TRUE,
                        arg = deparse(substitute(model))) {
  if (!inherits(model, "SingleGroupClass")) {
    stop(
      "`", arg, "` must be a model fitted with `mirt::mirt()` ",
      "(class `SingleGroupClass`), not an object of class `",
      class(model)[1], "`.",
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
# dichotomous, and whether the row is the item's highest category (`top`).
# Item is a factor in the order the items were requested.
trace_data <- function(model, theta, items = NULL) {
  idx <- resolve_items(model, items)
  meta <- item_meta(model)
  Theta <- matrix(theta)

  out <- lapply(idx, function(i) {
    P <- mirt::probtrace(mirt::extract.item(model, i), Theta)
    categories <- meta$min[i] + seq_len(ncol(P)) - 1
    data.frame(
      item = meta$item[i],
      theta = rep(theta, times = ncol(P)),
      category = rep(as.character(categories), each = length(theta)),
      prob = as.vector(P),
      dichotomous = meta$K[i] == 2,
      top = rep(categories == max(categories), each = length(theta)),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, out)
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

# Long data frame of item information: item, theta, info.
info_data <- function(model, theta, items = NULL) {
  idx <- resolve_items(model, items)
  meta <- item_meta(model)
  Theta <- matrix(theta)

  out <- lapply(idx, function(i) {
    data.frame(
      item = meta$item[i],
      theta = theta,
      info = as.vector(mirt::iteminfo(mirt::extract.item(model, i), Theta)),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, out)
  out$item <- factor(out$item, levels = meta$item[idx])
  out
}

# Item locations ----------------------------------------------------------------

# Long data frame of item location (difficulty / threshold) parameters in the
# IRT parameterization: item, parameter ("b" for dichotomous items, "b1", "b2",
# ... for thresholds of polytomous items), and value.
location_data <- function(model) {
  pars <- tryCatch(
    mirt::coef(model, IRTpars = TRUE, simplify = TRUE)$items,
    error = function(e) NULL
  )
  types <- unique(mirt::extract.mirt(model, "itemtype"))

  if (is.null(pars)) {
    stop(
      "mirt cannot convert this model to the IRT parameterization ",
      "(item types: ", paste(types, collapse = ", "), "), so item locations ",
      "are not available.",
      call. = FALSE
    )
  }

  b_cols <- grep("^b[0-9]*$", colnames(pars), value = TRUE)
  if (length(b_cols) == 0) {
    stop(
      "This model has no item location (difficulty or threshold) ",
      "parameters (item types: ", paste(types, collapse = ", "), "). ",
      "Nominal-response items, for example, have unordered categories ",
      "and therefore no difficulties.",
      call. = FALSE
    )
  }

  out <- data.frame(
    item = rep(rownames(pars), times = length(b_cols)),
    parameter = rep(b_cols, each = nrow(pars)),
    value = as.vector(pars[, b_cols, drop = FALSE]),
    stringsAsFactors = FALSE
  )
  out <- out[!is.na(out$value), , drop = FALSE]
  rownames(out) <- NULL
  out
}
