#' Tidy data behind the plots
#'
#' These functions return the values that the plots of ggmirt show, as data
#' frames in long format: one row per point of a curve, or per parameter. Use
#' them to build your own plots, to report values at certain levels of theta, or
#' to combine several models.
#'
#' \tabular{ll}{
#'   \strong{Function} \tab \strong{Values of} \cr
#'   `traceData()` \tab [tracePlot()]: probability of each response category \cr
#'   `itemInfoData()` \tab [itemInfoPlot()]: item information \cr
#'   `itemScoreData()` \tab [itemScorePlot()]: expected item score \cr
#'   `testCurveData()` \tab [testInfoPlot()], [conRelPlot()], [scaleCharPlot()] \cr
#'   `itemParData()` \tab [itemDist()], [itemParTable()]: item parameters
#' }
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`. It must be
#'   unidimensional. `itemParData()` also needs item locations: nominal items and
#'   the item types `"grsm"` and `"sequential"` are not supported.
#' @param items items to include, as indices or names. Defaults to all items.
#' @param theta_range numeric vector of length 2. The curves are computed from
#'   its lower to its upper end in steps of .01.
#' @param theta numeric vector of the values of theta at which to compute the
#'   curves, e.g. `c(-1, 0, 1)`. Replaces `theta_range` if given.
#' @param ci logical; if `TRUE`, add the confidence limits `lower` and `upper`.
#'   Needs a model fitted with `SE = TRUE`.
#' @param ci_level confidence level, `.95` by default.
#' @param what the test-level curves to return, one or several of `"info"` (test
#'   information), `"se"` (standard error of measurement), `"reliability"`
#'   (conditional reliability) and `"score"` (expected sum score). All by default.
#'
#' @return a data frame. All functions add the column `group` for multiple-group
#'   models, and `lower` and `upper` if `ci = TRUE`. The other columns are
#'   \itemize{
#'     \item `traceData()`: `item`, `theta`, `category` (the response value) and
#'       `prob`;
#'     \item `itemInfoData()`: `item`, `theta` and `info`;
#'     \item `itemScoreData()`: `item`, `theta` and `score`;
#'     \item `testCurveData()`: `curve` (see `what`), `theta` and `value`;
#'     \item `itemParData()`: `item`, `parameter` (`"a"`; `"b"` or `"b1"`,
#'       `"b2"`, ... for thresholds; `"g"` and `"u"` for the asymptotes), `value`
#'       and `fixed` (whether the parameter was fixed instead of estimated; such
#'       parameters have no confidence limits).
#'   }
#'   `item`, `category` and `curve` are factors, in the order of the model or of
#'   the arguments.
#'
#' @seealso [itemParTable()] for a table of the item parameters with one row per
#'   item, and
#'   \href{https://masurp.github.io/ggmirt/articles/uncertainty.html}{Understanding the uncertainty}
#'   for what the confidence limits include.
#'
#' @name model-data
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' data <- expand.table(LSAT7)
#' mod <- mirt(data, 1, SE = TRUE, verbose = FALSE)
#'
#' head(traceData(mod))
#'
#' # Values at certain levels of theta, with confidence limits
#' itemInfoData(mod, items = 1:2, theta = c(-1, 0, 1), ci = TRUE)
#' testCurveData(mod, what = c("se", "reliability"), theta = 0)
#'
#' itemParData(mod)
#'
#' # The data frames can be plotted directly
#' library(ggplot2)
#' ggplot(itemScoreData(mod), aes(theta, score, color = item)) +
#'   geom_line() +
#'   theme_ggmirt()
#'
NULL

#' @rdname model-data
#' @export
traceData <- function(model, items = NULL, theta_range = c(-4, 4), theta = NULL,
                      ci = FALSE, ci_level = .95) {
  check_model(model, groups = TRUE)
  d <- trace_data(model, theta_values(theta, theta_range), items,
                  requested_level(ci, ci_level))
  exported_data(d, c("item", "theta", "category", "prob"))
}

#' @rdname model-data
#' @export
itemInfoData <- function(model, items = NULL, theta_range = c(-4, 4),
                         theta = NULL, ci = FALSE, ci_level = .95) {
  check_model(model, groups = TRUE)
  d <- info_data(model, theta_values(theta, theta_range), items,
                 requested_level(ci, ci_level))
  exported_data(d, c("item", "theta", "info"))
}

#' @rdname model-data
#' @export
itemScoreData <- function(model, items = NULL, theta_range = c(-4, 4),
                          theta = NULL, ci = FALSE, ci_level = .95) {
  check_model(model, groups = TRUE)
  d <- score_data(model, theta_values(theta, theta_range), items,
                  requested_level(ci, ci_level))
  exported_data(d, c("item", "theta", "score"))
}

#' @rdname model-data
#' @export
testCurveData <- function(model,
                          what = c("info", "se", "reliability", "score"),
                          theta_range = c(-4, 4), theta = NULL,
                          ci = FALSE, ci_level = .95) {
  check_model(model, groups = TRUE)
  curves <- c("info", "se", "reliability", "score")
  if (!is.character(what) || length(what) == 0 || !all(what %in% curves)) {
    stop("`what` must contain one or more of ",
         paste0("\"", curves, "\"", collapse = ", "), ".", call. = FALSE)
  }
  what <- unique(what)
  theta <- theta_values(theta, theta_range)
  level <- requested_level(ci, ci_level)
  d <- do.call(rbind, lapply(what, function(curve) {
    data.frame(curve = curve, test_data(model, theta, curve, level),
               stringsAsFactors = FALSE)
  }))
  d$curve <- factor(d$curve, levels = what)
  exported_data(d, c("curve", "theta", "value"))
}

#' @rdname model-data
#' @export
itemParData <- function(model, items = NULL, ci = FALSE, ci_level = .95) {
  check_model(model, groups = TRUE)
  names <- item_meta(model)$item[unique(resolve_items(model, items))]
  d <- parameter_data(model, requested_level(ci, ci_level))
  d <- d[d$item %in% names, , drop = FALSE]
  d$item <- factor(d$item, levels = names)
  d <- d[order(d$group, d$item), , drop = FALSE]
  exported_data(d, c("item", "parameter", "value", "fixed"))
}

# The values of theta to compute curves at: `theta` if given, else the grid
# over `theta_range`.
theta_values <- function(theta, theta_range) {
  if (is.null(theta)) {
    return(theta_grid(theta_range))
  }
  if (!is.numeric(theta) || length(theta) == 0 || any(!is.finite(theta))) {
    stop("`theta` must be a vector of numbers, e.g. `c(-1, 0, 1)`.",
         call. = FALSE)
  }
  theta
}

# Columns in a fixed order, without those that only the plots need. The group
# is kept for multiple-group models only.
exported_data <- function(d, columns) {
  if (nlevels(d$group) > 1) columns <- append(columns, "group", after = 1)
  d <- d[, c(columns, intersect(c("lower", "upper"), names(d))), drop = FALSE]
  rownames(d) <- NULL
  d
}
