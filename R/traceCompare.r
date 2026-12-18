#' Comparing item characteristic curves of several models
#'
#' Takes two or more mirt models that were fitted to the same items and draws
#' their item characteristic curves on top of each other, one panel per item.
#' This shows what a more complex model changes, e.g. a 2PL or 3PL model
#' compared with a Rasch model.
#'
#' @param model1 an object of class `SingleGroupClass` returned by `mirt()`, or a
#'   list of such models, whose names are used as labels.
#' @param model2 an object of class `SingleGroupClass` returned by `mirt()`.
#' @param ... further models, up to eight in total. If models are named, e.g.
#'   `Rasch = mod3`, the names are used as labels (this works for all models:
#'   `traceCompare(Rasch = mod1, "2PL" = mod2)`). All other arguments must be
#'   named.
#' @param items items to plot, as indices or names in `model1`. Defaults to all
#'   of its items. They must be part of every model, under the same name and with
#'   the same response categories.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param title title for the plot.
#' @param labels character vector naming the models in the legend, one label
#'   per model. Defaults to the expressions that the models were passed as.
#'
#' @section How to read this plot:
#' Each color is a model. Where the curves of an item coincide, the models
#' describe it in the same way, and the simpler model is sufficient for this
#' item. Curves that differ in steepness point to an item whose discrimination
#' deviates from the others (Rasch against 2PL). Curves that differ on the left
#' only, with one of them levelling off above 0, point to guessing (2PL against
#' 3PL).
#'
#' The plot shows how the models differ, not which one is right. To see which
#' curve the data follow, use `tracePlot(model, empirical = TRUE)`, and compare
#' the fit of the models with `anova()`.
#'
#' For dichotomous items, the probability of the higher (correct) response is
#' shown. Each response category of a polytomous item gets its own panel.
#'
#' @return a ggplot object.
#' @seealso [testInfoCompare()] to compare the test information of several
#'   models.
#'
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' data <- expand.table(LSAT7)
#' rasch <- mirt(data, 1, itemtype = "Rasch", verbose = FALSE)
#' two_pl <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)
#' traceCompare(rasch, two_pl)
#' traceCompare(rasch, two_pl, items = 3, labels = c("Rasch", "2PL"))
#'
#' # Polytomous items: one panel per response category
#' graded <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
#' gpcm <- mirt(Science, 1, itemtype = "gpcm", verbose = FALSE)
#' traceCompare(graded, gpcm, items = 1:2)
#'
traceCompare <- function(model1, model2, ...,
                         items = NULL,
                         theta_range = c(-4, 4),
                         title = "Item Characteristic Curves",
                         labels = NULL) {

  models <- compared_models(
    if (!missing(model1)) model1, if (!missing(model2)) model2, list(...),
    model_expressions(match.call(), names(formals())), labels
  )
  theta <- theta_grid(theta_range)
  first <- models[[1]]
  names <- item_meta(first)$item[unique(resolve_items(first, items))]

  d <- do.call(rbind, lapply(names(models), function(label) {
    missing <- setdiff(names, item_meta(models[[label]])$item)
    if (length(missing) > 0) {
      stop(
        "Not part of the model \"", label, "\": ",
        paste(missing, collapse = ", "), ". Use `items` to select items that ",
        "all models have in common.",
        call. = FALSE
      )
    }
    data.frame(model = label, trace_data(models[[label]], theta, names),
               stringsAsFactors = FALSE)
  }))
  d$model <- factor(d$model, levels = names(models))
  d$category <- as.character(d$category)

  # A curve is only comparable if it belongs to the same response.
  categories <- function(x) paste(sort(unique(x)), collapse = " ")
  sets <- tapply(d$category, list(d$item, d$model), categories)
  differing <- rownames(sets)[apply(sets, 1, function(x) length(unique(x)) > 1)]
  if (length(differing) > 0) {
    stop("The models have different response categories for: ",
         paste(differing, collapse = ", "), ".", call. = FALSE)
  }

  # Dichotomous items: the higher response only. Polytomous items: one panel
  # per response category.
  d <- d[d$top | !d$dichotomous, , drop = FALSE]
  d$panel <- ifelse(d$dichotomous, as.character(d$item),
                    paste0(d$item, ": ", d$category))
  d$panel <- factor(d$panel, levels = unique(d$panel))

  # Items with the same number of categories form the rows of a grid.
  K <- tapply(d$category, d$item, function(x) length(unique(x)))
  columns <- if (all(d$dichotomous) || length(unique(K)) > 1) NULL else K[[1]]

  ggplot2::ggplot(d, ggplot2::aes(
    x = .data[["theta"]], y = .data[["prob"]], color = .data[["model"]]
  )) +
    ggplot2::geom_line(linewidth = ggmirt_linewidth) +
    ggplot2::facet_wrap(~panel, ncol = columns) +
    scale_color_items(length(models)) +
    ggplot2::scale_y_continuous(limits = c(0, 1), breaks = c(0, .5, 1)) +
    ggplot2::labs(x = expression(theta), y = expression(P(theta)),
                  title = title) +
    theme_ggmirt() +
    ggplot2::theme(legend.title = ggplot2::element_blank())
}
