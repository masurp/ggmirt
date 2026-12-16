#' Table of item parameters and item fit
#'
#' Collects the parameters of all items, their confidence intervals and an item
#' fit statistic in one data frame with a row per item. With `format = TRUE`, the
#' values are rounded and turned into text for a publication.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`. It must be
#'   unidimensional and have item locations: nominal items and the item types
#'   `"grsm"` and `"sequential"` are not supported.
#' @param items numeric or character vector of the items to include (positions or
#'   names). All items by default. The fit statistics always refer to the whole
#'   test, and p-values are adjusted for all of its items.
#' @param ci logical; if `TRUE`, add confidence intervals. Needs a model fitted
#'   with `SE = TRUE`. Intervals of `g` and `u` are computed on the logit scale, so
#'   that they stay between 0 and 1. If one covers nearly this whole range, the
#'   data say little about the parameter.
#' @param ci_level confidence level, `.95` by default.
#' @param fit_stats item fit statistic: `"S_X2"` (default), `"infit"` (infit and
#'   outfit), `"X2"`, `"G2"` or `"PV_Q1"`, or `NULL` for a table without fit. See
#'   [itemfitPlot()] for which one to choose.
#' @param p.adjust method used to adjust the p-values for the number of items, see
#'   [stats::p.adjust()]. `"none"` by default.
#' @param format logical; if `TRUE`, return text that is ready to be printed, e.g.
#'   `"0.99 [0.64, 1.34]"`. By default, all values are numbers.
#' @param digits number of decimals if `format = TRUE`. The RMSEA and p-values
#'   always have three.
#' @param ... further arguments passed to `mirt::itemfit()`, e.g. `na.rm = TRUE`,
#'   which `"S_X2"` needs if there are missing responses.
#'
#' @return a data frame with one row per item (and group), in the order of the
#'   model or of `items`. The columns are
#'   \itemize{
#'     \item `item`, and `group` for multiple-group models;
#'     \item `a` (discrimination), `b` (difficulty) or `b1`, `b2`, ...
#'       (thresholds), and `g` and `u` (lower and upper asymptote) if any item
#'       has an asymptote other than 0 and 1;
#'     \item with `ci = TRUE`, the limits of each parameter, e.g. `a_lower` and
#'       `a_upper`, which are missing for fixed parameters;
#'     \item the fit statistic, `df`, `RMSEA` and `p`, or `infit` and `outfit`.
#'   }
#'   With `format = TRUE`, all columns are text, the intervals follow the
#'   estimates in brackets, and empty cells mean that an item does not have the
#'   parameter, or that its fit could not be computed (in short tests, S-X2 may
#'   have no degrees of freedom left).
#'
#' @seealso [itemInfoPlot()] with `ridges = TRUE` for a plot that shows where and how
#'   well each item measures, and [itemDist()] for the locations with intervals.
#'
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' data <- expand.table(LSAT7)
#' mod <- mirt(data, 1, SE = TRUE, verbose = FALSE)
#' itemParTable(mod)
#'
#' # Ready for a paper, e.g. with knitr::kable()
#' itemParTable(mod, ci = TRUE, p.adjust = "fdr", format = TRUE)
#'
#' # The numbers can be plotted, e.g. as a map of dichotomous items
#' library(ggplot2)
#' ggplot(itemParTable(mod), aes(b, a, label = item)) +
#'   geom_point() +
#'   geom_text(vjust = -1) +
#'   theme_ggmirt()
#'
itemParTable <- function(model,
                         items = NULL,
                         ci = FALSE,
                         ci_level = .95,
                         fit_stats = "S_X2",
                         p.adjust = "none",
                         format = FALSE,
                         digits = 2,
                         ...) {

  check_model(model, groups = TRUE)
  if (!is.logical(format) || length(format) != 1 || is.na(format)) {
    stop("`format` must be `TRUE` or `FALSE`.", call. = FALSE)
  }
  if (!is.numeric(digits) || length(digits) != 1 || is.na(digits) ||
      digits < 0 || digits %% 1 != 0) {
    stop("`digits` must be a whole number, 0 or larger.", call. = FALSE)
  }
  if (!is.null(fit_stats)) check_fit_stats(model, fit_stats, "in this table")
  names <- item_meta(model)$item[unique(resolve_items(model, items))]

  d <- parameter_data(model, requested_level(ci, ci_level))
  # Asymptotes that are fixed to 0 and 1 in all items are not worth a column.
  # Decided for the whole model, so that the columns do not depend on `items`.
  trivial <- function(parameter, value) {
    x <- d[d$parameter == parameter, ]
    all(x$fixed & x$value == value)
  }
  parameters <- c("a", threshold_levels(grep("^b", d$parameter, value = TRUE)),
                  if (!trivial("g", 0)) "g", if (!trivial("u", 1)) "u")

  groups <- group_names(model)
  out <- data.frame(item = rep(names, times = length(groups)),
                    group = rep(groups, each = length(names)),
                    stringsAsFactors = FALSE)
  for (parameter in parameters) {
    x <- d[d$parameter == parameter, ]
    row <- match_rows(out, x)
    out[[parameter]] <- x$value[row]
    if (isTRUE(ci)) {
      out[[paste0(parameter, "_lower")]] <- x$lower[row]
      out[[paste0(parameter, "_upper")]] <- x$upper[row]
    }
  }

  if (!is.null(fit_stats)) {
    fit <- tryCatch(
      fit_data(model, fit_stats, p.adjust, ...),
      error = function(e) {
        stop("The item fit could not be computed: ", conditionMessage(e),
             "\nUse `fit_stats = NULL` for a table without fit.", call. = FALSE)
      }
    )
    row <- match_rows(out, fit)
    if (fit_stats == "infit") {
      out$infit <- fit$infit[row]
      out$outfit <- fit$outfit[row]
    } else {
      out[[fit_stats]] <- fit[[fit_stats]][row]
      for (column in c("df", "RMSEA", "p")) {
        out[[column]] <- fit[[paste0(column, ".", fit_stats)]][row]
      }
    }
  }

  if (!is_multigroup(model)) out$group <- NULL
  if (format) format_parameters(out, parameters, ci, digits) else out
}

# For each row of `x`, the row of `y` with the same item and group.
match_rows <- function(x, y) {
  key <- function(d) paste(d$group, d$item, sep = "\r")
  match(key(x), key(y))
}

format_parameters <- function(d, parameters, ci, digits) {
  out <- data.frame(Item = d$item, stringsAsFactors = FALSE)
  if (!is.null(d$group)) out$Group <- d$group
  for (parameter in parameters) {
    text <- format_number(d[[parameter]], digits)
    if (isTRUE(ci)) {
      lower <- d[[paste0(parameter, "_lower")]]
      upper <- d[[paste0(parameter, "_upper")]]
      text <- ifelse(is.na(lower) | is.na(upper), text, paste0(
        text, " [", format_number(lower, digits), ", ",
        format_number(upper, digits), "]"
      ))
    }
    out[[parameter]] <- text
  }
  for (column in setdiff(intersect(c("infit", "outfit", names(fit_labels)),
                                   names(d)), parameters)) {
    label <- if (column %in% names(fit_labels)) fit_labels[[column]] else
      c(infit = "Infit", outfit = "Outfit")[[column]]
    out[[label]] <- format_number(d[[column]], digits)
  }
  if (!is.null(d$df)) {
    out$df <- format_number(d$df, 0)
    out$RMSEA <- format_number(d$RMSEA, 3)
    out$p <- format_p(d$p)
  }
  out
}

# Fixed number of decimals, "" if missing, and no "-0.00".
format_number <- function(x, digits) {
  text <- sprintf("%.*f", as.integer(digits), x)
  text <- sub("^-(0(\\.0+)?)$", "\\1", text)
  ifelse(is.na(x), "", text)
}

# p-values in APA style: three decimals without a leading zero.
format_p <- function(p) {
  text <- sub("^0", "", sprintf("%.3f", p))
  text[which(p < .001)] <- "< .001"
  text[which(p > .999)] <- "> .999"
  ifelse(is.na(p), "", text)
}
