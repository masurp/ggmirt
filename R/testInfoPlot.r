#' Plotting test information curve
#'
#' Takes a fitted mirt model and plots the test information curve and the
#' standard error of measurement, \eqn{SE(\theta) = 1/\sqrt{I(\theta)}}, as two
#' panels sharing the theta axis. Each panel has its own y-axis, so both
#' curves are read off their true scale.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param adj_factor deprecated and ignored. It scaled the standard error to
#'   overlay it on the information curve with a secondary axis; the two
#'   curves are now shown in separate panels.
#' @param title title for the plot.
#' @param ci logical; if `TRUE`, draw pointwise confidence bands that show how
#'   uncertain the curves are, given the standard errors of the item
#'   parameters (delta method). Needs a model fitted with `SE = TRUE`.
#' @param ci_level confidence level, `.95` by default.
#'
#' @section How to read this plot:
#' The upper panel shows how much information the test provides at each level
#' of theta, the lower panel the resulting standard error of measurement. The
#' test measures most precisely where information peaks and the standard error
#' is lowest. A narrow peak means that the test is precise only for a small
#' range of theta. Compare the peak with the person distribution (see
#' [personDist()]) to judge whether the test is precise where the people are.
#' For multiple-group models, there is one curve per group.
#'
#' @return a ggplot object.
#' @seealso \href{https://masurp.github.io/ggmirt/articles/uncertainty.html}{Understanding the uncertainty}
#'   explains what the confidence intervals include and what they leave out.
#'
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' data <- expand.table(LSAT7)
#' mod <- mirt(data, 1, verbose = FALSE)
#' testInfoPlot(mod)
#'
#' # Confidence band (needs standard errors)
#' mod_se <- mirt(data, 1, SE = TRUE, verbose = FALSE)
#' testInfoPlot(mod_se, ci = TRUE)
#'
testInfoPlot <- function(model,
                         theta_range = c(-4, 4),
                         adj_factor = NULL,
                         title = "Test Information Curve",
                         ci = FALSE,
                         ci_level = .95) {

  check_model(model, groups = TRUE)
  warn_adj_factor(adj_factor)
  theta <- theta_grid(theta_range)
  ci_level <- requested_level(ci, ci_level)

  information <- test_data(model, theta, "info", ci_level)
  standard_error <- test_data(model, theta, "se", ci_level)
  d <- rbind(information, standard_error)
  d$key <- factor(rep(c("Information", "Standard error"),
                      c(nrow(information), nrow(standard_error))),
                  levels = c("Information", "Standard error"))
  names(d)[names(d) == "theta"] <- "Theta"

  curve_plot(d, "Theta", "value") +
    ggplot2::facet_wrap(
      ~key, ncol = 1, scales = "free_y",
      # Plotmath, like the axis labels, so theta renders on every device
      # (a literal theta fails on pdf() with its default fonts).
      labeller = ggplot2::as_labeller(c(
        Information = "Information~~I(theta)",
        `Standard error` = "Standard~error~~SE(theta)"
      ), default = ggplot2::label_parsed)
    ) +
    ggplot2::labs(x = expression(theta), y = NULL, title = title) +
    theme_ggmirt()
}

warn_adj_factor <- function(adj_factor) {
  if (!is.null(adj_factor)) {
    warning(
      "`adj_factor` is deprecated and ignored; information and standard ",
      "error are now shown in separate panels.",
      call. = FALSE
    )
  }
}
