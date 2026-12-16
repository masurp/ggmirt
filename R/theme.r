#' The ggmirt plot theme
#'
#' The theme used by all plots in ggmirt: a minimal theme with hairline major
#' gridlines, grey axis text, bold left-aligned titles, and the legend on top.
#' Add it to your own plots to match ggmirt's style, or override parts of it
#' with [ggplot2::theme()].
#'
#' @param base_size base font size, in points.
#' @param base_family base font family.
#'
#' @return a ggplot2 theme.
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   theme_ggmirt()
#'
theme_ggmirt <- function(base_size = 11, base_family = "") {
  col <- ggmirt_colors
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = col$grid, linewidth = .3),
      axis.line.x = ggplot2::element_line(colour = col$baseline, linewidth = .3),
      axis.text = ggplot2::element_text(colour = col$ink2, size = ggplot2::rel(.85)),
      axis.title = ggplot2::element_text(colour = col$ink2, size = ggplot2::rel(.9)),
      plot.title = ggplot2::element_text(
        colour = col$ink, face = "bold", size = ggplot2::rel(1.1),
        margin = ggplot2::margin(b = 4)
      ),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(
        colour = col$ink2, margin = ggplot2::margin(b = 6)
      ),
      plot.caption = ggplot2::element_text(
        colour = col$ink2, hjust = 0, size = ggplot2::rel(.8)
      ),
      plot.caption.position = "plot",
      strip.text = ggplot2::element_text(
        colour = col$ink, face = "bold", hjust = 0, size = ggplot2::rel(.9)
      ),
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_text(colour = col$ink2, size = ggplot2::rel(.85)),
      legend.text = ggplot2::element_text(colour = col$ink2, size = ggplot2::rel(.85)),
      panel.spacing = ggplot2::unit(1, "lines")
    )
}

# Design tokens ---------------------------------------------------------------
#
# Colors follow the package logo (dusty rose, maroon). Each color has one job:
# - accent: single-series marks (lines, item points)
# - fill: large areas (histograms), light so they stay in the background
# - ordinal ramp: ordered categories (response categories, thresholds)
# - categorical: unordered identity (items, models), at most 8
# - sequential: a continuous magnitude (the probability on a surface)
# - diverging: deviation in two directions (residual correlations)
# - critical vs neutral: status (misfit vs fit)
# The ordinal ramp and the categorical palette were checked for color-vision
# deficiency separation and contrast against a white background.

ggmirt_colors <- list(
  accent = "#A3302F",
  fill = "#E8B4AF",
  ink = "#191919",
  ink2 = "#666666",
  grid = "#e7e7e7",
  baseline = "#c2c2c2",
  reference = "#8c8c8c",
  critical = "#dc3c3d",
  neutral = "#c9c9c9",
  many = "#8c8c8c"
)

# Line width for curves (about 2 px at typical sizes).
ggmirt_linewidth <- .7

ggmirt_categorical <- c("#257de0", "#f47230", "#00b894", "#f2a600",
                        "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")

ordinal_colors <- function(n) {
  grDevices::colorRampPalette(c("#E08A84", "#A3302F", "#4E0A10"))(n)
}

# Continuous magnitudes: the ordinal ramp with a near-white low end, so that
# low values recede. Lightness falls monotonically.
ggmirt_sequential <- c("#FBEDEB", "#E08A84", "#A3302F", "#4E0A10")

# Deviations from a midpoint in either direction: two hues of equal weight and
# a neutral middle.
ggmirt_diverging <- c(low = "#2A66A8", mid = "#F5F5F5", high = "#A3302F")

# Ordered categories (response categories, thresholds): one hue, light to
# dark, with the lightest step still visible on white.
scale_color_ordinal <- function(n, ...) {
  ggplot2::scale_color_manual(values = ordinal_colors(n), ...)
}

scale_fill_ordinal <- function(n, ...) {
  ggplot2::scale_fill_manual(values = ordinal_colors(n), ...)
}

# Unordered items, groups or models. Past eight, hues can no longer be told apart, so
# all lines become grey; use `items` or facets to compare items instead.
item_colors <- function(n) {
  if (n <= length(ggmirt_categorical)) {
    ggmirt_categorical[seq_len(n)]
  } else {
    rep(ggmirt_colors$many, n)
  }
}

scale_color_items <- function(n, ...) {
  ggplot2::scale_color_manual(values = item_colors(n), ...)
}

scale_fill_items <- function(n, ...) {
  ggplot2::scale_fill_manual(values = item_colors(n), ...)
}
