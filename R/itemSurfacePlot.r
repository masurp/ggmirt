#' Plotting item characteristic surfaces
#'
#' Takes a fitted multidimensional mirt model and plots item characteristic
#' surfaces: the probability of a response as a function of two latent
#' dimensions. It is the counterpart of [tracePlot()] for models with more
#' than one dimension. The surface is drawn in perspective with ggplot2 alone,
#' so the result is an ordinary ggplot.
#'
#' For dichotomous items, the surface shows the probability of a correct
#' (highest-category) response. For polytomous items, there is one surface per
#' response category, each in its own panel.
#'
#' The surfaces are drawn from the model's parameters as returned by `coef()`.
#' For exploratory models these are the unrotated parameters, not the rotated
#' loadings that `summary()` reports.
#'
#' A surface can show two dimensions only. For models with more than two, the
#' dimensions to plot are chosen with `dims` and all others are held constant
#' at `fixed`.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`,
#'   with at least two latent dimensions.
#' @param items items to plot, as indices or names. Defaults to all items.
#'   Each item gets its own panel.
#' @param theta_range numeric vector of length 2 giving the range of both
#'   theta axes.
#' @param title title for the plot.
#' @param dims the two latent dimensions to plot, as indices. The first is
#'   drawn as \eqn{\theta_1}{theta1}'s axis, the second as
#'   \eqn{\theta_2}{theta2}'s.
#' @param fixed value at which all dimensions not in `dims` are held.
#' @param azimuth angle in degrees by which the surface is rotated around its
#'   vertical axis. Change it if the surface hides its own slope.
#' @param elevation angle in degrees from which the surface is viewed, between
#'   0 (from the side) and 90 (from above).
#' @param resolution number of mesh cells along each theta axis.
#'
#' @section How to read this plot:
#' The height and the color of the surface both show the probability of the
#' response. The surface rises along each dimension the item depends on. If
#' it rises along one axis only, the item measures that dimension alone. If it
#' rises along both, a low value on one dimension can be offset by a high
#' value on the other. The steeper the rise along an axis, the better the item
#' discriminates on that dimension.
#'
#' @return a ggplot object. Its data hold the four corners of every mesh
#'   cell, with their coordinates on the latent dimensions (`theta1`,
#'   `theta2`), the probability (`prob`) and the position on the page (`x`,
#'   `y`).
#' @seealso [tracePlot()] for unidimensional models.
#' @export
#'
#' @examples
#' \donttest{
#' library(mirt)
#' library(ggmirt)
#'
#' data <- sim_irt(500, 8, seed = 3)
#' mod <- mirt(data, 2, verbose = FALSE)
#' # These items fall along the first dimension. Seen from the default angle
#' # (azimuth = 35), such a surface hides its own slope, so it is turned.
#' itemSurfacePlot(mod, items = 1:2, azimuth = 215)
#'
#' # A single item from higher up
#' itemSurfacePlot(mod, items = 1, azimuth = 215, elevation = 45)
#' }
#'
itemSurfacePlot <- function(model,
                            items = NULL,
                            theta_range = c(-4, 4),
                            title = "Item Characteristic Surfaces",
                            dims = c(1, 2),
                            fixed = 0,
                            azimuth = 35,
                            elevation = 25,
                            resolution = 20) {

  check_model(model, unidimensional = FALSE)
  nfact <- mirt::extract.mirt(model, "nfact")
  if (nfact < 2) {
    stop(
      "`itemSurfacePlot()` needs a model with at least two latent ",
      "dimensions, but `model` has one. Use `tracePlot()` for ",
      "unidimensional models.",
      call. = FALSE
    )
  }
  theta_grid(theta_range, by = diff(theta_range))
  is_number <- function(x) is.numeric(x) && length(x) == 1 && is.finite(x)
  if (!is.numeric(dims) || length(dims) != 2 || anyNA(dims) ||
      any(dims < 1 | dims > nfact | dims %% 1 != 0) || dims[1] == dims[2]) {
    stop(
      "`dims` must be two different whole numbers between 1 and ", nfact,
      ", the number of latent dimensions.",
      call. = FALSE
    )
  }
  if (!is_number(fixed)) {
    stop("`fixed` must be a single number.", call. = FALSE)
  }
  if (!is_number(azimuth)) {
    stop("`azimuth` must be a single number (degrees).", call. = FALSE)
  }
  if (!is_number(elevation) || elevation < 0 || elevation > 90) {
    stop("`elevation` must be a single number between 0 and 90 (degrees).",
         call. = FALSE)
  }
  if (!is_number(resolution) || resolution < 1 || resolution %% 1 != 0) {
    stop("`resolution` must be a whole number of at least 1.", call. = FALSE)
  }

  nodes <- seq(theta_range[1], theta_range[2], length.out = resolution + 1)
  d <- surface_data(model, nodes, items, dims, fixed)
  project <- function(theta1, theta2, z) {
    surface_project(theta1, theta2, z, theta_range, azimuth, elevation)
  }

  # Mesh cells: the four corner nodes of each cell, counter-clockwise. Node
  # (i, j) is row (j - 1) * (resolution + 1) + i of a panel's data.
  cells <- expand.grid(i = seq_len(resolution), j = seq_len(resolution))
  n_cells <- nrow(cells)
  node <- (rep(cells$j, each = 4) + c(0, 0, 1, 1) - 1) * (resolution + 1) +
    rep(cells$i, each = 4) + c(0, 1, 1, 0)
  n_panels <- nlevels(d$panel)
  rows <- rep((seq_len(n_panels) - 1) * (resolution + 1)^2, each = length(node)) +
    rep(node, times = n_panels)
  mesh <- d[rows, , drop = FALSE]
  rownames(mesh) <- NULL
  mesh$cell <- rep(rep(seq_len(n_cells), each = 4), times = n_panels)
  # A cell is colored by the mean probability of its corners.
  mesh$height <- rep(rowMeans(matrix(mesh$prob, ncol = 4, byrow = TRUE)), each = 4)
  projected <- project(mesh$theta1, mesh$theta2, mesh$prob)
  mesh$x <- projected$x
  mesh$y <- projected$y
  # Cells are drawn from the back to the front, so that nearer parts of the
  # surface cover those behind them. ggplot2 draws polygons in the order of
  # their group. The distance of a cell depends on its position on the floor
  # only, so the order is the same in every panel.
  cell_depth <- rowMeans(matrix(projected$depth[seq_len(4 * n_cells)],
                                ncol = 4, byrow = TRUE))
  mesh$group <- rep((seq_len(n_panels) - 1) * n_cells, each = 4 * n_cells) +
    rep(rep(rank(-cell_depth, ties.method = "first"), each = 4), times = n_panels)

  axes <- surface_axes(theta_range, dims, project)
  per_panel <- function(df) {
    merge(data.frame(panel = factor(levels(d$panel), levels = levels(d$panel))),
          df, by = NULL)
  }
  text_size <- 11 * .85 / ggplot2::.pt
  segment <- ggplot2::aes(.data[["x"]], .data[["y"]],
                          xend = .data[["xend"]], yend = .data[["yend"]])
  label <- ggplot2::aes(.data[["x"]], .data[["y"]], label = .data[["label"]],
                        hjust = .data[["hjust"]])

  ggplot2::ggplot(mesh, ggplot2::aes(.data[["x"]], .data[["y"]])) +
    ggplot2::geom_segment(data = per_panel(axes$walls), mapping = segment,
                          color = ggmirt_colors$grid, linewidth = .3) +
    ggplot2::geom_polygon(
      ggplot2::aes(group = .data[["group"]], fill = .data[["height"]]),
      color = "white", linewidth = .15
    ) +
    ggplot2::geom_segment(data = per_panel(axes$floor), mapping = segment,
                          color = ggmirt_colors$baseline, linewidth = .3) +
    ggplot2::geom_text(data = per_panel(axes$ticks), mapping = label,
                       size = text_size, color = ggmirt_colors$ink2) +
    ggplot2::geom_text(data = per_panel(axes$titles), mapping = label,
                       parse = TRUE, size = text_size * 1.1,
                       color = ggmirt_colors$ink2) +
    ggplot2::scale_fill_gradientn(
      colors = ggmirt_sequential, limits = c(0, 1), breaks = c(0, .5, 1),
      name = expression(P(theta))
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = .08)) +
    ggplot2::facet_wrap(~panel) +
    ggplot2::coord_equal(clip = "off") +
    ggplot2::labs(title = title) +
    theme_ggmirt() +
    ggplot2::theme(
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.line.x = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_blank()
    )
}

# Height of the surface (probability 1) relative to the width of the floor.
surface_height <- .6

# Parallel projection of points above the theta1-theta2 floor onto the page.
# The floor is centered, turned by `azimuth` around the vertical axis and then
# tilted towards the viewer by `elevation`. Returns the page coordinates
# (`x`, `y`) and `depth`, the distance from the viewer along the floor.
surface_project <- function(theta1, theta2, z, theta_range, azimuth, elevation) {
  a <- azimuth * pi / 180
  e <- elevation * pi / 180
  x0 <- theta1 - mean(theta_range)
  y0 <- theta2 - mean(theta_range)
  depth <- x0 * sin(a) + y0 * cos(a)
  data.frame(
    x = x0 * cos(a) - y0 * sin(a),
    y = z * surface_height * diff(theta_range) * cos(e) + depth * sin(e),
    depth = depth
  )
}

# The axes of a surface, already projected: back walls with gridlines for the
# probability (`walls`), the two front edges of the floor (`floor`), tick
# labels (`ticks`) and axis titles (`titles`). The theta axes run along the
# two floor edges nearest to the viewer and the probability axis stands on
# the left corner, so that no label is hidden by the surface at any angle.
surface_axes <- function(theta_range, dims, project) {
  lo <- theta_range[1]
  hi <- theta_range[2]
  span <- hi - lo
  other <- function(v) lo + hi - v

  corners <- expand.grid(theta1 = theta_range, theta2 = theta_range)
  front <- corners[which.min(project(corners$theta1, corners$theta2, 0)$depth), ]
  f1 <- front$theta1
  f2 <- front$theta2
  # The probability axis stands on whichever side corner is further left.
  sides <- data.frame(theta1 = c(f1, other(f1)), theta2 = c(other(f2), f2))
  left <- sides[which.min(project(sides$theta1, sides$theta2, 0)$x), ]

  segment <- function(t1, t2, z, t1_end, t2_end, z_end) {
    from <- project(t1, t2, z)
    to <- project(t1_end, t2_end, z_end)
    data.frame(x = from$x, y = from$y, xend = to$x, yend = to$y)
  }
  levels_p <- seq(0, 1, by = .25)
  walls <- rbind(
    segment(other(f1), lo, levels_p, other(f1), hi, levels_p),
    segment(lo, other(f2), levels_p, hi, other(f2), levels_p),
    segment(c(other(f1), sides$theta1), c(other(f2), sides$theta2), 0,
            c(other(f1), sides$theta1), c(other(f2), sides$theta2), 1)
  )
  floor <- rbind(segment(lo, f2, 0, hi, f2, 0), segment(f1, lo, 0, f1, hi, 0))

  # Labels of the theta axes sit on the floor, outside the front edges.
  ticks <- pretty(theta_range, n = 4)
  ticks <- ticks[ticks >= lo & ticks <= hi]
  out1 <- if (f2 == lo) -1 else 1
  out2 <- if (f1 == lo) -1 else 1
  nudge <- .03 * span
  on_floor <- function(t1, t2, label, hjust = .5) {
    p <- project(t1, t2, 0)
    data.frame(x = p$x, y = p$y - nudge, label = label, hjust = hjust,
               stringsAsFactors = FALSE)
  }
  p_axis <- project(left$theta1, left$theta2, levels_p)
  p_top <- project(left$theta1, left$theta2, 1)
  list(
    walls = walls,
    floor = floor,
    ticks = rbind(
      on_floor(ticks, f2 + out1 * .09 * span, as.character(ticks)),
      on_floor(f1 + out2 * .09 * span, ticks, as.character(ticks)),
      data.frame(x = p_axis$x - .03 * span, y = p_axis$y,
                 label = as.character(levels_p), hjust = 1,
                 stringsAsFactors = FALSE)
    ),
    titles = rbind(
      on_floor(mean(theta_range), f2 + out1 * .3 * span,
               paste0("theta[", dims[1], "]")),
      on_floor(f1 + out2 * .3 * span, mean(theta_range),
               paste0("theta[", dims[2], "]")),
      data.frame(x = p_top$x, y = p_top$y + .08 * span, label = "P(theta)",
                 hjust = .5, stringsAsFactors = FALSE)
    )
  )
}
