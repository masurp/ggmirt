test_that("theme_ggmirt is a complete ggplot2 theme with the package style", {
  th <- theme_ggmirt()
  expect_s3_class(th, "theme")
  expect_equal(th$legend.position, "top")
  expect_s3_class(th$panel.grid.minor, "element_blank")
  expect_equal(th$plot.title$face, "bold")
  expect_renders(ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
                   ggplot2::geom_point() + theme_ggmirt(base_size = 14))
})

test_that("theme_ggmirt passes on the base font size and family", {
  expect_equal(theme_ggmirt()$text$size, 11)
  expect_equal(theme_ggmirt(base_size = 14)$text$size, 14)
  expect_equal(theme_ggmirt(base_family = "serif")$text$family, "serif")
})

test_that("every plot function uses the ggmirt theme", {
  m <- test_model("graded")
  plots <- list(tracePlot(m), itemInfoPlot(m), itemDist(m), personDist(m),
                scaleCharPlot(m), testInfoPlot(m), testInfoCompare(m, m),
                conRelPlot(m), itemfitPlot(m), personfitPlot(m))
  for (p in plots) {
    expect_equal(p$theme$plot.title$face, "bold")
    expect_s3_class(p$theme$panel.grid.minor, "element_blank")
  }
})

test_that("the ordinal ramp runs from light to dark", {
  lightness <- function(hex) colSums(grDevices::col2rgb(hex))
  for (n in 2:7) {
    expect_true(all(diff(lightness(ordinal_colors(n))) < 0), label = paste("n =", n))
  }
})

test_that("the ordinal ramp starts light rose and ends dark maroon", {
  # The anchors of the ramp (see R/theme.r): two colors are its two ends,
  # three add the accent color in the middle.
  expect_equal(ordinal_colors(2), c("#E08A84", "#4E0A10"))
  expect_equal(ordinal_colors(3), c("#E08A84", "#A3302F", "#4E0A10"))
  for (n in 2:7) {
    colors <- ordinal_colors(n)
    expect_length(colors, n)
    expect_length(unique(colors), n)
  }
})

test_that("the categorical palette has eight different colors", {
  expect_length(ggmirt_categorical, 8)
  expect_length(unique(ggmirt_categorical), 8)
})

test_that("the item scale switches to grey between eight and nine items", {
  expect_equal(scale_color_items(8)$palette(8), ggmirt_categorical)
  nine <- scale_color_items(9)$palette(9)
  expect_length(nine, 9)
  expect_equal(unique(nine), "#8c8c8c")
  expect_equal(scale_color_items(1)$palette(1), ggmirt_categorical[1])
})

test_that("the item scale uses distinct hues up to eight and grey beyond", {
  expect_equal(scale_color_items(3)$palette(3), ggmirt_categorical[1:3])
  expect_equal(unique(scale_color_items(9)$palette(9)), ggmirt_colors$many)
})

test_that("plots draw on pdf() without font-encoding warnings (regression)", {
  # pdf() with its default fonts cannot encode symbols such as theta written
  # as Unicode; R CMD check runs the examples on this device.
  m <- test_model("graded")
  plots <- list(testInfoPlot(m), personfitPlot(m), personfitPlot(m, std = FALSE),
                tracePlot(m), itemDist(m), itemfitPlot(m), conRelPlot(m))
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file))
  grDevices::pdf(file)
  warnings <- character()
  withCallingHandlers(
    for (p in plots) print(p),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  grDevices::dev.off()
  expect_false(any(grepl("conversion failure", warnings)))
})

test_that("the sequential ramp gets darker with every step", {
  # Low probabilities must recede: lightness falls monotonically, from a
  # near-white start to the dark end of the ordinal ramp.
  lightness <- colSums(grDevices::col2rgb(ggmirt_sequential))
  expect_true(all(diff(lightness) < 0))
  expect_gt(lightness[1], 700)   # of 765 (white)
  expect_equal(ggmirt_sequential[length(ggmirt_sequential)], "#4E0A10")
})

test_that("itemSurfacePlot fills the surface with the sequential ramp", {
  p <- itemSurfacePlot(test_model("known_2dim"), items = "first")
  built <- ggplot2::ggplot_build(p)
  fill <- built$plot$scales$get_scales("fill")
  expect_equal(fill$map(c(0, 1)), c("#FBEDEB", "#4E0A10"))
})
