test_that("theme_ggmirt is a complete ggplot2 theme with the package style", {
  th <- theme_ggmirt()
  expect_s3_class(th, "theme")
  expect_equal(th$legend.position, "top")
  expect_s3_class(th$panel.grid.minor, "element_blank")
  expect_equal(th$plot.title$face, "bold")
  expect_renders(ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
                   ggplot2::geom_point() + theme_ggmirt(base_size = 14))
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
