test_that("item information matches mirt::iteminfo", {
  m <- test_model("graded")
  p <- itemInfoPlot(m, items = "Future", theta_range = c(-1, 1))
  expected <- mirt::iteminfo(mirt::extract.item(m, "Future"),
                             matrix(p$data$theta))
  expect_equal(p$data$info, as.vector(expected))
})

test_that("items are labelled with their real names, also for subsets", {
  m <- test_model("2PL")
  expect_equal(levels(itemInfoPlot(m)$data$item), paste0("Item.", 1:5))
  expect_equal(levels(itemInfoPlot(m, items = c(5, 1))$data$item),
               c("Item.5", "Item.1"))
  expect_equal(levels(itemInfoPlot(m, items = "Item.2")$data$item), "Item.2")
})

test_that("facet controls panels and coloring", {
  m <- test_model("2PL")
  p <- itemInfoPlot(m)
  expect_s3_class(p$facet, "FacetNull")
  expect_equal(rlang::as_label(p$mapping$colour), "item")

  p <- itemInfoPlot(m, facet = TRUE)
  expect_s3_class(p$facet, "FacetWrap")
  expect_null(p$mapping$colour)
})

test_that("legend toggles the item legend", {
  hidden <- function(p) identical(p$guides$guides$colour, "none") ||
    inherits(p$guides$guides$colour, "GuideNone")
  expect_true(hidden(itemInfoPlot(test_model("2PL"))))
  expect_false(hidden(itemInfoPlot(test_model("2PL"), legend = TRUE)))
})

test_that("up to eight items get distinct colors, more are all grey", {
  p <- itemInfoPlot(test_model("2PL"), legend = TRUE)
  expect_setequal(unique(ggplot2::layer_data(p)$colour), ggmirt_categorical[1:5])

  p <- itemInfoPlot(test_model("many"), legend = TRUE)
  expect_equal(unique(ggplot2::layer_data(p)$colour), ggmirt_colors$many)
})

test_that("facets draw curves in the accent color", {
  p <- itemInfoPlot(test_model("2PL"), facet = TRUE)
  expect_equal(p$layers[[1]]$aes_params$colour, ggmirt_colors$accent)
})
