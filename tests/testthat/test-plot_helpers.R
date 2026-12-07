# Tests for inst/app/helpers/plot_helpers.R

test_that("marmot_dr_theme returns a ggplot theme", {
  th <- marmot_dr_theme()
  expect_s3_class(th, "theme")
})

test_that("marmot_dr_theme with show_axes=FALSE removes axis title", {
  th <- marmot_dr_theme(show_axes = FALSE)
  expect_equal(th$axis.title, ggplot2::element_blank())
})

test_that("make_feature_scatter returns ggplot with GeomPoint", {
  sce <- make_mock_sce()
  df <- make_mock_umap_df(sce)

  p <- make_feature_scatter(df, "Marker1")
  expect_s3_class(p, "ggplot")

  layer_classes <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomPoint" %in% layer_classes)
  expect_equal(p$labels$title, "Marker1")
})

test_that("make_violin_plot returns ggplot with GeomViolin", {
  sce <- make_mock_sce()
  df <- make_mock_umap_df(sce)

  p <- make_violin_plot(df, "Marker1", "cluster_id")
  expect_s3_class(p, "ggplot")

  layer_classes <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomViolin" %in% layer_classes)
})

test_that("make_violin_plot with split_col works", {
  sce <- make_mock_sce()
  df <- make_mock_umap_df(sce)

  p <- make_violin_plot(df, "Marker1", "cluster_id", split_col = "condition")
  expect_s3_class(p, "ggplot")
})

test_that("make_dot_plot returns ggplot with GeomPoint", {
  sce <- make_mock_sce()
  df <- make_mock_umap_df(sce)
  agg <- aggregate_expression(df, c("Marker1", "Marker2"), "cluster_id")

  p <- make_dot_plot(agg$avg_expr, agg$pct_expr)
  expect_s3_class(p, "ggplot")

  layer_classes <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomPoint" %in% layer_classes)
})

test_that("make_dot_plot with flip=TRUE has CoordFlip", {
  sce <- make_mock_sce()
  df <- make_mock_umap_df(sce)
  agg <- aggregate_expression(df, c("Marker1", "Marker2"), "cluster_id")

  p <- make_dot_plot(agg$avg_expr, agg$pct_expr, flip = TRUE)
  expect_s3_class(p$coordinates, "CoordFlip")
})

test_that("make_ridge_plot returns ggplot with density ridges layer", {
  sce <- make_mock_sce()
  df <- make_mock_umap_df(sce)

  p <- make_ridge_plot(df, "Marker1", "cluster_id")
  expect_s3_class(p, "ggplot")
  expect_equal(p$labels$title, "Marker1")

  layer_classes <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true(any(grepl("Ridges|Density", layer_classes)))
})

test_that("make_percell_heatmap returns Heatmap with correct dimensions", {
  sce <- make_mock_sce()
  expr_mat <- as.matrix(SummarizedExperiment::assay(sce, "exprsQuantNorm"))
  group_ids <- sce$cluster_id
  colours <- make_mock_colours(sce)

  hm <- make_percell_heatmap(expr_mat, group_ids, group_colours = colours$cluster_id)
  expect_s4_class(hm, "Heatmap")
  expect_equal(nrow(hm@matrix), nrow(expr_mat))
})

test_that("add_facet_with_counts adds FacetWrap with counts", {
  sce <- make_mock_sce()
  df <- make_mock_umap_df(sce)

  p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y)) + ggplot2::geom_point()
  p2 <- add_facet_with_counts(p, df, "condition")
  expect_s3_class(p2$facet, "FacetWrap")
})

test_that("make_barplot returns ggplot", {
  sce <- make_mock_sce()
  df <- make_mock_umap_df(sce)

  p <- make_barplot(df, "sample_id", "cluster_id")
  expect_s3_class(p, "ggplot")

  layer_classes <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomBar" %in% layer_classes)
})

test_that("make_barplot fractional mode works", {
  sce <- make_mock_sce()
  df <- make_mock_umap_df(sce)

  p <- make_barplot(df, "sample_id", "cluster_id", fractional = TRUE)
  expect_s3_class(p, "ggplot")
})

test_that("make_barplot show_numbers adds GeomText", {
  sce <- make_mock_sce()
  df <- make_mock_umap_df(sce)

  p <- make_barplot(df, "sample_id", "cluster_id", show_numbers = TRUE)
  layer_classes <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomText" %in% layer_classes)
})

# ── Audit fixes, 2026-12-07 ──────────────────────────────────────────────────

test_that("heatmap_long_table: group and feature names stay text", {
  mat <- matrix(1:6, nrow = 3, dimnames = list(c("01", "1.0", "T"), c("F", "007")))
  long <- heatmap_long_table(mat, row_ord = c("T", "01", "1.0"), col_ord = c("007", "F"))
  expect_false(anyNA(long$group))
  expect_false(anyNA(long$feature))
  expect_equal(levels(long$group), c("T", "01", "1.0"))
  expect_equal(levels(long$feature), c("F", "007"))   # reversed: the first is drawn at the top
  # Each value stays with its own group and feature
  expect_equal(long$mean[long$group == "1.0" & long$feature == "007"], mat["1.0", "007"])
  expect_equal(long$mean[long$group == "T" & long$feature == "F"], mat["T", "F"])
  expect_equal(nrow(long), 6)
})

test_that("legend_key_fills: by name, in ggplot's order, skipping levels without cells", {
  colours <- c(c1 = "red", c2 = "green", c10 = "blue", Other = "grey80")
  # A factor: level order, and the level without cells has no key
  x <- factor(c("c2", "c10", "c2"), levels = c("c1", "c2", "c10", "Other"))
  expect_equal(legend_key_fills(x, colours), c("green", "blue"))
  # Text: ggplot sorts it (c1, c10, c2), not in the order of the colours
  expect_equal(legend_key_fills(c("c2", "c10", "c1"), colours), c("red", "blue", "green"))
  # Missing values get a last key; a level without a colour is grey
  expect_equal(legend_key_fills(factor(c("c1", NA, "new")), colours), c("red", "grey75", "grey75"))
})

test_that("legend_key_fills: agrees with the keys ggplot draws", {
  skip_if_not(exists("get_guide_data", envir = asNamespace("ggplot2")))
  colours <- c(c1 = "red", c2 = "green", c10 = "blue")
  df <- data.frame(x = 1:3, y = 1:3, g = factor(c("c10", "c2", "c10"), levels = c("c1", "c2", "c10")))
  p <- ggplot(df, aes(x, y, colour = g)) + geom_point() + scale_colour_manual(values = colours)
  keys <- ggplot2::get_guide_data(p, "colour")
  expect_equal(legend_key_fills(df$g, colours), unname(colours[keys$.label]))
})
