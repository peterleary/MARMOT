# ── server-plots.R ──────────────────────────────────────────────────────────
# Feature plot module for Shiny MARMOT v2.
# Handles all 8 plot types using SCE data (NOT Seurat).
# Combines exploreSingleCell's advanced settings patterns with MARMOT's
# existing plot helper functions from helpers/plot_helpers.R.
#
# Data model:
#   inputDataReactive$Results$sce           — SingleCellExperiment
#   inputDataReactive$Results$umapDFList    — named list of DR data frames
#   inputDataReactive$Results$coloursList   — named list of colour vectors
#   inputDataReactive$Results$subsetCellIds — NULL or character vector
#   inputDataReactive$Results$smd           — study metadata data frame
#   inputDataReactive$Results$selectedClustersList — DA cluster lists
#   featurePlotReactive$fp                  — the plot output (list or ggplot)
#   featurePlotReactive$needs_arrange       — TRUE if patchwork assembly needed
#   featurePlotReactive$ncol                — ncol for patchwork
#   genesReactive$genes                     — validated marker names (from server-colours.R)
#   clusterTableReactive$table              — relabel table (from server-relabel.R)
# ─────────────────────────────────────────────────────────────────────────────

# ── UI element management helpers ────────────────────────────────────────────
# exploreSingleCell pattern: create_ui_element / clear_ui_elements
# These render dynamic UI into the numbered output slots declared in
# ui-tab-umap.R's "Advanced" tab.

create_ui_element <- function(output_id, ui_element) {
  output[[output_id]] <- renderUI(ui_element)
}

clear_ui_elements <- function(ids) {
  for (id in ids) {
    output[[id]] <- renderUI(NULL)
  }
}

# ── 1. Plot-By Bucket List ──────────────────────────────────────────────────
observeEvent(list(input$fpColumnToPlot, drDataVersion()), {
  plot_column <- input$fpColumnToPlot
  if (is.null(plot_column) || plot_column == "None") return()
  req(inputDataReactive$Results$sce)

  plot_data <- inputDataReactive$Results$sce[[plot_column]]
  plot_levels <- if (is.factor(plot_data)) {
    levels(plot_data)
  } else {
    gtools::mixedsort(unique(as.character(plot_data)))
  }

  output$plotByBucket <- renderUI({
    sortable::bucket_list(
      header = "Drag groups to reorder or exclude",
      group_name = "bucket_list_group1",
      orientation = "horizontal",
      sortable::add_rank_list(
        text = "Include these groups",
        labels = as.list(plot_levels),
        input_id = "plotByKeepBucket"
      ),
      sortable::add_rank_list(
        text = "Exclude these groups",
        labels = NULL,
        input_id = "plotByExcludeBucket"
      )
    )
  })
  outputOptions(output, "plotByBucket", suspendWhenHidden = FALSE)
}, suspended = FALSE)


# ── 2. Split-By Bucket List ─────────────────────────────────────────────────
observeEvent(list(input$fpColumnToSplit, drDataVersion()), {
  split_column <- input$fpColumnToSplit
  if (is.null(split_column) || split_column == "None") {
    output$splitByBucket <- renderText("Select a variable to split by first!")
    return()
  }
  req(inputDataReactive$Results$sce)

  split_data <- inputDataReactive$Results$sce[[split_column]]
  split_levels <- if (is.factor(split_data)) {
    levels(split_data)
  } else {
    gtools::mixedsort(unique(as.character(split_data)))
  }

  output$splitByBucket <- renderUI({
    sortable::bucket_list(
      header = "Drag groups to reorder or exclude",
      group_name = "bucket_list_group2",
      orientation = "horizontal",
      sortable::add_rank_list(
        text = "Include these groups",
        labels = as.list(split_levels),
        input_id = "splitByKeepBucket"
      ),
      sortable::add_rank_list(
        text = "Exclude these groups",
        labels = NULL,
        input_id = "splitByExcludeBucket"
      )
    )
  })
  outputOptions(output, "splitByBucket", suspendWhenHidden = FALSE)
}, suspended = FALSE)


# ── 3. Dynamic plot-type-specific controls (replaces the old Advanced tab) ──
# Rendered into the single `plotTypeControls` uiOutput declared inside the
# Controls tab in ui-tab-umap.R. Every input ID + default is preserved from
# the previous slot-based Advanced tab, so downstream reactivity is unchanged.

# Section header helper — styled to match the Layout tab section dividers
fp_section_header <- function(label) {
  tags$h5(label, style = paste(
    "margin-top: 1rem; margin-bottom: 0.4rem;",
    "padding-bottom: 0.2rem; border-bottom: 1px solid #ddd;",
    "font-weight: 600; color: #555;"
  ))
}

# Set once when the results arrive. The controls below wait for it but do
# not redraw on every later change to the results (relabelling, subsetting),
# which used to reset everything the user had set.
fpDataLoaded <- reactiveVal(FALSE)
observeEvent(inputDataReactive$Results, once = TRUE, { fpDataLoaded(TRUE) })

output$plotTypeControls <- renderUI({
  req(fpDataLoaded())
  plot_type <- input$featurePlotType %||% "Feature Plot"

  # ── Feature Plot / Nebulosa Plot ───────────────────────────────────────
  if (plot_type %in% c("Feature Plot", "Nebulosa Plot")) {
    dr_names <- dr_map_choices(isolate(inputDataReactive$Results$umapDFList))
    fp_dr_default <- dr_map_default(dr_names)

    tagList(
      fp_section_header("Dimensionality reduction"),
      selectizeInput(
        inputId = "fpDRToPlot", label = "DR to plot",
        choices = dr_names, selected = fp_dr_default,
        multiple = FALSE, width = "85%", options = dr_map_render()
      ),

      fp_section_header("Points"),
      sliderInput("pointSizeFP", "Dot size",
        min = 0.1, max = 4, value = 0.8, step = 0.1,
        width = "85%", ticks = FALSE),
      splitLayout(
        checkboxInput("rasteriseFP", "Rasterise?", value = isTRUE(isolate(inputDataReactive$Results$rasterise_auto))),
        numericInput("rasterFP_DPI", "Raster DPI",
          value = 1024, min = 0, max = 2000, step = 5, width = "85%")
      ),

      fp_section_header("Cell borders"),
      checkboxInput("cellBordersFP", "Show cell borders?", value = TRUE),
      conditionalPanel(
        condition = "input.cellBordersFP == true",
        splitLayout(
          sliderInput("borderSizeFP", "Border size",
            min = 1, max = 5, value = 1.5, step = 0.1,
            width = "85%", ticks = FALSE),
          sliderInput("borderDensityFP", "Border density",
            min = 0.05, max = 1, value = 1, step = 0.05,
            width = "85%", ticks = FALSE)
        ),
        colourpicker::colourInput("borderColourFP", "Border colour",
          value = "black", showColour = "both", width = "66%")
      ),

      fp_section_header("Axes & labels"),
      checkboxInput("fpShowAxes", "Show plot axes?", value = FALSE),
      checkboxInput("fpShowLabels", "Show cluster labels?", value = FALSE),
      radioButtons("fpLabelColour", "Colour cluster labels by:",
        choiceNames = c("Label colour", "Gene median", "Gene mean"),
        choiceValues = c("label", "median", "mean"),
        selected = "mean"),

      # Feature Plot: custom min/max
      if (plot_type == "Feature Plot") {
        tagList(
          fp_section_header("Colour scale"),
          checkboxInput("fpDRCustomMinMax", "Use custom min/max values?", value = FALSE),
          conditionalPanel(
            condition = "input.fpDRCustomMinMax == true",
            splitLayout(
              numericInput("fpDRCustomMin", "Min",
                value = 0, min = -Inf, max = Inf, step = 0.5, width = "66%"),
              numericInput("fpDRCustomMax", "Max",
                value = 6, min = -Inf, max = Inf, step = 0.5, width = "66%")
            )
          )
        )
      },

      # Nebulosa: joint plot options
      if (plot_type == "Nebulosa Plot") {
        tagList(
          fp_section_header("Nebulosa"),
          checkboxInput("fpNebulosaPlotTogether", "Show joint plot?", value = TRUE),
          checkboxInput("fpNebulosaPlotTogetherOnly", "Show only joint plot?", value = FALSE)
        )
      }
    )

  # ── Violin Plot ────────────────────────────────────────────────────────
  } else if (plot_type == "Violin Plot") {
    tagList(
      fp_section_header("Violin"),
      checkboxInput("fpViolinShowBoxplot", "Show boxplot overlay?", value = FALSE),
      checkboxInput("fpViolinTrim", "Trim violin tails?", value = TRUE),

      fp_section_header("Statistic overlays"),
      checkboxInput("fpViolinShowMedian", "Show median line?", value = FALSE),
      checkboxInput("fpViolinShowQuartiles", "Show quartile lines?", value = FALSE),

      fp_section_header("Geometry"),
      sliderInput("fpViolinAxisAngle", "X-axis label angle",
        min = 0, max = 90, value = 45, step = 5,
        width = "85%", ticks = FALSE),
      splitLayout(
        sliderInput("fpViolinWidth", "Violin width",
          min = 0.2, max = 2, value = 0.9, step = 0.1,
          width = "85%", ticks = FALSE),
        sliderInput("fpViolinBarWidth", "Boxplot width",
          min = 0.05, max = 0.5, value = 0.1, step = 0.05,
          width = "85%", ticks = FALSE)
      ),
      sliderInput("fpViolinLineThickness", "Line thickness",
        min = 0.1, max = 3, value = 0.5, step = 0.1,
        width = "85%", ticks = FALSE)
    )

  # ── Dot Plot ───────────────────────────────────────────────────────────
  } else if (plot_type == "Dot Plot") {
    tagList(
      fp_section_header("Dot geometry"),
      sliderInput("fpDotPlotDotScale", "Dot scale",
        min = 1, max = 20, value = 10, step = 0.5,
        width = "85%", ticks = FALSE),
      checkboxInput("umapFeaturePlotDotplotFlip", "Flip dot plot?", value = TRUE),
      checkboxInput("fpDotPlotHideBorder", "Hide dot border?", value = FALSE),
      checkboxInput("fpDotPlotUniformSize", "Uniform dot size?", value = FALSE),
      numericInput("fpDotPlotPositiveThreshold",
        "Dot size: % of cells above this arcsinh-transformed value",
        value = 1, step = 0.25, width = "85%"),

      fp_section_header("Legend"),
      checkboxInput("fpDotPlotHideLegend", "Hide legend?", value = FALSE),
      selectInput("fpDotPlotLegendPosition", "Legend position",
        choices = c("Right" = "right", "Bottom" = "bottom",
                    "Left" = "left", "Top" = "top"),
        selected = "right"),

      fp_section_header("Scaling"),
      selectInput("fpDotPlotScaling", "Expression scaling",
        choices = c("None", "Z-score", "Quantile"),
        selected = "None"),
      selectInput("fpDotPlotScaleBasis", "Scaling basis",
        choices = c("Cell-level" = "cell", "Group-level" = "group"),
        selected = "cell"),

      fp_section_header("Features"),
      checkboxInput("fpHeatmapPlotAll", "Plot all available features?", value = FALSE)
    )

  # ── Heatmap per cluster ────────────────────────────────────────────────
  } else if (plot_type == "Heatmap per cluster") {
    tagList(
      fp_section_header("Features"),
      checkboxInput("fpHeatmapPlotAll", "Plot all available features?", value = FALSE),

      fp_section_header("Clustering"),
      checkboxInput("umapFeaturePlotHeatmapCluster", "Cluster heatmap?", value = TRUE),
      checkboxInput("umapFeaturePlotHeatmapFlip", "Flip heatmap?", value = TRUE),

      fp_section_header("Scaling"),
      selectInput("umapFeaturePlotHeatmapScaling", "Scaling method",
        choices = c("None", "Z-score", "Quantile"),
        selected = "None"),
      selectInput("umapFeaturePlotHeatmapScaleBasis", "Scaling basis",
        choices = c("Cell-level" = "cell", "Group-level" = "group"),
        selected = "cell"),

      fp_section_header("Colour limits"),
      checkboxInput("heatmapClusterCustomLimits",
        "Use custom colour limits?", value = FALSE),
      conditionalPanel(
        condition = "input.heatmapClusterCustomLimits == true",
        splitLayout(
          numericInput("heatmapClusterLimitLow", "Low",
            value = -2, step = 0.5, width = "66%"),
          numericInput("heatmapClusterLimitHigh", "High",
            value = 2, step = 0.5, width = "66%")
        )
      )
    )

  # ── Heatmap per cell ───────────────────────────────────────────────────
  } else if (plot_type == "Heatmap per cell") {
    tagList(
      fp_section_header("Features"),
      checkboxInput("fpHeatmapPlotAll", "Plot all available features?", value = FALSE)
    )

  # ── Ridge Plot ─────────────────────────────────────────────────────────
  } else if (plot_type == "Ridge Plot") {
    tagList(
      fp_section_header("Legend"),
      checkboxInput("fpRidgePlotHideLegend", "Hide legend?", value = TRUE),
      selectInput("fpRidgePlotLegendPosition", "Legend position",
        choices = c("Right" = "right", "Bottom" = "bottom",
                    "Left" = "left", "None" = "none"),
        selected = "none")
    )
  }
})


# ── 4. "Plot all features" toggle logic ─────────────────────────────────────
previousFeatureSelection <- reactiveVal(NULL)
plotAllActive <- reactiveVal(FALSE)

# Acts only when "Plot all features" actually changes, so the user's own
# selection is saved once and given back, never overwritten by "all"
observeEvent({
  input$fpHeatmapPlotAll
  input$featurePlotType
}, ignoreNULL = TRUE, {
  req(!is.null(input$featurePlotType), !is.null(input$fpHeatmapPlotAll))
  if (!input$featurePlotType %in% c("Heatmap per cluster", "Heatmap per cell", "Dot Plot")) return()
  wantAll <- isTRUE(input$fpHeatmapPlotAll)
  if (wantAll == plotAllActive()) return()
  marker_choices <- inputDataReactive$Results$sorted_markers_cache %||%
    rownames(inputDataReactive$Results$sce)
  if (wantAll) previousFeatureSelection(input$fpFeatureToPlot)
  updateSelectizeInput(session, "fpFeatureToPlot",
    choices  = marker_choices,
    selected = if (wantAll) rownames(inputDataReactive$Results$sce) else previousFeatureSelection(),
    server   = TRUE)
  plotAllActive(wantAll)
})


# ── 5. Adaptive debounce for feature plot reactive ──────────────────────────
feature_debounce_ms <- reactive({
  ncell <- inputDataReactive$Results$ncell %||% 0L
  if (ncell > 200000L) 400L else if (ncell > 50000L) 200L else 100L
})

# Combine all feature-plot-relevant inputs into a single reactive for debouncing.
# Only track inputs relevant to the active plot type to avoid wasted redraws.
fp_inputs_raw <- reactive({
  plot_type <- input$featurePlotType

  # Common inputs (always tracked)
  common <- list(
    plot_type, input$fpDRToPlot, genesReactive$genes,
    input$fpAssayToPlot, input$fpColumnToPlot, input$fpColumnToSplit,
    input$pointSizeFP, input$textSizeFP, input$ncolFPGene, input$ncolFPSplit,
    input$viridisColourFP, input$flipViridisFP, input$fpLegendPosition,
    input$fpShowLabels, input$fpLabelColour, input$fpShowAxes,
    input$plotByKeepBucket, input$splitByKeepBucket,
    input$rasteriseFP, input$rasterFP_DPI,
    input$fpContrast, input$fpDAFilter,
    input$fpSubsetMode, input$fpSubsetToGlobal,
    input$fpDRCustomMinMax, input$fpDRCustomMin, input$fpDRCustomMax,
    input$plotByExcludeBucket, input$splitByExcludeBucket,
    # Redraw when the cells or names change: subsetting, relabelling
    inputDataReactive$Results$subsetCellIds, drDataVersion()
  )

  # Per-type inputs (only tracked when active)
  type_specific <- switch(plot_type,
    "Feature Plot" = , "Nebulosa Plot" = list(
      input$cellBordersFP, input$borderSizeFP,
      input$borderDensityFP, input$borderColourFP,
      input$fpNebulosaPlotTogether, input$fpNebulosaPlotTogetherOnly
    ),
    "Violin Plot" = list(
      input$fpViolinShowBoxplot, input$fpViolinAxisAngle,
      input$fpViolinTrim, input$fpViolinShowMedian,
      input$fpViolinShowQuartiles, input$fpViolinWidth,
      input$fpViolinBarWidth, input$fpViolinLineThickness
    ),
    "Dot Plot" = list(
      input$umapFeaturePlotDotplotFlip, input$fpDotPlotDotScale,
      input$fpDotPlotPositiveThreshold,
      input$fpDotPlotHideBorder, input$fpDotPlotHideLegend,
      input$fpDotPlotLegendPosition, input$fpDotPlotScaling,
      input$fpDotPlotUniformSize, input$fpDotPlotScaleBasis
    ),
    "Ridge Plot" = list(
      input$fpRidgePlotHideLegend, input$fpRidgePlotLegendPosition
    ),
    "Heatmap per cell" = , "Heatmap per cluster" = list(
      input$umapFeaturePlotHeatmapCluster, input$umapFeaturePlotHeatmapFlip,
      input$umapFeaturePlotHeatmapScaling, input$umapFeaturePlotHeatmapScaleBasis,
      input$heatmapClusterCustomLimits, input$heatmapClusterLimitLow,
      input$heatmapClusterLimitHigh, input$fpHeatmapPlotAll
    ),
    list()
  )

  c(common, type_specific)
})

fp_inputs <- fp_inputs_raw |> debounce(feature_debounce_ms)


# ── 6. Clear plot on type change ────────────────────────────────────────────
observeEvent(input$featurePlotType, {
  featurePlotReactive$fp <- NULL
  featurePlotReactive$message <- NULL
  featurePlotReactive$needs_arrange <- FALSE
  featurePlotReactive$ncol <- 1
})


# ── 7. Main Feature Plot Observer ───────────────────────────────────────────
observeEvent(
  fp_inputs(),
  ignoreNULL = FALSE,
  {
    tryCatch({

      # ── Validate core data ──────────────────────────────────────────────
      req(
        !is.null(inputDataReactive$Results$sce),
        !is.null(inputDataReactive$Results$umapDFList)
      )

      plot_type <- input$featurePlotType %||% "Feature Plot"
      fpFeaturesToPlot <- genesReactive$genes

      # When there is nothing to draw, the old plot is cleared and the box
      # says why (see output$umapFeaturePlotOutput): never a stale plot, and
      # never every cell with a filter still ticked
      featurePlotReactive$message <- NULL
      nothing_to_draw <- function(why) {
        featurePlotReactive$fp <- NULL
        featurePlotReactive$needs_arrange <- FALSE
        featurePlotReactive$message <- why
        invisible(NULL)
      }

      req(length(fpFeaturesToPlot) > 0)

      sce <- inputDataReactive$Results$sce

      # ── Resolve assay ──────────────────────────────────────────────────
      assayToUse <- input$fpAssayToPlot %||% "exprsQuantNorm"
      avail_assays <- SummarizedExperiment::assayNames(sce)
      if (!assayToUse %in% avail_assays) assayToUse <- avail_assays[1]

      viridisFlip <- if (isTRUE(input$flipViridisFP)) -1 else 1

      fpColumnToPlot <- if (is.null(input$fpColumnToPlot) ||
        input$fpColumnToPlot == "None") NULL else input$fpColumnToPlot
      fpColumnToSplit <- if (is.null(input$fpColumnToSplit) ||
        input$fpColumnToSplit == "None") NULL else input$fpColumnToSplit

      # These plots draw one shape per group, so they need a column to group by
      if (is.null(fpColumnToPlot) &&
          plot_type %in% c("Violin Plot", "Dot Plot", "Ridge Plot", "Heatmap per cell")) {
        return(nothing_to_draw(paste0("A ", plot_type, " needs groups. ",
          "Choose a column in 'Select a column to plot by' (it is set to 'None').")))
      }

      # ── Resolve DR data frame ──────────────────────────────────────────
      umapDF <- dr_map_frame(inputDataReactive$Results$umapDFList, input$fpDRToPlot)

      # ── Apply cell subsetting ──────────────────────────────────────────
      subsetMode <- input$fpSubsetMode %||% "None"
      if (subsetMode != "None") {
        subsetIds <- inputDataReactive$Results[["subsetCellIds"]]
        # NULL: no subset has been made yet. Empty: every group is set to 0
        if (!is.null(subsetIds) && length(subsetIds) == 0) {
          return(nothing_to_draw(paste("The subset leaves no cells. Raise a group's number in the 'Subset' tab,",
            "or set 'Subset mode' to 'None'.")))
        }
        if (!is.null(subsetIds)) {
          # Subset umapDF via sce_idx if available
          if (!is.null(umapDF) && "sce_idx" %in% colnames(umapDF)) {
            keep_idx <- which(
              colnames(inputDataReactive$Results$sce) %in% subsetIds
            )
            umapDF <- umapDF[umapDF$sce_idx %in% keep_idx, ]
          }
          sce <- sce[, colnames(sce) %in% subsetIds]
        }
      }

      # ── Apply bucket filtering (Plot-By) ───────────────────────────────
      # Groups the user excluded are left out; groups in neither list (new
      # names after relabelling, say) are kept, never dropped silently
      if (!is.null(fpColumnToPlot) && fpColumnToPlot %in% names(SummarizedExperiment::colData(sce)) &&
          !is.null(input$plotByKeepBucket)) {
        lv <- bucket_levels(sce[[fpColumnToPlot]], input$plotByKeepBucket, input$plotByExcludeBucket)
        if (length(lv) == 0) {
          return(nothing_to_draw(paste("Every 'Plot by' group is excluded.",
            "Drag at least one back into 'Include these groups' (Layout tab).")))
        }
        if (!is.null(umapDF) && fpColumnToPlot %in% colnames(umapDF)) {
          umapDF <- umapDF[as.character(umapDF[[fpColumnToPlot]]) %in% lv, ]
          umapDF[[fpColumnToPlot]] <- factor(as.character(umapDF[[fpColumnToPlot]]), levels = lv)
        }
        sce <- sce[, as.character(sce[[fpColumnToPlot]]) %in% lv]
        sce[[fpColumnToPlot]] <- factor(as.character(sce[[fpColumnToPlot]]), levels = lv)
      }

      # ── Apply bucket filtering (Split-By) ──────────────────────────────
      if (!is.null(fpColumnToSplit) && fpColumnToSplit %in% names(SummarizedExperiment::colData(sce)) &&
          !is.null(input$splitByKeepBucket)) {
        lv <- bucket_levels(sce[[fpColumnToSplit]], input$splitByKeepBucket, input$splitByExcludeBucket)
        if (length(lv) == 0) {
          return(nothing_to_draw(paste("Every 'Split by' group is excluded.",
            "Drag at least one back into 'Include these groups' (Layout tab).")))
        }
        if (!is.null(umapDF) && fpColumnToSplit %in% colnames(umapDF)) {
          umapDF <- umapDF[as.character(umapDF[[fpColumnToSplit]]) %in% lv, ]
          umapDF[[fpColumnToSplit]] <- factor(as.character(umapDF[[fpColumnToSplit]]), levels = lv)
        }
        sce <- sce[, as.character(sce[[fpColumnToSplit]]) %in% lv]
        # In the order chosen, as in the map table (Violin and Ridge plots
        # read the split from here)
        sce[[fpColumnToSplit]] <- factor(as.character(sce[[fpColumnToSplit]]), levels = lv)
      }

      # ── DA cluster filtering ───────────────────────────────────────────
      da_mode  <- input$fpDAFilter %||% "None"
      contrast <- input$fpContrast %||% "None"
      if (da_mode != "None") {
        # Looked up by name, never by position (see get_da_clusters). Results
        # without contrasts offer only "None": there is nothing to look in.
        da <- if (contrast == "None") NULL else get_da_clusters(
          inputDataReactive$Results$selectedClustersList,
          results_contrasts(inputDataReactive$Results), contrast)
        # A filter that leaves no cells draws nothing and says why
        kept <- da_filter_cells(sce$cluster_id, da, da_mode)
        if (!is.null(kept$problem)) return(nothing_to_draw(kept$problem))
        sce <- sce[, kept$keep]
        if (!is.null(umapDF) && "cluster_id" %in% colnames(umapDF)) {
          umapDF <- umapDF[as.character(umapDF$cluster_id) %in% unique(as.character(sce$cluster_id)), ]
        }
      }

      req(!is.null(umapDF))

      # The map table can hold fewer cells than the results (the report's
      # subsample), so the filters above can empty it on their own
      if (ncol(sce) == 0 || (plot_type %in% c("Feature Plot", "Nebulosa Plot") && nrow(umapDF) == 0)) {
        return(nothing_to_draw(paste("No cells are left to plot.",
          "Bring back excluded groups, subset less, or pick the map with every cell.")))
      }

      # ── Shared batch expression extraction ─────────────────────────────
      # Used by Feature Plot and Nebulosa Plot for efficient one-read access
      orig_sce <- inputDataReactive$Results$sce
      expr_batch <- NULL

      if (plot_type %in% c("Feature Plot", "Nebulosa Plot") &&
            length(fpFeaturesToPlot) > 0) {
        if (assayToUse %in% SummarizedExperiment::assayNames(orig_sce)) {
          marker_idx <- match(fpFeaturesToPlot, rownames(orig_sce))
          na_pos <- is.na(marker_idx)
          if (any(na_pos)) {
            marker_idx[na_pos] <- match(
              gsub("-", "_", fpFeaturesToPlot[na_pos]), rownames(orig_sce))
          }
          valid_idx <- which(!is.na(marker_idx))
          valid_markers <- fpFeaturesToPlot[valid_idx]
          valid_row_idx <- marker_idx[valid_idx]
        } else {
          valid_markers <- character(0)
          valid_row_idx <- integer(0)
        }

        if (length(valid_row_idx) > 0 && "sce_idx" %in% colnames(umapDF)) {
          expr_batch <- SummarizedExperiment::assay(
            orig_sce, assayToUse)[valid_row_idx, umapDF$sce_idx, drop = FALSE]
          rownames(expr_batch) <- valid_markers
        } else if (length(valid_row_idx) > 0) {
          n_common <- min(ncol(sce), nrow(umapDF))
          if (n_common == nrow(umapDF)) {
            expr_batch <- SummarizedExperiment::assay(
              sce, assayToUse)[valid_row_idx, seq_len(n_common), drop = FALSE]
            rownames(expr_batch) <- valid_markers
          }
        }
      }


      # ================================================================
      # Pre-compute KDE border_df once (shared by Feature Plot + Nebulosa)
      # ================================================================
      pre_border_df <- NULL
      if ((plot_type %in% c("Feature Plot", "Nebulosa Plot")) &&
          isTRUE(input$cellBordersFP %||% TRUE) && nrow(umapDF) > 10) {
        border_density_val <- input$borderDensityFP %||% 1
        kde <- MASS::kde2d(umapDF[["x"]], umapDF[["y"]], n = 100L)
        ix  <- pmax(1L, pmin(findInterval(umapDF[["x"]], kde$x), length(kde$x)))
        iy  <- pmax(1L, pmin(findInterval(umapDF[["y"]], kde$y), length(kde$y)))
        cell_density <- kde$z[cbind(ix, iy)]
        pre_border_df <- umapDF[cell_density <= quantile(cell_density, border_density_val), ]
      }

      # Corner arrows naming the axes, with a fixed aspect ratio. Placed from
      # every cell of the chosen map, so they stay put when groups are hidden
      # or cells subset. With "show axes" ticked, the axes name themselves.
      fpArrows <- if (isTRUE(input$fpShowAxes)) list(ggplot2::coord_fixed()) else tryCatch({
        fullMap <- dr_map_frame(inputDataReactive$Results$umapDFList, input$fpDRToPlot)
        MARMOT::dr_corner_arrows(fullMap[, c("x", "y")], MARMOT::dr_axis_names(input$fpDRToPlot))
      }, error = function(e) list(ggplot2::coord_fixed()))

      # Pre-compute label base positions (group medians are marker-independent)
      base_label_pos <- NULL
      if (isTRUE(input$fpShowLabels) && !is.null(fpColumnToPlot) &&
          fpColumnToPlot %in% colnames(umapDF)) {
        base_label_pos <- compute_label_positions(umapDF, fpColumnToPlot)
      }

      # ================================================================
      # FEATURE PLOT (per-marker scatter)
      # ================================================================
      if (plot_type == "Feature Plot") {

        fp <- lapply(fpFeaturesToPlot, function(marker) {
          df <- umapDF

          # Attach expression from pre-extracted batch matrix
          if (!is.null(expr_batch) && marker %in% rownames(expr_batch)) {
            df[[marker]] <- as.numeric(expr_batch[marker, ])
          }
          if (!marker %in% colnames(df)) return(NULL)

          # Apply custom min/max clamping
          if (isTRUE(input$fpDRCustomMinMax)) {
            cmin <- input$fpDRCustomMin %||% 0
            cmax <- input$fpDRCustomMax %||% 6
            df[[marker]] <- pmax(cmin, pmin(cmax, df[[marker]]))
          }

          df <- df[order(df[[marker]], decreasing = FALSE), ]

          fp2 <- make_feature_scatter(
            df = df, marker = marker,
            palette = input$viridisColourFP %||% "viridis",
            direction = viridisFlip,
            point_size = input$pointSizeFP %||% 0.8,
            alpha = 0.6,
            rasterise = isTRUE(input$rasteriseFP),
            raster_dpi = input$rasterFP_DPI %||% 1024,
            border = input$cellBordersFP %||% TRUE,
            border_size = input$borderSizeFP %||% 1.5,
            border_density = input$borderDensityFP %||% 1,
            border_colour = input$borderColourFP %||% "black",
            border_df = pre_border_df,
            base_size = input$textSizeFP %||% 14,
            show_axes = isTRUE(input$fpShowAxes),
            legend_position = tolower(input$fpLegendPosition %||% "right")
          ) + fpArrows

          # Facet by split column
          if (!is.null(fpColumnToSplit) && fpColumnToSplit %in% colnames(df)) {
            fp2 <- add_facet_with_counts(fp2, df, fpColumnToSplit,
              input$ncolFPSplit %||% 1)
          }

          # Cluster labels
          if (!is.null(base_label_pos)) {
            label_colour_mode <- input$fpLabelColour %||% "label"
            if (label_colour_mode != "label") {
              median_pos <- compute_label_positions(df, fpColumnToPlot, marker)
            } else {
              median_pos <- base_label_pos
            }
            fp2 <- fp2 + ggnewscale::new_scale_color() +
              ggnewscale::new_scale_fill()

            if (label_colour_mode == "label") {
              fp2 <- fp2 +
                ggrepel::geom_label_repel(
                  data = median_pos,
                  aes(
                    label = .data[[fpColumnToPlot]],
                    x = .data[["x"]], y = .data[["y"]],
                    fill = .data[[fpColumnToPlot]]
                  ),
                  colour = "white", fontface = "bold",
                  show.legend = FALSE,
                  size = (input$textSizeFP %||% 14) / 4,
                  max.overlaps = 100
                ) +
                # A column without stored colours (sample_id, say) keeps
                # ggplot's own colours instead of stopping the plot
                label_fill_scale(inputDataReactive$Results$coloursList[[fpColumnToPlot]])
            } else {
              fp2 <- fp2 +
                ggrepel::geom_label_repel(
                  data = median_pos,
                  aes(
                    label = .data[[fpColumnToPlot]],
                    x = .data[["x"]], y = .data[["y"]],
                    fill = .data[[label_colour_mode]]
                  ),
                  colour = "white", fontface = "bold",
                  show.legend = FALSE,
                  size = (input$textSizeFP %||% 14) / 4,
                  max.overlaps = 100
                )
              fp2 <- apply_continuous_scale(
                fp2, input$viridisColourFP %||% "viridis", viridisFlip, "fill")
            }
          }
          fp2
        })
        fp <- Filter(Negate(is.null), fp)

        featurePlotReactive$fp <- fp
        featurePlotReactive$needs_arrange <- length(fp) > 1
        featurePlotReactive$ncol <- fp_columns(input$ncolFPGene, length(fp))


      # ================================================================
      # NEBULOSA PLOT (ks::kde weighted scatter)
      # ================================================================
      } else if (plot_type == "Nebulosa Plot") {

        if (!requireNamespace("ks", quietly = TRUE)) {
          showNotification(
            "ks package is not installed. Install with install.packages('ks').",
            type = "error")
          return(NULL)
        }

        emb_mat <- as.matrix(umapDF[, c("x", "y")])
        joint <- isTRUE(input$fpNebulosaPlotTogether) && length(fpFeaturesToPlot) > 1
        return_only_joint <- isTRUE(input$fpNebulosaPlotTogetherOnly)

        # Per-gene weighted density scatter
        fp <- lapply(fpFeaturesToPlot, function(marker) {
          df <- umapDF

          if (!is.null(expr_batch) && marker %in% rownames(expr_batch)) {
            df[[marker]] <- as.numeric(expr_batch[marker, ])
          }
          if (!marker %in% colnames(df)) return(NULL)

          w <- df[[marker]]
          w[is.na(w) | w < 0] <- 0   # density weights cannot be negative
          if (sum(w) == 0) {
            df$density <- 0
          } else {
            w_norm <- w / sum(w) * length(w)
            dens <- ks::kde(emb_mat, w = w_norm, eval.points = emb_mat)
            df$density <- dens$estimate
          }
          df <- df[order(df$density), ]

          fp2 <- make_feature_scatter(
            df = df, marker = "density",
            palette = input$viridisColourFP %||% "viridis",
            direction = viridisFlip,
            point_size = input$pointSizeFP %||% 0.8,
            alpha = 0.7,
            rasterise = isTRUE(input$rasteriseFP),
            raster_dpi = input$rasterFP_DPI %||% 1024,
            border = input$cellBordersFP %||% TRUE,
            border_size = input$borderSizeFP %||% 1.5,
            border_density = input$borderDensityFP %||% 1,
            border_colour = input$borderColourFP %||% "black",
            border_df = pre_border_df,
            base_size = input$textSizeFP %||% 14,
            show_axes = isTRUE(input$fpShowAxes),
            legend_position = tolower(input$fpLegendPosition %||% "right"),
            limits = c(0, max(df$density, na.rm = TRUE))   # each marker on its own 0-to-max scale
          ) + fpArrows + ggtitle(marker) + labs(colour = "Density")

          # Cluster labels
          if (!is.null(base_label_pos)) {
            label_colour_mode <- input$fpLabelColour %||% "label"
            if (label_colour_mode != "label") {
              median_pos <- compute_label_positions(df, fpColumnToPlot, marker)
            } else {
              median_pos <- base_label_pos
            }
            fp2 <- fp2 + ggnewscale::new_scale_color() +
              ggnewscale::new_scale_fill()
            if (label_colour_mode == "label") {
              fp2 <- fp2 +
                ggrepel::geom_label_repel(
                  data = median_pos,
                  aes(label = .data[[fpColumnToPlot]],
                      x = .data[["x"]], y = .data[["y"]],
                      fill = .data[[fpColumnToPlot]]),
                  colour = "white", fontface = "bold",
                  show.legend = FALSE,
                  size = (input$textSizeFP %||% 14) / 4,
                  max.overlaps = 100
                ) +
                # A column without stored colours (sample_id, say) keeps
                # ggplot's own colours instead of stopping the plot
                label_fill_scale(inputDataReactive$Results$coloursList[[fpColumnToPlot]])
            } else {
              fp2 <- fp2 +
                ggrepel::geom_label_repel(
                  data = median_pos,
                  aes(label = .data[[fpColumnToPlot]],
                      x = .data[["x"]], y = .data[["y"]],
                      fill = .data[[label_colour_mode]]),
                  colour = "white", fontface = "bold",
                  show.legend = FALSE,
                  size = (input$textSizeFP %||% 14) / 4,
                  max.overlaps = 100
                )
              fp2 <- apply_continuous_scale(
                fp2, input$viridisColourFP %||% "viridis", viridisFlip, "fill")
            }
          }
          fp2
        })
        fp <- Filter(Negate(is.null), fp)

        # Joint density (sum expression weights across genes, single KDE)
        if (joint && length(fpFeaturesToPlot) > 1) {
          df_joint <- umapDF
          # Vectorized weight summation across markers
          valid_markers <- fpFeaturesToPlot[fpFeaturesToPlot %in% rownames(expr_batch)]
          w_joint <- if (!is.null(expr_batch) && length(valid_markers) > 0) {
            colSums(pmax(expr_batch[valid_markers, , drop = FALSE], 0), na.rm = TRUE)
          } else {
            rep(0, nrow(df_joint))
          }
          if (sum(w_joint) > 0) {
            w_norm <- w_joint / sum(w_joint) * length(w_joint)
            dens <- ks::kde(emb_mat, w = w_norm, eval.points = emb_mat)
            df_joint$density <- dens$estimate
          } else {
            df_joint$density <- 0
          }
          df_joint <- df_joint[order(df_joint$density), ]

          joint_plot <- make_feature_scatter(
            df = df_joint, marker = "density",
            palette = input$viridisColourFP %||% "viridis",
            direction = viridisFlip,
            point_size = input$pointSizeFP %||% 0.8,
            alpha = 0.7,
            rasterise = isTRUE(input$rasteriseFP),
            raster_dpi = input$rasterFP_DPI %||% 1024,
            border = input$cellBordersFP %||% TRUE,
            border_size = input$borderSizeFP %||% 1.5,
            border_density = input$borderDensityFP %||% 1,
            border_colour = input$borderColourFP %||% "black",
            border_df = pre_border_df,
            base_size = input$textSizeFP %||% 14,
            show_axes = isTRUE(input$fpShowAxes),
            legend_position = tolower(input$fpLegendPosition %||% "right"),
            limits = c(0, max(df_joint$density, na.rm = TRUE))
          ) + fpArrows +
            ggtitle(paste0("Joint: ", paste(fpFeaturesToPlot, collapse = " + "))) +
            labs(colour = "Density")

          # Cluster labels on joint plot
          if (!is.null(base_label_pos)) {
            label_colour_mode <- input$fpLabelColour %||% "label"
            if (label_colour_mode != "label") {
              median_pos <- compute_label_positions(df_joint, fpColumnToPlot, "density")
            } else {
              median_pos <- base_label_pos
            }
            joint_plot <- joint_plot + ggnewscale::new_scale_color() +
              ggnewscale::new_scale_fill()
            if (label_colour_mode == "label") {
              joint_plot <- joint_plot +
                ggrepel::geom_label_repel(
                  data = median_pos,
                  aes(label = .data[[fpColumnToPlot]],
                      x = .data[["x"]], y = .data[["y"]],
                      fill = .data[[fpColumnToPlot]]),
                  colour = "white", fontface = "bold",
                  show.legend = FALSE,
                  size = (input$textSizeFP %||% 14) / 4,
                  max.overlaps = 100
                ) +
                # A column without stored colours (sample_id, say) keeps
                # ggplot's own colours instead of stopping the plot
                label_fill_scale(inputDataReactive$Results$coloursList[[fpColumnToPlot]])
            } else {
              joint_plot <- joint_plot +
                ggrepel::geom_label_repel(
                  data = median_pos,
                  aes(label = .data[[fpColumnToPlot]],
                      x = .data[["x"]], y = .data[["y"]],
                      fill = .data[[label_colour_mode]]),
                  colour = "white", fontface = "bold",
                  show.legend = FALSE,
                  size = (input$textSizeFP %||% 14) / 4,
                  max.overlaps = 100
                )
              joint_plot <- apply_continuous_scale(
                joint_plot, input$viridisColourFP %||% "viridis", viridisFlip, "fill")
            }
          }
          fp <- c(fp, list(joint_plot))
        }

        if (return_only_joint && length(fp) > 1) {
          fp <- list(fp[[length(fp)]])
        }

        featurePlotReactive$fp <- fp
        featurePlotReactive$needs_arrange <- length(fp) > 1
        featurePlotReactive$ncol <- fp_columns(input$ncolFPGene, length(fp))


      # ================================================================
      # VIOLIN PLOT
      # ================================================================
      } else if (plot_type == "Violin Plot") {

        req(fpColumnToPlot)
        colsToViolin <- if (!is.null(fpColumnToSplit)) fpColumnToSplit else fpColumnToPlot

        # Batch-extract expression + colData once (avoid per-marker S4 dispatch)
        cd_violin <- as.data.frame(SummarizedExperiment::colData(sce))
        violin_row_idx <- match(fpFeaturesToPlot, rownames(sce))
        na_pos <- is.na(violin_row_idx)
        if (any(na_pos)) {
          violin_row_idx[na_pos] <- match(gsub("-", "_", fpFeaturesToPlot[na_pos]), rownames(sce))
        }
        valid_violin <- !is.na(violin_row_idx)
        expr_violin <- if (any(valid_violin)) {
          SummarizedExperiment::assay(sce, assayToUse)[violin_row_idx[valid_violin], , drop = FALSE]
        } else {
          NULL
        }

        fp <- lapply(fpFeaturesToPlot, function(marker) {
          if (!marker %in% rownames(expr_violin)) {
            alt <- gsub("-", "_", marker)
            if (!alt %in% rownames(expr_violin)) return(NULL)
          }

          cd <- cd_violin
          cd[[marker]] <- as.numeric(expr_violin[
            if (marker %in% rownames(expr_violin)) marker else gsub("-", "_", marker), ])

          # Build violin with advanced settings
          if (is.null(fpColumnToSplit)) {
            p <- ggplot(cd, aes(
              x = .data[[fpColumnToPlot]],
              y = .data[[marker]],
              fill = .data[[fpColumnToPlot]]
            ))
          } else {
            p <- ggplot(cd, aes(
              x = .data[[fpColumnToPlot]],
              y = .data[[marker]],
              fill = .data[[fpColumnToSplit]]
            ))
          }

          violin_trim <- isTRUE(input$fpViolinTrim %||% TRUE)
          violin_width <- input$fpViolinWidth %||% 0.9
          line_thickness <- input$fpViolinLineThickness %||% 0.5

          p <- p + geom_violin(
            scale = "width",
            trim = violin_trim,
            width = violin_width,
            linewidth = line_thickness
          )

          # Boxplot overlay
          if (isTRUE(input$fpViolinShowBoxplot)) {
            box_width <- input$fpViolinBarWidth %||% 0.1
            p <- p + geom_boxplot(
              width = box_width,
              outlier.size = 0.5,
              outlier.alpha = 0.5,
              linewidth = line_thickness
            )
          }

          # Median / quartile lines — stat_summary inherits the plot's grouping
          # (x + fill), so the statistic is computed per (group × split) and
          # position_dodge(0.9) places each bar over its matching violin.
          if (isTRUE(input$fpViolinShowMedian)) {
            p <- p + stat_summary(
              fun.data = function(x) {
                m <- median(x, na.rm = TRUE)
                data.frame(y = m, ymin = m, ymax = m)
              },
              geom = "errorbar",
              width = 0.3,
              colour = "black",
              linewidth = line_thickness * 1.5,
              position = position_dodge(width = 0.9),
              show.legend = FALSE
            )
          }

          if (isTRUE(input$fpViolinShowQuartiles)) {
            p <- p +
              stat_summary(
                fun.data = function(x) {
                  q <- stats::quantile(x, 0.25, na.rm = TRUE)
                  data.frame(y = q, ymin = q, ymax = q)
                },
                geom = "errorbar",
                width = 0.25,
                colour = "grey40",
                linewidth = line_thickness,
                linetype = "dashed",
                position = position_dodge(width = 0.9),
                show.legend = FALSE
              ) +
              stat_summary(
                fun.data = function(x) {
                  q <- stats::quantile(x, 0.75, na.rm = TRUE)
                  data.frame(y = q, ymin = q, ymax = q)
                },
                geom = "errorbar",
                width = 0.25,
                colour = "grey40",
                linewidth = line_thickness,
                linetype = "dashed",
                position = position_dodge(width = 0.9),
                show.legend = FALSE
              )
          }

          # Colours
          colours <- inputDataReactive$Results$coloursList[[colsToViolin]]
          if (!is.null(colours)) {
            p <- p + scale_fill_manual(values = colours)
          }

          axis_angle <- input$fpViolinAxisAngle %||% 45
          base_size <- input$textSizeFP %||% 14

          p <- p +
            ggprism::theme_prism(base_size = base_size) +
            theme(
              axis.text.x = element_text(angle = axis_angle, hjust = 1),
              legend.position = "none"
            ) +
            labs(y = marker, x = NULL) +
            ggtitle(marker)

          # Facet by split column
          if (!is.null(fpColumnToSplit) && fpColumnToSplit %in% colnames(cd)) {
            p <- add_facet_with_counts(p, cd, fpColumnToSplit,
              input$ncolFPSplit %||% 1)
          }

          p
        })
        fp <- Filter(Negate(is.null), fp)

        featurePlotReactive$fp <- fp
        featurePlotReactive$needs_arrange <- length(fp) > 1
        featurePlotReactive$ncol <- fp_columns(input$ncolFPGene, length(fp))


      # ================================================================
      # DOT PLOT
      # ================================================================
      } else if (plot_type == "Dot Plot") {

        req(fpColumnToPlot, length(fpFeaturesToPlot) > 0)

        expr_mat <- extract_expr_matrix(sce, assayToUse, fpFeaturesToPlot)
        if (nrow(expr_mat) == 0) {
          featurePlotReactive$fp <- NULL
          return(invisible(NULL))
        }

        cd <- as.data.frame(SummarizedExperiment::colData(sce))
        expr_df <- as.data.frame(t(expr_mat))
        expr_df[[fpColumnToPlot]] <- cd[[fpColumnToPlot]]
        markers_in_df <- rownames(expr_mat)[rownames(expr_mat) %in% colnames(expr_df)]

        # Dot size is the share of cells above a threshold on the arcsinh-
        # transformed values, whichever assay and scaling are being displayed.
        positive_threshold <- input$fpDotPlotPositiveThreshold %||% 1
        if (is.na(positive_threshold)) positive_threshold <- 1
        positive_df <- as.data.frame(t(extract_expr_matrix(sce, "exprsTransformed", fpFeaturesToPlot)))

        # Scaling (cell-level or group-level)
        scaling_method <- input$fpDotPlotScaling %||% "None"
        scale_basis <- input$fpDotPlotScaleBasis %||% "cell"

        if (scaling_method == "Z-score" && scale_basis == "cell") {
          for (m in markers_in_df) {
            vals <- expr_df[[m]]
            expr_df[[m]] <- (vals - mean(vals, na.rm = TRUE)) /
              max(sd(vals, na.rm = TRUE), 1e-10)
          }
        } else if (scaling_method == "Quantile" && scale_basis == "cell") {
          for (m in markers_in_df) {
            vals <- expr_df[[m]]
            r <- rank(vals, na.last = "keep", ties.method = "average")
            expr_df[[m]] <- r / max(r, na.rm = TRUE)
          }
        }

        agg <- aggregate_expression(expr_df, markers_in_df, fpColumnToPlot,
                                    positive_df = positive_df, threshold = positive_threshold)

        # Group-level scaling applied post-aggregation
        if (scaling_method == "Z-score" && scale_basis == "group") {
          for (m in colnames(agg$avg_expr)) {
            vals <- agg$avg_expr[, m]
            agg$avg_expr[, m] <- (vals - mean(vals, na.rm = TRUE)) /
              max(sd(vals, na.rm = TRUE), 1e-10)
          }
        } else if (scaling_method == "Quantile" && scale_basis == "group") {
          for (m in colnames(agg$avg_expr)) {
            vals <- agg$avg_expr[, m]
            r <- rank(vals, na.last = "keep", ties.method = "average")
            agg$avg_expr[, m] <- r / max(r, na.rm = TRUE)
          }
        }

        # Build long data frame
        dot_df <- expand.grid(
          group = rownames(agg$avg_expr),
          marker = colnames(agg$avg_expr),
          stringsAsFactors = FALSE
        )
        dot_df$avg_expr <- as.vector(agg$avg_expr)
        dot_df$pct_expr <- as.vector(agg$pct_expr)

        dot_scale <- input$fpDotPlotDotScale %||% 10
        flip <- isTRUE(input$umapFeaturePlotDotplotFlip %||% TRUE)
        hide_border <- isTRUE(input$fpDotPlotHideBorder)
        hide_legend <- isTRUE(input$fpDotPlotHideLegend)
        legend_pos <- input$fpDotPlotLegendPosition %||% "right"
        uniform_size <- isTRUE(input$fpDotPlotUniformSize)
        base_size <- input$textSizeFP %||% 14

        if (uniform_size) {
          p <- ggplot(dot_df, aes(
            x = .data[["marker"]],
            y = .data[["group"]],
            colour = .data[["avg_expr"]]
          )) +
            geom_point(size = dot_scale / 2)
        } else {
          p <- ggplot(dot_df, aes(
            x = .data[["marker"]],
            y = .data[["group"]],
            size = .data[["pct_expr"]],
            colour = .data[["avg_expr"]]
          )) +
            geom_point(stroke = if (hide_border) 0 else 0.5) +
            scale_size_continuous(range = c(0, dot_scale),
                                  name = paste0("% of cells\nabove ", positive_threshold))
        }

        p <- p +
          theme_classic(base_size = base_size) +
          theme(
            axis.text.x = element_text(angle = 45, hjust = 1),
            panel.grid = element_blank(),
            legend.position = if (hide_legend) "none" else legend_pos
          ) +
          labs(x = NULL, y = NULL)

        p <- apply_continuous_scale(
          p, input$viridisColourFP %||% "viridis", viridisFlip, "colour")
        if (flip) p <- p + coord_flip()

        featurePlotReactive$fp <- p
        featurePlotReactive$needs_arrange <- FALSE
        featurePlotReactive$ncol <- 1


      # ================================================================
      # HEATMAP PER CELL (ComplexHeatmap)
      # ================================================================
      } else if (plot_type == "Heatmap per cell") {

        req(fpColumnToPlot, length(fpFeaturesToPlot) > 0)

        expr_mat <- extract_expr_matrix(sce, assayToUse, fpFeaturesToPlot)
        if (ncol(expr_mat) == 0 || nrow(expr_mat) == 0) {
          featurePlotReactive$fp <- NULL
          return(invisible(NULL))
        }

        group_ids <- factor(sce[[fpColumnToPlot]])
        fp <- make_percell_heatmap(
          expr_mat = expr_mat,
          group_ids = group_ids,
          group_colours = inputDataReactive$Results$coloursList[[fpColumnToPlot]],
          palette = input$viridisColourFP %||% "viridis",
          direction = viridisFlip
        )

        featurePlotReactive$fp <- fp
        featurePlotReactive$needs_arrange <- FALSE
        featurePlotReactive$ncol <- 1


      # ================================================================
      # HEATMAP PER CLUSTER (aggregated geom_tile)
      # ================================================================
      } else if (plot_type == "Heatmap per cluster") {

        heatmap_group <- if (is.null(fpColumnToPlot)) "cluster_id" else fpColumnToPlot
        features_to_use <- if (length(fpFeaturesToPlot) > 0) {
          fpFeaturesToPlot
        } else {
          rownames(sce)
        }

        fp <- tryCatch({
          expr_mat <- extract_expr_matrix(sce, assayToUse, features_to_use)
          cd <- as.data.frame(SummarizedExperiment::colData(sce))
          df <- as.data.frame(t(expr_mat))
          df[[heatmap_group]] <- cd[[heatmap_group]]
          markers_in_df <- rownames(expr_mat)[rownames(expr_mat) %in% colnames(df)]
          agg_result <- aggregate_expression(df, markers_in_df, heatmap_group)
          mat <- agg_result$avg_expr
          mat[is.na(mat)] <- 0

          # Scaling
          scaling_method <- input$umapFeaturePlotHeatmapScaling %||% "None"
          scale_basis <- input$umapFeaturePlotHeatmapScaleBasis %||% "cell"

          if (scaling_method == "Z-score") {
            if (scale_basis == "group") {
              # Z-score per marker across groups
              for (m in colnames(mat)) {
                vals <- mat[, m]
                mat[, m] <- (vals - mean(vals, na.rm = TRUE)) /
                  max(sd(vals, na.rm = TRUE), 1e-10)
              }
            } else {
              # Cell-level z-score: re-aggregate from scaled cell data
              scaled_df <- df
              for (m in markers_in_df) {
                vals <- scaled_df[[m]]
                scaled_df[[m]] <- (vals - mean(vals, na.rm = TRUE)) /
                  max(sd(vals, na.rm = TRUE), 1e-10)
              }
              agg_scaled <- aggregate_expression(scaled_df, markers_in_df, heatmap_group)
              mat <- agg_scaled$avg_expr
              mat[is.na(mat)] <- 0
            }
          } else if (scaling_method == "Quantile") {
            if (scale_basis == "group") {
              for (m in colnames(mat)) {
                vals <- mat[, m]
                r <- rank(vals, na.last = "keep", ties.method = "average")
                mat[, m] <- r / max(r, na.rm = TRUE)
              }
            } else {
              scaled_df <- df
              for (m in markers_in_df) {
                vals <- scaled_df[[m]]
                r <- rank(vals, na.last = "keep", ties.method = "average")
                scaled_df[[m]] <- r / max(r, na.rm = TRUE)
              }
              agg_scaled <- aggregate_expression(scaled_df, markers_in_df, heatmap_group)
              mat <- agg_scaled$avg_expr
              mat[is.na(mat)] <- 0
            }
          }

          # Hierarchical clustering
          do_cluster <- isTRUE(input$umapFeaturePlotHeatmapCluster %||% TRUE)
          if (do_cluster && nrow(mat) > 1) {
            row_ord <- rownames(mat)[hclust(dist(mat, "euclidean"), "ward.D")$order]
          } else {
            row_ord <- rownames(mat)
          }
          if (do_cluster && ncol(mat) > 1) {
            col_ord <- colnames(mat)[hclust(dist(t(mat), "euclidean"), "ward.D")$order]
          } else {
            col_ord <- colnames(mat)
          }

          # Reshape to long format
          # Group and feature names stay text ("01" is not 1)
          long <- heatmap_long_table(mat, row_ord, col_ord)

          # Custom colour limits
          if (isTRUE(input$heatmapClusterCustomLimits)) {
            lo <- input$heatmapClusterLimitLow %||% -2
            hi <- input$heatmapClusterLimitHigh %||% 2
            long$mean <- pmax(lo, pmin(hi, long$mean))
          }

          do_flip <- isTRUE(input$umapFeaturePlotHeatmapFlip %||% TRUE)
          base_size <- input$textSizeFP %||% 14

          if (do_flip) {
            p <- ggplot(long, aes(x = .data$group, y = .data$feature,
              fill = .data$mean)) +
              labs(x = heatmap_group, y = NULL)
          } else {
            p <- ggplot(long, aes(x = .data$feature, y = .data$group,
              fill = .data$mean)) +
              labs(x = NULL, y = heatmap_group)
          }

          p <- p +
            geom_tile(color = "white", linewidth = 0.5) +
            scale_x_discrete(expand = c(0, 0), position = "top") +
            scale_y_discrete(expand = c(0, 0)) +
            coord_equal() +
            theme_minimal(base_size = base_size) +
            theme(
              axis.text.x.top = element_text(angle = 45, hjust = 0, vjust = 0),
              axis.text.x.bottom = element_blank(),
              axis.ticks.x.bottom = element_blank(),
              panel.grid = element_blank(),
              panel.border = element_rect(fill = NA, color = "black", linewidth = 1),
              legend.position = "bottom",
              plot.background = element_rect(fill = "white", color = "white"),
              panel.background = element_rect(fill = "white", color = "white")
            )

          apply_continuous_scale(
            p, input$viridisColourFP %||% "viridis", viridisFlip, "fill")

        }, error = function(e) {
          showNotification(paste("Heatmap error:", e$message), type = "error")
          NULL
        })

        featurePlotReactive$fp <- fp
        featurePlotReactive$needs_arrange <- FALSE
        featurePlotReactive$ncol <- 1


      # ================================================================
      # RIDGE PLOT
      # ================================================================
      } else if (plot_type == "Ridge Plot") {

        req(fpColumnToPlot, length(fpFeaturesToPlot) > 0)

        hide_legend <- isTRUE(input$fpRidgePlotHideLegend %||% TRUE)
        legend_pos <- if (hide_legend) {
          "none"
        } else {
          input$fpRidgePlotLegendPosition %||% "none"
        }

        # Batch-extract expression + colData once (avoid per-marker S4 dispatch)
        cd_ridge <- as.data.frame(SummarizedExperiment::colData(sce))
        ridge_row_idx <- match(fpFeaturesToPlot, rownames(sce))
        na_pos_r <- is.na(ridge_row_idx)
        if (any(na_pos_r)) {
          ridge_row_idx[na_pos_r] <- match(gsub("-", "_", fpFeaturesToPlot[na_pos_r]), rownames(sce))
        }
        valid_ridge <- !is.na(ridge_row_idx)
        expr_ridge <- if (any(valid_ridge)) {
          SummarizedExperiment::assay(sce, assayToUse)[ridge_row_idx[valid_ridge], , drop = FALSE]
        } else {
          NULL
        }

        fp <- lapply(fpFeaturesToPlot, function(marker) {
          if (!marker %in% rownames(expr_ridge)) {
            alt <- gsub("-", "_", marker)
            if (!alt %in% rownames(expr_ridge)) return(NULL)
          }

          cd <- cd_ridge
          cd[[marker]] <- as.numeric(expr_ridge[
            if (marker %in% rownames(expr_ridge)) marker else gsub("-", "_", marker), ])

          colours <- inputDataReactive$Results$coloursList[[fpColumnToPlot]]
          base_size <- input$textSizeFP %||% 14

          p <- ggplot(cd, aes(
            x = .data[[marker]],
            y = .data[[fpColumnToPlot]],
            fill = .data[[fpColumnToPlot]]
          )) +
            ggridges::geom_density_ridges(scale = 1.2, alpha = 0.7) +
            ggprism::theme_prism(base_size = base_size) +
            theme(legend.position = legend_pos) +
            labs(x = marker, y = NULL) +
            ggtitle(marker)

          if (!is.null(colours)) {
            p <- p + scale_fill_manual(values = colours)
          }

          # Facet by split column
          if (!is.null(fpColumnToSplit) && fpColumnToSplit %in% colnames(cd)) {
            p <- add_facet_with_counts(p, cd, fpColumnToSplit,
              input$ncolFPSplit %||% 1)
          }

          p
        })
        fp <- Filter(Negate(is.null), fp)

        featurePlotReactive$fp <- fp
        featurePlotReactive$needs_arrange <- length(fp) > 1
        featurePlotReactive$ncol <- fp_columns(input$ncolFPGene, length(fp))


      } # end plot type switch

    }, error = function(e) {
      if (!inherits(e, "shiny.silent.error")) {
        showNotification(conditionMessage(e), type = "error")
      }
    })
  }
)


# ── 8. Render Feature Plot Output ───────────────────────────────────────────
output$umapFeaturePlotOutput <- renderPlot(
  {
    fp <- greek_plot(featurePlotReactive$fp, inputDataReactive$Results$markerDisplay)
    # Say what to do rather than show an empty box
    validate(need(length(genesReactive$genes) > 0,
      "Pick one or more markers to plot: choose them in 'Select markers to plot', or paste a list."))
    # Nothing to draw (a filter left no cells, say): the reason, not a blank
    validate(need(is.null(featurePlotReactive$message), featurePlotReactive$message))
    if (is.null(fp)) return(NULL)

    # ComplexHeatmap objects need draw()
    if (inherits(fp, "Heatmap") || inherits(fp, "HeatmapList")) {
      ComplexHeatmap::draw(fp)

    # Multi-plot: patchwork assembly
    } else if (isTRUE(isolate(featurePlotReactive$needs_arrange)) && is.list(fp)) {
      fp_clean <- Filter(Negate(is.null), fp)
      if (length(fp_clean) == 0) return(NULL)
      patchwork::wrap_plots(fp_clean,
        ncol = isolate(featurePlotReactive$ncol) %||% 1)

    # Single plot in a list
    } else if (is.list(fp) && length(fp) == 1) {
      fp[[1]]

    # Direct ggplot
    } else {
      fp
    }
  },
  height = function() input$figHeightFP %||% 450,
  # 0 fits the plot to its box; any other number fixes the width in pixels
  width = function() {
    w <- input$figWidthFP %||% 0
    if (w > 0) w else max(300, session$clientData$output_umapFeaturePlotOutput_width %||% 1000)
  }
)
