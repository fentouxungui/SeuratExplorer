# ui.R
## the UI side

#' some menu items of the dashboard sidebar
#' @description
#' to generate some menu items for the dashboard, which can be integrated to other
#' packages, such as 'fentouxungui/SeuratExplorerServer' from github.
#'
#' @import shiny markdown
#' @import shinyBS
#' @importFrom shinydashboard menuItem menuSubItem
#' @importFrom shinyjs useShinyjs
#' @export
#' @return return some menu items for the dashboard
#' @examples
#' explorer_sidebar_ui()
#'
explorer_sidebar_ui <- function(){
  # to make shinyBS::updateCollapse() runs correctly, refer to: https://github.com/ebailey78/shinyBS/issues/92
  shiny::addResourcePath("sbs", system.file("www", package="shinyBS"))

  # Thin divider between menu groups. It is a plain <li> with no height of its
  # own (only the 1px border), so the spacing of the surrounding items is
  # unchanged; the side margins inset the line from the menu edges.
  menu_divider <- function(class = NULL){
    tags$li(
      class = class,
      style = paste0("list-style: none; height: 0; margin: 0 12px; padding: 0; ",
                     "border-top: 1px solid rgba(255, 255, 255, 0.15);")
    )
  }

  # Tooltip texts for each menu item (hover to show)
  tooltips <- c(
    dimplot = "Visualize cells in reduced dimensions (UMAP / t-SNE / PCA), colored by cluster or split by metadata.",
    featureplot = "Overlay gene expression values on a dimensionality reduction plot.",
    spatial_cluster = "Visualize spatial transcriptomics spots or cells coloured by cluster / metadata groups (Visium, Visium HD, Slide-seq and FOV-based imaging data such as Xenium).",
    spatial_feature = "Visualize gene expression on spatial transcriptomics spots or cells (Visium, Visium HD, Slide-seq and FOV-based imaging data such as Xenium).",
    spatial_linked = "Link a dimensionality reduction (UMAP / t-SNE / PCA) with the tissue image: brush a region, click a point or hover to highlight the matching cells in both panels.",
    cropregion = "Keep only the cells inside a rectangle drawn on the spatial plot; the cropped object is used by every page and can be restored until a new dataset is loaded.",
    vlnplot = "Compare gene expression distributions across clusters.",
    dotplot = "Show expression percentage and average level across clusters in a dot matrix.",
    heatmap = "Gene expression heatmap at single-cell level.",
    averagedheatmap = "Gene expression heatmap averaged per cluster.",
    ridgeplot = "Gene expression density ridges across clusters.",
    cellratioplot = "Cell-type proportion across samples or groups.",
    degs = "Find marker genes per cluster, differential genes between two groups, or spatially variable features on a tissue image.",
    topgenes = "Find highly expressed genes per cluster.",
    featuresummary = "Summarize gene expression (mean / median / percentage) per cluster.",
    featurecorrelation = "Calculate gene-gene expression correlations.",
    renameclusters = "Interactively rename cluster labels.",
    reorderclusters = "Reorder a cluster resolution's levels without changing which cells belong to each group.",
    clustercolors = "Assign custom colors to the groups of a cluster resolution and share them across plots.",
    geneclusters = "Group cells by a gene's expression level with custom cutoffs.",
    combinedclusters = "Combine two cluster annotations into a new grouping.",
    clustercells = "Cluster cells from a chosen reduction and save the group labels as a new metadata column.",
    addmodulescore = "Score cells with a gene set using AddModuleScore (Seurat) or AUCell.",
    featuresdf = "Search and browse feature / gene names across assays.",
    cellmetadata = "Browse and download cell-level metadata.",
    objectstructure = "Inspect the structure of the Seurat object.",
    exportdata = "Export the current object (with in-session annotations), optionally subset by cluster metadata."
  )

  conditionalPanel(
    condition = "output.file_loaded",
    sidebarMenu(menuItem(text = "Explorer", tabName = "explorer", icon = shiny::icon("dashboard"), startExpanded = TRUE,
                         menuSubItem(text = span(title = tooltips[["dimplot"]], "Dim Reduction Plot"), tabName = "dimplot", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["featureplot"]], "Feature Plot"), tabName = "featureplot", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["vlnplot"]], "Violin Plot"), tabName = "vlnplot", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["dotplot"]], "Dot Plot"), tabName = "dotplot", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["heatmap"]], "Heatmap Cell Level"), tabName = "heatmap", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["averagedheatmap"]], "Heatmap Group Averaged"), tabName = "averagedheatmap", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["ridgeplot"]], "Ridge Plot"), tabName = "ridgeplot", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["cellratioplot"]], "Cell Percentage Plot"), tabName = "cellratioplot", icon = shiny::icon("angle-right")),
                         menu_divider(),
                         menuSubItem(text = span(title = tooltips[["spatial_cluster"]], "Spatial Cluster Plot", tags$small(class = "label label-info", title = "This feature is still under validation", style = "margin-left: 4px; font-size: 8px; padding: 1px 3px;", "BETA")), tabName = "spatial_cluster", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["spatial_feature"]], "Spatial Feature Plot", tags$small(class = "label label-info", title = "This feature is still under validation", style = "margin-left: 4px; font-size: 8px; padding: 1px 3px;", "BETA")), tabName = "spatial_feature", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["spatial_linked"]], "Linked Spatial Plot", tags$small(class = "label label-info", title = "This feature is still under validation", style = "margin-left: 4px; font-size: 8px; padding: 1px 3px;", "BETA")), tabName = "spatial_linked", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["cropregion"]], "Crop Spatial Region", tags$small(class = "label label-info", title = "This feature is still under validation", style = "margin-left: 4px; font-size: 8px; padding: 1px 3px;", "BETA")), tabName = "cropregion", icon = shiny::icon("angle-right")),
                         menu_divider(class = "se-spatial-divider"),
                         menuSubItem(text = span(title = tooltips[["degs"]], "DEGs Analysis"), tabName = "degs", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["topgenes"]], "Top Expressed Features"), tabName = "topgenes", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["featuresummary"]], "Feature Summary"), tabName = "featuresummary", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["featurecorrelation"]], "Feature Correlation"), tabName = "featurecorrelation", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["addmodulescore"]], "Module Score"), tabName = "addmodulescore", icon = shiny::icon("angle-right")),
                         menu_divider(),
                         menuSubItem(text = span(title = tooltips[["clustercells"]], "Cluster Cells", tags$small(class = "label label-info", title = "This feature is still under validation", style = "margin-left: 4px; font-size: 8px; padding: 1px 3px;", "BETA")), tabName = "clustercells", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["renameclusters"]], "Rename Clusters"), tabName = "renameclusters", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["reorderclusters"]], "Reorder Cluster Levels"), tabName = "reorderclusters", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["clustercolors"]], "Cluster Colors"), tabName = "clustercolors", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["geneclusters"]], "Gene Based Cluster"), tabName = "geneclusters", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["combinedclusters"]], "Combination Based Cluster"), tabName = "combinedclusters", icon = shiny::icon("angle-right")),
                         menu_divider(),
                         menuSubItem(text = span(title = tooltips[["featuresdf"]], "Search Features"), tabName = "featuresdf", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["cellmetadata"]], "Cell Metadata"), tabName = "cellmetadata", icon = shiny::icon("angle-right")),
                         menuSubItem(text = span(title = tooltips[["objectstructure"]], "Object Structure"), tabName = "objectstructure", icon = shiny::icon("angle-right")),
                         if (isTRUE(getOption("SeuratExplorerEnableObjectExport", TRUE))) {
                           menuSubItem(text = span(title = tooltips[["exportdata"]], "Export Data"), tabName = "exportdata", icon = shiny::icon("angle-right"))
                         },
                         menuSubItem(text = "About", tabName = "about", icon = shiny::icon("angle-right"))
                         )
                )
    )
}

# One-line explanations shown as native tooltips on parameter labels, keyed by
# input id. Only ids present on the rendered page get a tooltip, so entries can
# be added page by page without touching the controls themselves.
param_hints <- function() {
  hints <- c(
    DimDimensionReduction = "Embedding used to lay out the cells (UMAP, t-SNE or PCA).",
    DimClusterResolution = "Metadata column that defines the groups used to color and label the cells.",
    DimShowLabel = "Print each group name at the center of its cells.",
    DimShowLegend = "Show the color legend next to the plot.",
    DimLegendPos = "Where the legend is drawn: right, top or bottom.",
    DimLabelSize = "Font size of the group labels.",
    DimLabelBox = "Draw a white box behind each group label so it stays readable on top of the cells.",
    DimLabelRepel = "Push overlapping group labels apart with ggrepel instead of printing them at the group center.",
    DimPointSize = "Size of each cell's point. Smaller values keep dense embeddings readable.",
    DimPointOpacity = "Opacity of the points (1 = opaque). Lower values show the point density in crowded embeddings.",
    DimSplit = "Draw one panel per level of this metadata column.",
    DimHighlightedClusters = "Color only these groups; the other cells are drawn in gray.",
    DimPlotMode = "Let SeuratExplorer size the plotting area to the window. Turn off to set the width and height yourself.",
    DimPlotHWRatio = "Height of the plot relative to its width when the plotting area is sized automatically.",
    DimPlotStyle = "How the axes are drawn: the standard Seurat axes with ticks and titles, or a minimal theme_void panel with two arrow axes labelled with the reduction names.",
    DimArrowLength = "Length of the two axis arrows as a percentage of the embedding axis range (38.2% = 1 - 0.618, the golden-ratio example).",
    DimArrowLineWidth = "Thickness of the axis arrow lines.",
    DimArrowHeadSize = "Length of the arrow heads in centimetres.",
    DimArrowAxisTextSize = "Font size of the axis labels drawn next to the arrows.",
    DimArrowShowAxisLabels = "Print the axis names (e.g. UMAP 1 / UMAP 2) next to the arrows. Turn off to keep only the arrows.",
    DimArrowAllPanels = "Draw the axis arrows on every split panel instead of only on the first one.",
    DimStripTextSize = "Font size of the panel titles when the plot is split.",
    FeatureGeneSymbol = "One gene per line (or comma-separated); each gene is drawn on the embedding.",
    FeatureDimensionReduction = "Embedding used to lay out the cells.",
    FeatureAssay = "Assay that supplies the expression values.",
    FeatureSlot = "Slot read from the assay; data holds normalized expression.",
    FeatureClusterResolution = "Grouping used for the cluster labels.",
    FeatureSplit = "Draw one panel per level of this metadata column.",
    FeatureShowLabel = "Print cluster names at the center of each group.",
    FeatureLabelSize = "Font size of the cluster labels.",
    FeaturePlotLowestExprColor = "Color for cells with the lowest expression.",
    FeaturePlotHighestExprColor = "Color for cells with the highest expression.",
    FeaturePointAlpha = "Point opacity; lower it when dense regions overlap.",
    FeatureMinCutoff = "Hide cells below this expression percentile.",
    FeatureMaxCutoff = "Hide cells above this expression percentile.",
    FeaturePointSize = "Size of each cell's point.",
    FeaturePlotMode = "Let SeuratExplorer size the plot to the window; turn off to set width and height.",
    FeaturePlotStyle = "How the axes are drawn: the standard Seurat axes with ticks and titles, or a minimal theme_void panel with two arrow axes labelled with the reduction names.",
    FeatureArrowLength = "Length of the two axis arrows as a percentage of the embedding axis range (38.2% = 1 - 0.618, the golden-ratio example).",
    FeatureArrowLineWidth = "Thickness of the axis arrow lines.",
    FeatureArrowHeadSize = "Length of the arrow heads in centimetres.",
    FeatureArrowAxisTextSize = "Font size of the axis labels drawn next to the arrows.",
    FeatureArrowShowAxisLabels = "Print the axis names (e.g. UMAP 1 / UMAP 2) next to the arrows. Turn off to keep only the arrows.",
    FeatureArrowAllPanels = "Draw the axis arrows on every panel instead of only on the first panel of each gene row (or the first panel when there is no split).",
    FeatureTitleSize = "Font size of the panel titles (gene names, or the split-level names when split is used) in both plot styles.",
    VlnGeneSymbol = "One gene per line (or comma-separated).",
    VlnAssay = "Assay that supplies the expression values.",
    VlnSlot = "Slot read from the assay; data holds normalized expression.",
    VlnSplitBy = "Split each cluster's violin by the levels of this metadata column; two-level columns can be drawn as split violins.",
    VlnClusterResolution = "Grouping shown along the x-axis.",
    VlnIdentsSelected = "Which levels of that grouping to include.",
    VlnSplitPlot = "Split each violin in two by the Split by variable (two-level variables only).",
    VlnStackPlot = "Stack the violins of several genes in one panel. Stacked violins do not show jittered cells.",
    VlnFlipPlot = "Swap the x and y axes.",
    VlnFillBy = "Color the stacked violins by gene or by cluster.",
    VlnSort = "Order the clusters on the x-axis by their mean expression of the plotted gene.",
    VlnAdjust = "Bandwidth adjustment for the violin density estimate; lower values show more detail, higher values are smoother.",
    VlnSameYLimits = "Use the same y-axis scale for every gene so their expression levels can be compared directly.",
    VlnYMax = "Upper limit of the y-axis; leave blank to use the data range. Ignored while the axis is on a log scale.",
    VlnLog = "Usually leave this off for the data slot (already log-normalized): ticking it applies a second log10(x + 1) compression. Useful for very wide expression ranges or non-log-transformed layers such as counts. Note the axis labels show x + 1 (so 0 becomes 1), the violin shape is on the log scale, and Y-axis maximum is ignored while ticked.",
    VlnXTextAngle = "Rotation angle of the x-axis cluster labels. 45 degrees matches Seurat's default.",
    VlnPointSize = "Size of the jittered cells on each violin; 0 hides them.",
    VlnPointAlpha = "Opacity of the jittered cells.",
    VlnNcol = "Number of panels per row when several genes are plotted. Auto uses Seurat's default grid.",
    VlnPlotMode = "Let SeuratExplorer size the plot to the window.",
    DotGeneSymbol = "One gene per line (or comma-separated).",
    DotAssay = "Assay that supplies the expression values (data slot only).",
    DotSplitBy = "Split each cluster's dots by the levels of this metadata column; the colour pickers are hidden while split is set.",
    DotClusterResolution = "Grouping shown along the x-axis.",
    DotIdentsSelected = "Which levels of that grouping to include.",
    DotClusterIdents = "Order the x-axis groups by hierarchical clustering of the plotted features.",
    IntraClusterDotplotSubsetCells = "Keep only cells matching these conditions before plotting.",
    DotXTextAngle = "Rotation angle of the x-axis cluster labels (0, 45 or 90 degrees).",
    DotFlipCoordinate = "Swap the x and y axes.",
    DotScaleExpression = "Scale each feature's average expression across groups before colouring. Turn off to colour by log1p average expression.",
    DotColMin = "Lower limit of the scaled average-expression colour scale (values below are clipped). Used while Scale expression is ticked.",
    DotColMax = "Upper limit of the scaled average-expression colour scale (values above are clipped). Used while Scale expression is ticked.",
    DotDotMin = "Hide dots for groups where fewer than this percentage of cells express the feature.",
    DotPlotLowestExprColor = "Color for the lowest average expression.",
    DotPlotHighestExprColor = "Color for the highest average expression.",
    DotDotScale = "Overall size of the dots.",
    DotScaleBy = "Scale dot size by radius or by area (size).",
    DotScaleMin = "Lower clamp for the percent-expressed dot-size scale, in percent. Leave blank for automatic.",
    DotScaleMax = "Upper clamp for the percent-expressed dot-size scale, in percent. Leave blank for automatic.",
    DotShowLegend = "Show the Percent Expressed size legend and the Average Expression colour bar.",
    DotLegendPos = "Where to place the legend(s): right (stacked vertically), or top / bottom (laid out horizontally).",
    DotPlotMode = "Let SeuratExplorer size the plot to the window.",
    HeatmapGeneSymbol = "One gene per line (or comma-separated).",
    HeatmapAssay = "Assay that supplies the expression values.",
    HeatmapSlot = "Slot read from the assay; data or scale.data.",
    HeatmapClusterResolution = "Grouping shown across the columns.",
    HeatmapIdentsSelected = "Which levels of that grouping to include.",
    HeatmapDispMin = "Lower display limit; expression values below are clipped to this colour.",
    HeatmapDispMax = "Upper display limit; values above are clipped. Leave blank for Seurat's default (2.5 for scale.data, 6 otherwise).",
    HeatmapShowGroupBar = "Draw the cluster group colour bar (and its labels) above the heatmap.",
    HeatmapShowClusterLabel = "Print the cluster names above the group colour bar.",
    HeatmapDrawLines = "Draw white separator gaps between clusters.",
    HeatmapTextSize = "Font size of the cluster labels shown above the group colour bar.",
    HeatmapTextHjust = "Horizontal adjustment of the cluster labels above the group colour bar.",
    HeatmapTextVjust = "Vertical adjustment of the cluster labels above the group colour bar.",
    HeatmapTextRatateAngle = "Rotation of the cluster labels above the group colour bar, in degrees.",
    HeatmapGroupBarHeight = "Height of the group colour bar shown above the heatmap.",
    HeatmapLineWidth = "Width of the white separator gap between groups, measured in cells (Seurat's lines.width).",
    HeatmapRaster = "Use geom_raster (TRUE, faster) instead of geom_tile (FALSE, sharper vector cells in PDF exports).",
    HeatmapShowLegend = "Show the Expression colour bar and the Identity group legend.",
    HeatmapLegendPos = "Where to place the legends: right (stacked vertically), or top / bottom (laid out horizontally).",
    HeatmapFeatureTextSize = "Font size of the gene labels.",
    HeatmapPlotMode = "Let SeuratExplorer size the plot to the window.",
    AveragedHeatmapGeneSymbol = "One gene per line (or comma-separated).",
    AveragedHeatmapAssay = "Assay that supplies the expression values.",
    AveragedHeatmapClusterResolution = "Grouping whose average expression is shown.",
    AveragedHeatmapIdentsSelected = "Which levels of that grouping to include.",
    AveragedHeatmapClusterClusters = "Order the cluster columns by hierarchical clustering.",
    AveragedHeatmapClusterFeatures = "Order the gene rows by hierarchical clustering.",
    AveragedHeatmapRangeMin = "Lower z-score limit of the colour scale; values below are clipped.",
    AveragedHeatmapRangeMax = "Upper z-score limit of the colour scale; values above are clipped.",
    AveragedHeatmapClusterTextSize = "Font size of the cluster labels.",
    AveragedHeatmapClusterTextRatateAngle = "Rotation of the cluster labels, in degrees.",
    AveragedHeatmapFeatureTextSize = "Font size of the gene labels.",
    AveragedHeatmapShowRowNames = "Show the gene names beside the heatmap rows.",
    AveragedHeatmapBorder = "Draw borders around the heatmap cells.",
    AveragedHeatmapPlotMode = "Let SeuratExplorer size the plot to the window.",
    RidgeplotGeneSymbol = "One gene per line (or comma-separated).",
    RidgeplotAssay = "Assay that supplies the expression values.",
    RidgeplotSlot = "Slot read from the assay; data holds normalized expression.",
    RidgeplotClusterResolution = "Grouping shown along the y-axis.",
    RidgeplotIdentsSelected = "Which levels of that grouping to include.",
    RidgeplotNumberOfColumns = "Number of panels per row when several genes are plotted.",
    RidgeplotStackPlot = "Overlay all genes as separate ridges per group.",
    RidgeplotFillBy = "Color the stacked ridges by gene or by cluster.",
    RidgeplotSort = "Order the clusters on the y-axis by their mean expression of the plotted gene.",
    RidgeplotLog = "Usually leave this off for the data slot (already log-normalized): ticking it applies a second log10(x + 1) compression. Useful for very wide expression ranges or non-log-transformed layers such as counts. Note the axis labels show x + 1 (so 0 becomes 1), the ridge shape is on the log scale, and the expression-axis maximum is ignored while ticked.",
    RidgeplotXMax = "Upper limit of the expression axis; leave blank to use the data range. Ignored while the axis is on a log scale or the plots are stacked.",
    RidgeplotSameXLims = "Use the same expression-axis scale for every gene so their distributions can be compared directly.",
    RidgeplotTitleSize = "Font size of the gene panel titles (also applies to the facet strip titles in stacked ridge plots).",
    RidgeplotPlotMode = "Let SeuratExplorer size the plot to the window.",
    CellratioFillChoice = "Metadata column whose levels are stacked as colors.",
    CellratioXChoice = "Metadata column shown along the x-axis.",
    CellratioFacetChoice = "Split the plot into one panel per level of this column.",
    CellratioSubsetCells = "Keep only cells matching these conditions before computing percentages.",
    CellratioShowSampleSize = "Print the number of cells above each x-axis group.",
    CellratioShowPercent = "Print the percentages: inside the stacked segments (flow style) or above the bars (grouped style). Switching the plot style resets it to the default of that style.",
    CellratioPercentCutoff = "Hide labels for segments smaller than this percentage.",
    CellratioPercentDigits = "Number of decimal places in the printed percentages.",
    CellratioPercentListRare = "List the segments hidden by the cutoff below the plot.",
    CellratioColumnWidth = "Width of each stacked column.",
    CellratioFlowAlpha = "Opacity of the flows between columns.",
    CellratioFlowCurve = "Curvature of the flows between columns.",
    CellratioMode = "Let SeuratExplorer size the plot to the window.",
    FeaturePlotHWRatio = "Height of the plot relative to its width when the plotting area is sized automatically.",
    VlnShowLegend = "Show the color legend.",
    VlnLegendNcol = "Number of columns used to lay out the legend.",
    VlnXlabelSize = "Font size of the x-axis text (cluster labels).",
    VlnYlabelSize = "Font size of the y-axis text (expression tick labels).",
    VlnPlotHWRatio = "Height of the plot relative to its width when the plotting area is sized automatically.",
    DotXlabelSize = "Font size of the x-axis text (cluster labels).",
    DotYlabelSize = "Font size of the y-axis text (cluster labels).",
    DotPlotHWRatio = "Height of the plot relative to its width when the plotting area is sized automatically.",
    IntraClusterDotplotSubsetCellsSelectedClusters = "Levels of the selected column to keep.",
    HeatmapPlotHWRatio = "Height of the plot relative to its width when the plotting area is sized automatically.",
    AveragedHeatmapPlotHWRatio = "Height of the plot relative to its width when the plotting area is sized automatically.",
    RidgeplotXlabelSize = "Font size of the x-axis text (expression tick labels).",
    RidgeplotYlabelSize = "Font size of the y-axis text (cluster labels).",
    RidgeplotHWRatio = "Height of the plot relative to its width when the plotting area is sized automatically.",
    CellratioShowLegend = "Show the color legend.",
    CellratioLegendNcol = "Number of columns used to lay out the legend.",
    CellratioRotateAxis = "Rotate x-axis labels for long names.",
    CellratioSubsetCellsSelectedClusters = "Levels of the selected column to keep.",
    CellratioPercentSize = "Font size of the percentage labels.",
    CellratioPercentColor = "Color of the percentage labels; Automatic picks a contrasting color.",
    CellratioPlotHWRatio = "Height of the plot relative to its width when the plotting area is sized automatically.",
    CellratioPlotStyle = "How the percentages are drawn: flow/alluvial stacked bars, or grouped bars (one bar per level of Facet by, showing the selected level of Fill by).",
    CellratioGroupLevelChoice = "Level of the Fill-by column drawn by the grouped-bar style.",
    CellratioBarWidth = "Grouped bars only: width of one bar relative to one x-axis slot. A group is scaled down automatically when its bars would overlap.",
    CellratioBarGap = "Grouped bars only: distance between the bars of the same x category.",
    CellratioYMax = "Grouped bars only: upper limit of the y axis. Auto fits the data, 100% fixes it at 100%, Custom lets you type a percentage (rounded up to the next tick step, never above 100%).",
    CellratioYMaxCustom = "Grouped bars only: custom upper limit in percent (5-100). Raised to the next tick step when the data or the percentage labels need more room.",
    CellratioYStep = "Grouped bars only: distance between two y-axis ticks.",
    CellratioLegendPos = "Where the legend is drawn: top and bottom lay it out as a horizontal row, right as a vertical column, none hides it like unchecking Show legend. Defaults: right for the flow style, top for the grouped style; switching the plot style resets it.",
    CellratioAxisTextSize = "Font size of the axis tick labels. Defaults: 13.2 for the flow style, 12.5 for the grouped style; switching the plot style resets it.",
    CellratioAxisTitleSize = "Font size of the axis titles. Defaults: 16.5 for the flow style, 14.5 for the grouped style; switching the plot style resets it.",
    ClusterMarkersClusterResolution = "Grouping used to define the clusters whose markers are computed.",
    ClusterMarkersFor = "Which clusters to compute markers for: All clusters tests every cluster against the rest, or pick one cluster to test only that cluster against all other cells. Changing Cluster Resolution resets this to All clusters.",
    ConservedClusterResolution = "Grouping whose levels are the clusters tested for conserved markers; changing it rebuilds the cluster list and the design check below.",
    ConservedGroupVar = "Condition column that splits the cells. Each condition is tested on its own, so a marker has to hold in every one of them.",
    ConservedIdents = "Clusters to test. All clusters are selected by default; a cluster needs at least 3 cells in two conditions, otherwise it is skipped and reported.",
    ConservedSummaryOnly = "Shown when more than four conditions are selected: the table keeps, per gene, the statistics of the condition with the largest fold change plus the two combined p-values. The downloaded CSV always contains every condition.",
    DEGsAssay = "Assay used for the differential expression test.",
    logfcthreshold = "Minimum log fold change for a gene to be reported.",
    testuse = "Statistical test used for the comparison. The model, strengths and limits of the selected test are summarised just below, with a full comparison table.",
    minpct = "Gene must be expressed in at least this fraction: of cells for the cell-level tests, of sample profiles for the sample-level test.",
    mindiffpct = "Minimum difference in the fraction of expressing cells between the two groups.",
    IntraClusterDEGsCustomizedGroups = "Metadata column that defines the groups being compared.",
    IntraClusterDEGsCustomizedGroupsCase = "Level or levels treated as the case group (positive log fold change).",
    IntraClusterDEGsCustomizedGroupsControl = "Level or levels treated as the control group.",
    IntraClusterDEGsCovariates = "Metadata columns added as terms in the model (LR, negbinom and poisson only). p-values come from the adjusted model; avg_log2FC stays the marginal difference.",
    PbSampleCol = "Metadata column that identifies the biological sample (donor, subject or 10X lane); the cells of one sample are summed into one profile.",
    PbGroupCol = "Metadata column that defines the conditions being compared. Every condition needs at least two samples.",
    PbClusterCol = "Optional metadata column that splits the comparison by cell group; leave it empty to test all cells together.",
    PbFor = "Which cell group the sample-level test covers: All cell groups profiles every group separately, or pick one level to test only that group. Only shown when a cell group column is set; changing that column resets this to All cell groups.",
    PbMinCells = "Profiles with fewer cells than this are dropped and reported; raise it when a sample contributes very few cells.",
    PbCovariate = "Optional sample-level variable (batch, organ, sex) added to the DESeq2 model alongside the Condition column; it must be constant within each sample.",
    PbComparisonFilter = "Show one comparison at a time; the table is filtered in the browser and no analysis is re-run.",
    degs_markers_cluster_filter = "Show one cluster at a time; the table is filtered in the browser and no analysis is re-run.",
    conserved_cluster_filter = "Show one cluster at a time; the table is filtered in the browser and no analysis is re-run.",
    PbReference = "Condition the others are compared against, or all pairwise. A positive log2 fold change means higher expression in the case (first) group.",
    PbTest = "DESeq2 models counts with a negative-binomial GLM and needs raw counts; wilcox and t work on any layer but need roughly five samples per group before anything survives multiple-testing correction. With a covariate only DESeq2 is available, because the design ~ covariate + condition needs a GLM.",
    TopGenesClusterResolution = "Grouping used to define the cell groups.",
    TopGenesSelectedClusters = "Which groups to include in the analysis.",
    TopGenesAssay = "Assay whose counts are used.",
    TopGenesClusterLevel = "Compute one result per group instead of pooling all selected cells.",
    TopGenesTopPercent = "Keep genes whose UMI share in a cell is above this percentage.",
    TopGenesTopN = "Return the N genes with the highest accumulated UMI counts.",
    FeatureSummarySymbol = "One gene per line (or comma-separated).",
    FeatureSummaryClusterResolution = "Grouping used to summarize expression.",
    FeatureSummarySelectedClusters = "Which groups to include in the summary.",
    FeatureSummaryAssay = "Assay whose normalized expression is summarized.",
    FeatureSummaryClusterLevel = "Summarize per group instead of pooling all selected cells.",
    FeatureCorrelationClusterResolution = "Grouping used to select the cells.",
    FeatureCorrelationIdentsSelected = "Which groups to include.",
    FeatureCorrelationAssay = "Assay whose normalized expression is used.",
    correlationmethod = "Correlation coefficient: Pearson (linear) or Spearman (rank based).",
    correlationTopN = "Number of top gene pairs to return.",
    MostCorrelatedAGene = "Gene whose most correlated partners are returned.",
    CorrelationGeneList = "Gene list used to compute all pairwise correlations.",
    FeatureScatterFeature1 = "Feature on the x axis: a gene of the assay chosen in Step 1, or a numeric metadata column.",
    FeatureScatterFeature2 = "Feature on the y axis, with the same rules as feature 1.",
    FeatureScatterGroupBy = "Colour the cells by a discrete metadata column, or choose (none) for a single colour. Custom cluster colours are reused.",
    FeatureScatterPointSize = "Size of each cell dot; lower it when points overlap heavily.",
    FeatureScatterSmooth = "Add a loess curve through the points, to see whether the relation is linear.",
    FeatureScatterHWRatio = "Height of the plot relative to its width. The plot always fills the card, so this sets only how tall it is.",
    ModuleScoreFeatures = "Gene set to score; one gene per line or comma-separated.",
    ModuleScoreAssay = "Assay used to compute the score.",
    ModuleScoreMethod = "AddModuleScore (Seurat) or AUCell (ranking based).",
    ModuleScoreName = "Name of the metadata column that will store the score.",
    ModuleScoreAucMaxRank = "Share of top-ranked genes used for the AUC (AUCell default 5 percent).",
    TopGenesMethod = "Choose how genes are ranked; hover each option for details.",
    renameclustersClusterResolution = "Grouping whose levels are being renamed.",
    renameclustersDimensionReduction = "Embedding used for the preview plot.",
    renameclustersLabelSize = "Font size of the labels in the preview plot.",
    renameclustersNewClusterName = "Name of the new metadata column that stores the renamed groups.",
    reorderclustersClusterResolution = "Grouping whose level order is being changed.",
    reorderclustersDimensionReduction = "Embedding used for the preview plot.",
    reorderclustersLabelSize = "Font size of the labels in the preview plot.",
    ClusterColorPalette = "Apply a preset palette as a starting point; individual colors can be adjusted afterwards.",
    ClusterColorShowLabels = "Print cluster names in the preview.",
    ClusterColorLabelSize = "Font size of the labels in the preview.",
    ClusterColorsPreviewReduction = "Embedding used only for the preview plot; the colour assignment is unchanged.",
    ClusterColorImportFile = "CSV with two columns, cluster and color, to reuse a palette.",
    geneclustersGeneSymbol = "Gene or metadata column whose values are split into groups.",
    GeneclustersAssay = "Assay used to read the gene expression values.",
    geneclustersSlot = "Slot read from the assay.",
    geneclustersCutoffs = "Comma-separated cutoffs that split the expression range into groups.",
    geneclustersBins = "Number of histogram bins (default 50). More bins separate the sparse high-expression tail.",
    geneclustersYAxis = "Scale of the cell-count axis. Square root and pseudo-log compress the dominant zero / near-zero bin; the bin values, the tick labels and the cutoff classification are unchanged.",
    CombinedClusterResolution = "First cluster resolution to combine.",
    CombinedClusterResolutionSecond = "Second cluster resolution to combine.",
    CombinedClusterConnector = "Text placed between the two labels when they are joined.",
    FeaturesDataframeAssay = "Assay whose feature table is shown.",
    ObjectStrutureLevel = "How many levels of the object structure to print.",
    ExportPreviewGroup = "Metadata column used to group the preview table.",
    ExportKeepNA = "Keep cells whose value is NA in a filter column.",
    ExportFormat = "File format of the exported object: qs2 (faster, smaller) or rds.",
    ExportRdsCompress = "Compression used for the rds file.",
    ExportQsLevel = "Compression level for qs2; 0 is the fastest and largest.",
    ExportDropScaleData = "Remove the scale.data slot to shrink the file.",
    ExportDroplevels = "Drop unused factor levels from metadata columns.",
    ExportWriteProvenance = "Record the export settings in obj@misc.",
    ClusterCellsReduction = "Embedding used to build the neighbor graph (usually PCA).",
    ClusterCellsDims = "Dimensions of that embedding used for the graph.",
    ClusterCellsAssay = "Assay passed to FindNeighbors; it only names the graph.",
    ClusterCellsK = "Nearest neighbors per cell (Seurat default 20).",
    ClusterCellsPrune = "SNN edges weaker than this are dropped (Seurat default 1/15).",
    ClusterCellsNNMethod = "annoy ships with Seurat; rann needs the RANN package.",
    ClusterCellsMetric = "Distance metric used by annoy.",
    ClusterCellsTrees = "Number of annoy trees; more is slower and slightly more accurate.",
    ClusterCellsResolution = "Higher values give more, smaller clusters.",
    ClusterCellsAlgorithm = "1 Louvain, 2 Louvain refined, 3 SLM, 4 Leiden (needs leidenalg).",
    ClusterCellsSeed = "Random seed, so the same settings give the same clusters.",
    ClusterCellsShowLabel = "Print cluster names on the preview plot.",
    ClusterCellsName = "Metadata column that will store the new clusters; saved only on Save.",
    ClusterCellsPreviewReduction = "Embedding used only for the preview plot; the clustering itself is unchanged.",
    SpatialImage = "Tissue image or field of view (FOV) to draw. Objects can hold several images (e.g. full section vs zoomed crops, or 8 um bins vs cell polygons).",
    SpatialClusterResolution = "Metadata column that defines the groups used to colour the image.",
    SpatialFeatureGeneSymbol = "One gene per line (or comma-separated); each gene is drawn on the tissue image.",
    SpatialFeatureAssay = "Assay that supplies the expression values. It defaults to the assay the selected image belongs to; SpatialFeaturePlot and ImageFeaturePlot read the default assay, so the two are paired automatically.",
    SpatialFeatureSlot = "Layer read from the assay. Only layers that exist in the selected assay are listed (counts when the object has not been normalized yet).",
    SpatialPointSize = "Spot size multiplier (Seurat pt.size.factor): larger values draw bigger spots or bins.",
    SpatialCellSize = "Size of each cell centroid dot (Seurat size). Only used when centroids are drawn.",
    SpatialStroke = "Width of the spot border (Seurat stroke). 0 removes the border, which is the usual choice for Slide-seq beads and dense Visium HD bins.",
    SpatialPointOpacity = "Opacity of the spots or cells. For Visium-style feature plots the low-expression spots are drawn at this opacity while the highest-expression spots stay opaque.",
    SpatialCrop = "Restrict the plot to the region that contains spots or cells instead of showing the whole image.",
    SpatialShowLabel = "Print each group name at the median position of its spots or cells (SpatialDimPlot only).",
    SpatialLabelSize = "Font size of the group labels.",
    SpatialLabelRepel = "Push overlapping group labels apart with ggrepel.",
    SpatialImageOpacity = "Opacity of the underlying tissue image (Seurat image.alpha). 0 hides the image and makes rendering much faster.",
    SpatialImageScale = "Scale factor used to align coordinates with the stored tissue image. The default is picked to match the image stored in the object; a mismatch (e.g. lowres on a hires-loaded Visium HD object) shrinks the spots into a corner.",
    SpatialSegmentations = "Draw cell segmentation polygons instead of centroids (Visium HD cell-segmentation images only). Full-tissue segmentation plots can take ~30 s or more.",
    SpatialDarkBackground = "Draw a black plot background (Seurat default for ImageDimPlot).",
    SpatialAxes = "Keep the axes and the panel background on FOV plots.",
    SpatialCoordFixed = "Keep a fixed aspect ratio for FOV plots. Turn off for zoomed or cropped views if the panel looks squeezed.",
    SpatialFlipXY = "Seurat v6 flip_xy: Default keeps x horizontal and y increasing downward; TRUE swaps the axes (restores the pre-v6 layout).",
    SpatialBoundary = "Boundary layer(s) to draw for this FOV (centroids and/or segmentation boundaries). Default uses the image's DefaultBoundary; pick several to compare or overlay them.",
    SpatialOverlap = "When several boundary layers are selected: ticked draws them stacked in one plot (first layer lowest), unticked draws one panel per boundary. Blend feature plots always overlap.",
    SpatialBlend = "Blend two features into a co-expression plot. Requires exactly two genes and is only available for FOV images in Feature mode. Seurat draws Feature 1, Feature 2 and their blend plus a colour key.",
    SpatialBlendThreshold = "Colour cutoff from weak signal to strong signal (0-1) for the blended features.",
    SpatialBlendNegativeColor = "Colour of cells negative for both blended features.",
    SpatialBlendFeature1Color = "Colour of cells expressing the first blended feature.",
    SpatialBlendFeature2Color = "Colour of cells expressing the second blended feature.",
    SpatialMolecules = "Molecule genes to overlay on the FOV image (one per line or comma-separated). Only genes present in the image's molecule layer are used; names are matched case-insensitively.",
    SpatialNmol = "Maximum number of molecules drawn per gene. When a gene has more molecules, Seurat randomly subsamples them on every render (no fixed seed).",
    SpatialMolsSize = "Point size of the molecule overlay.",
    SpatialMolsAlpha = "Opacity of the molecule overlay.",
    SpatialHideCellColors = "Do not colour cells by group (group.by = NA); useful to show molecules alone. The cell outlines/points stay as a light background.",
    SpatialCustomMolsCols = "Pick one colour per molecule gene instead of the automatic Set1 palette (up to 8 genes).",
    SpatialCellFilterColumn = "Show only cells whose value in this metadata column is in the selected groups. Choose All cells to draw the full image.",
    SpatialHighlightedClusters = "Clusters to highlight in Cluster mode. Selected groups keep their cluster colours and all other cells / spots are drawn in light grey; leave empty to colour every cluster normally.",
    SpatialCellFilterGroups = "Groups of that column to keep. Leave empty to show all cells. Expression colour scales in Feature mode are recalculated on the kept cells; molecule overlays ignore this filter.",
    SpatialBorderColor = "Color of the segmentation outlines (used when a polygon boundary is drawn).",
    SpatialBorderWidth = "Width of the segmentation outlines in mm (Seurat border.size).",
    SpatialMinCutoff = "Hide spots below this expression percentile.",
    SpatialMaxCutoff = "Hide spots above this expression percentile.",
    SpatialFeatureLowColor = "Color for cells with the lowest expression (FOV feature plots).",
    SpatialFeatureHighColor = "Color for cells with the highest expression (FOV feature plots).",
    SpatialShowLegend = "Show the color legend next to the plot (blend mode always draws its colour key).",
    SpatialPlotMode = "Let SeuratExplorer size the plotting area to the window. Turn off to set the width and height yourself.",
    SpatialPlotHWRatio = "Height of the plot relative to its width when the plotting area is sized automatically."
  )
  # The Spatial page is split into Cluster and Feature pages: duplicate the
  # shared Spatial hints under both page prefixes and rename the page-specific
  # ones (SpatialCluster* / SpatialFeature*).
  page_specific_old <- c(
    "SpatialClusterResolution",
    "SpatialShowLabel", "SpatialLabelSize", "SpatialLabelRepel",
    "SpatialHighlightedClusters",
    "SpatialMolecules", "SpatialNmol", "SpatialMolsSize", "SpatialMolsAlpha",
    "SpatialHideCellColors", "SpatialCustomMolsCols",
    "SpatialFeatureGeneSymbol", "SpatialFeatureAssay", "SpatialFeatureSlot",
    "SpatialFeatureLowColor", "SpatialFeatureHighColor",
    "SpatialMinCutoff", "SpatialMaxCutoff",
    "SpatialBlend", "SpatialBlendThreshold", "SpatialBlendNegativeColor",
    "SpatialBlendFeature1Color", "SpatialBlendFeature2Color"
  )
  shared_old <- setdiff(grep("^Spatial", names(hints), value = TRUE), page_specific_old)
  for (old in shared_old) {
    suffix <- sub("^Spatial", "", old)
    hints[[paste0("SpatialCluster", suffix)]] <- hints[[old]]
    hints[[paste0("SpatialFeature", suffix)]] <- hints[[old]]
    hints[[paste0("SpatialLinked", suffix)]] <- hints[[old]]
  }
  hints[["SpatialLinkedReduction"]] <- "Dimensionality reduction used for the scatter panel (e.g. UMAP, t-SNE or PCA)."
  hints[["SpatialLinkedDim1"]] <- "First dimension of the reduction plotted on the x-axis. Only shown for reductions with more than two dimensions (e.g. PCA); 2-D embeddings such as UMAP or t-SNE always plot Dim 1 vs Dim 2."
  hints[["SpatialLinkedDim2"]] <- "Second dimension of the reduction plotted on the y-axis. Only shown for reductions with more than two dimensions (e.g. PCA); 2-D embeddings such as UMAP or t-SNE always plot Dim 1 vs Dim 2."
  hints[["SpatialLinkedGroup"]] <- "Metadata column used to colour both panels; 'Current identities' uses Idents(object)."
  hints[["SpatialLinkedDimPointSize"]] <- "Point size in the dimensionality-reduction panel."
  hints[["SpatialLinkedSpatialSize"]] <- "Point size in the spatial panel (ggplot point size)."
  hints[["SpatialLinkedUnselectedAlpha"]] <- "Opacity of points that are not selected; selected points are drawn at full opacity."
  hints[["SpatialLinkedGreyUnselected"]] <- "Draw unselected cells in grey instead of their group colour; selected cells keep their group colour."
  hints[["SpatialLinkedShowLegend"]] <- "Show the group colour legend next to the UMAP panel."
  hints[["SpatialLinkedCrop"]] <- "Crop the tissue panel to the extent of the spots; turn off to show the full tissue image."
  hints[["SpatialLinkedAxes"]] <- "Show x/y axes on the FOV spatial panel."
  hints[["SpatialLinkedDarkBackground"]] <- "Use a dark panel background for the FOV spatial panel."
  hints[["SpatialLinkedFlipXY"]] <- "Swap the x and y axes of the spatial panel, which rotates the tissue 90 degrees: Default follows the image orientation (x horizontal and y increasing downward unless the FOV stores a vertical x orientation); TRUE swaps x and y; FALSE never swaps."
  hints[["SpatialLinkedLayout"]] <- "Side by side draws the UMAP and spatial panels in one row; Stacked draws them in two full-width rows with taller panels so each subplot is larger."
  hints[["SpatialLinkedShowLabel"]] <- "Print each group name at the median position of its cells in the UMAP panel."
  hints[["SpatialLinkedLabelSize"]] <- "Font size of the group labels in the UMAP panel."
  hints[["CropImage"]] <- "Tissue image or FOV whose coordinates define the region to keep."
  hints[["CropXmin"]] <- "Left edge of the region, in the x axis units of the plot. Drag a rectangle on the plot or type the number in."
  hints[["CropXmax"]] <- "Right edge of the region, in the x axis units of the plot."
  hints[["CropYmin"]] <- "Bottom edge of the region, in the y axis units of the plot."
  hints[["CropYmax"]] <- "Top edge of the region, in the y axis units of the plot."
  hints[["CropZoom"]] <- "Zoom the preview plot to the selected region. Only changes the display, not the data."
  hints[["CropApply"]] <- "Keep only the cells inside the region and share the cropped object with every page."
  hints[["CropReset"]] <- "Restore the object as it was loaded, undoing every crop made in this session."
  hints[["SpatialClusterShowLabel"]] <- hints[["SpatialShowLabel"]]
  hints[["SpatialClusterLabelSize"]] <- hints[["SpatialLabelSize"]]
  hints[["SpatialClusterLabelRepel"]] <- hints[["SpatialLabelRepel"]]
  hints[["SpatialClusterHighlightedClusters"]] <- hints[["SpatialHighlightedClusters"]]
  hints[["SpatialClusterMolecules"]] <- hints[["SpatialMolecules"]]
  hints[["SpatialClusterNmol"]] <- hints[["SpatialNmol"]]
  hints[["SpatialClusterMolsSize"]] <- hints[["SpatialMolsSize"]]
  hints[["SpatialClusterMolsAlpha"]] <- hints[["SpatialMolsAlpha"]]
  hints[["SpatialClusterHideCellColors"]] <- hints[["SpatialHideCellColors"]]
  hints[["SpatialClusterCustomMolsCols"]] <- hints[["SpatialCustomMolsCols"]]
  hints[["SpatialFeatureMinCutoff"]] <- hints[["SpatialMinCutoff"]]
  hints[["SpatialFeatureMaxCutoff"]] <- hints[["SpatialMaxCutoff"]]
  hints[["SpatialFeatureBlend"]] <- hints[["SpatialBlend"]]
  hints[["SpatialFeatureBlendThreshold"]] <- hints[["SpatialBlendThreshold"]]
  hints[["SpatialFeatureBlendNegativeColor"]] <- hints[["SpatialBlendNegativeColor"]]
  hints[["SpatialFeatureBlendFeature1Color"]] <- hints[["SpatialBlendFeature1Color"]]
  hints[["SpatialFeatureBlendFeature2Color"]] <- hints[["SpatialBlendFeature2Color"]]
  hints[["SpatialVFImage"]] <- "Image whose cell coordinates are used for the spatial statistic. FOV images always use centroids (one coordinate per cell)."
  hints[["SpatialVFAssay"]] <- "Assay that supplies expression values. Start with the assay paired with the image; a normalized assay such as SCT can also be used if it contains the image cells."
  hints[["SpatialVFLayer"]] <- "Expression layer tested. scale.data and data are normalized layers; counts is unnormalized and is mainly useful when no other layer exists."
  hints[["SpatialVFFeatureSource"]] <- "Which features to test: the assay's VariableFeatures, names you enter, or every feature in the layer (limited to 2,000)."
  hints[["SpatialVFTopN"]] <- "Number of top VariableFeatures to test (the first N of the assay's VariableFeatures that exist in the selected layer). Runtime grows linearly with the number of features."
  hints[["SpatialVFCustomFeatures"]] <- "Feature names separated by commas, spaces or semicolons. Only features present in the selected layer are tested."
  hints[["SpatialVFMethod"]] <- "Moran's I (spatial autocorrelation, ranked by p-value then |I|) or mark variogram (ranked by r.metric ascending). Methods whose optional packages are missing are not offered."
  hints[["SpatialVFRMetric"]] <- "Distance (in image coordinate units) at which the mark variogram is read. The result is reported as r.metric.<value>; lower values indicate stronger spatial patterning."
  hints[["SpatialVFTopFlag"]] <- "Mark the top N ranked features as spatially variable (the *.spatially.variable column). All features still appear in the table with their rank."
  hints[["SpatialVFBin"]] <- "Average expression and coordinates over an x by y spatial grid before scoring. Recommended for images with more than 12,000 cells; needed for Visium HD and full-size Xenium images."
  hints[["SpatialVFXcuts"]] <- "Number of grid bins along the x axis when binning (2-200)."
  hints[["SpatialVFYcuts"]] <- "Number of grid bins along the y axis when binning (2-200)."
  hints
}

# Render the hint vector as a single-quoted JavaScript object literal.
param_hints_js <- function(hints) {
  esc <- function(x) gsub("'", "\\\\'", x)
  paste0("{", paste0("'", names(hints), "':'", esc(unname(hints)), "'", collapse = ","), "}")
}

# Tooltips for individual options of a widget that renders its choices as
# buttons or tabs. Keyed by the container element id, then by the exact visible
# option text.
param_option_hints <- function() {
  list(
    DimPlotStyle = c(
      "Standard axes" = "The default Seurat axes: axis lines with ticks and the UMAP_1 / UMAP_2 axis titles.",
      "Minimal arrow axes" = "A theme_void panel with two arrows (and their axis names) drawn in the bottom-left corner in data coordinates; split panels are laid out in a single row and the automatic group title is hidden."
    ),
    FeaturePlotStyle = c(
      "Standard axes" = "The default Seurat axes: axis lines with ticks and the UMAP_1 / UMAP_2 axis titles.",
      "Minimal arrow axes" = "A theme_void panel with two arrows (and their axis names) in the bottom-left corner; gene and split-level titles stay, a single split gene is laid out in one row, and every gene shows one merged colorbar across its split panels."
    ),
    TopGenesMethod = c(
      "By cell" = "For every cell, keep the genes above the UMI share cutoff, then summarise them per group. Answers what each cell is made of.",
      "By accumulated UMI counts" = "For every group, rank genes by their total UMI counts and return the top N. Answers which genes dominate each group."
    ),
    "degstabbox-container" = c(
      "Cluster Markers" = "Compare every group against all other cells and report the marker genes of each group.",
      "Conserved Markers" = "Test every cluster on its own in every condition and keep only the genes that pass the thresholds in all of them.",
      "Two-group DEGs" = "Compare two groups you define. Cells can be filtered before the comparison.",
      "Custom Parameters" = "Assay, statistical test, log fold change and expression thresholds used by every analysis on this page.",
      "Sample-level (pseudobulk)" = "Sum the cells of each sample into one profile and test at the sample level, so cells from one donor are not treated as independent replicates.",
      "Spatially Variable Features" = "Rank genes by spatial patterning on the tissue image (Seurat FindSpatiallyVariableFeatures). Does not use cluster groups."
    ),
    "DegsResultTabs" = c(
      "Cluster Markers" = "Marker genes of every cluster, from the first analysis tab.",
      "Conserved Markers" = "The conserved marker test from the second analysis tab; every cluster is tested separately in each condition.",
      "Two-group DEGs" = "The single comparison you set up in the third analysis tab.",
      "Sample-level (pseudobulk)" = "The sample-level test from the fourth analysis tab; every comparison keeps its own rows.",
      "Spatially Variable Features" = "Ranked spatially variable features from the spatial analysis tab."
    ),
    "featurecorrelationtabbox-container" = c(
      "Top correlated pairs" = "Return the top N correlated gene pairs; set N on the right.",
      "Correlated with one gene" = "Find the genes most correlated with the gene you enter.",
      "All pairs in a gene list" = "Compute the correlation for every pair in a gene list you provide."
    )
  )
}

# Render the option-hint list as a nested JavaScript object literal.
param_option_hints_js <- function(option_hints) {
  esc <- function(x) gsub("'", "\\\\'", x)
  parts <- vapply(names(option_hints), function(id) {
    m <- option_hints[[id]]
    paste0("'", id, "':{",
           paste0("'", names(m), "':'", esc(unname(m)), "'", collapse = ","),
           "}")
  }, character(1))
  paste0("{", paste0(parts, collapse = ","), "}")
}

# ---- Spatial Plot UI helpers for the Cluster and Feature pages ----
# The pages use the same control layout with page-prefixed IDs
# (SpatialCluster* / SpatialFeature*), but each page keeps its own values and
# state independently.

spatial_ui_points <- function(prefix) {
  id <- function(s) paste0(prefix, s)
  param_subgroup(
    "Points",
    conditionalPanel(
      condition = paste0("output.", prefix, "ImageKind == 'fov'"),
      sliderInput(id("CellSize"), label = "Cell size:", min = 0.05, max = 5, value = 0.5, step = 0.05)
    ),
    conditionalPanel(
      condition = paste0("output.", prefix, "ImageKind != 'fov'"),
      sliderInput(id("PointSize"), label = "Spot size (pt.size.factor):", min = 0.05, max = 30, value = 1.6, step = 0.05),
      sliderInput(id("Stroke"), label = "Spot border width (0 = none):", min = 0, max = 2, value = 0, step = 0.05)
    ),
    sliderInput(id("PointOpacity"), label = "Point opacity:", min = 0.05, max = 1, value = 1, step = 0.05),
    checkboxInput(id("Crop"), label = "Crop to spots / cells", TRUE)
  )
}

spatial_ui_tissue <- function(prefix) {
  id <- function(s) paste0(prefix, s)
  param_subgroup(
    "Tissue image & boundaries",
    conditionalPanel(
      condition = paste0("output.", prefix, "ImageKind != 'fov'"),
      sliderInput(id("ImageOpacity"), label = "Tissue image opacity:", min = 0, max = 1, value = 1, step = 0.05),
      withSpinner(uiOutput(id("ImageScale.UI")), proxy.height = "10px"),
      conditionalPanel(
        condition = paste0("output.", prefix, "HasSegmentations == true"),
        checkboxInput(id("Segmentations"), label = "Draw cell segmentations (polygons)", FALSE)
      )
    ),
    conditionalPanel(
      condition = paste0("output.", prefix, "ImageKind == 'fov'"),
      checkboxInput(id("DarkBackground"), label = "Dark background", TRUE),
      checkboxInput(id("Axes"), label = "Show axes", FALSE),
      checkboxInput(id("CoordFixed"), label = "Fixed aspect ratio", TRUE),
      selectInput(id("FlipXY"), "Flip axes (flip_xy):",
                  choices = c("Default" = "default", "TRUE (swap x/y)" = "true", "FALSE" = "false"),
                  selected = "default"),
      withSpinner(uiOutput(id("Boundary.UI")), proxy.height = "10px"),
      checkboxInput(id("Overlap"), label = "Overlay multiple boundaries into one plot (overlap)", TRUE),
      colourpicker::colourInput(id("BorderColor"), "Boundary border color:", "#FFFFFF", showColour = "both", palette = "square", width = "100%"),
      sliderInput(id("BorderWidth"), label = "Boundary border width:", min = 0, max = 2, value = 0.3, step = 0.05)
    )
  )
}

spatial_ui_cells_shown <- function(prefix) {
  id <- function(s) paste0(prefix, s)
  conditionalPanel(
    condition = paste0("output.", prefix, "ImageKind == 'fov'"),
    param_subgroup(
      "Cells shown (FOV only)",
      withSpinner(uiOutput(id("CellFilterColumn.UI")), proxy.height = "10px"),
      conditionalPanel(
        condition = paste0("input.", id("CellFilterColumn"), " != null && input.", id("CellFilterColumn"), " != '__all__'"),
        withSpinner(uiOutput(id("CellFilterGroups.UI")), proxy.height = "10px")
      ),
      p("Leave the groups empty to show all cells. Feature colours are scaled on the kept cells only; molecule overlays ignore this filter.",
        style = "font-size: 11px; color: #5C636A; margin: 4px 0 0 0;")
    )
  )
}

spatial_ui_legend <- function(prefix, blend_aware = FALSE) {
  id <- function(s) paste0(prefix, s)
  if (isTRUE(blend_aware)) {
    param_subgroup(
      "Legend",
      conditionalPanel(
        condition = paste0("!(output.", prefix, "ImageKind == 'fov' && input.", id("Blend"), " == true)"),
        checkboxInput(id("ShowLegend"), label = "Show legend", TRUE)
      ),
      conditionalPanel(
        condition = paste0("output.", prefix, "ImageKind == 'fov' && input.", id("Blend"), " == true"),
        p("The blend colour key panel is always drawn by Seurat and cannot be hidden.",
          style = "font-size: 11px; color: #5C636A; margin: 4px 0 0 0;")
      )
    )
  } else {
    param_subgroup("Legend", checkboxInput(id("ShowLegend"), label = "Show legend", TRUE))
  }
}

spatial_ui_canvas <- function(prefix) {
  id <- function(s) paste0(prefix, s)
  param_subgroup(
    "Canvas",
    checkboxInput(id("PlotMode"), label = "Automatically adjust plotting area", TRUE),
    conditionalPanel(
      condition = paste0("input.", id("PlotMode"), " == true"),
      sliderInput(id("PlotHWRatio"), label = "Adjust Height/Width Ratio", min = 0.1, max = 4, value = 0.9)
    ),
    conditionalPanel(
      condition = paste0("input.", id("PlotMode"), " != true"),
      div(class = "se-tip-box",
          p("Tip: drag the right or bottom edge to resize the plot.", class = "se-note-text"))
    )
  )
}

spatial_tab_item <- function(tab_name, prefix, title, plot_id, download_id,
                             data_ui, options_ui, subtitle_data, subtitle_options) {
  tabItem(
    tabName = tab_name,
    div(
      class = "se-page-hint",
      icon("circle-info"),
      tags$span("The plot updates automatically as you change the settings. Hover over a parameter label to see what it does. Objects that store a high-resolution tissue image can take 10-35 s per render; set 'Tissue image opacity' to 0 for fast rendering.")
    ),
    div(class = "row se-tight-row",
        box(title = title,
            uiOutput(paste0(plot_id, "_resizable_ui")),
            div(style = "display:inline-block; float:right",
                downloadButton(download_id, label = "Download PDF", class = "btn-default btn-action")),
            width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
        box(title = div(
              icon("sliders-h"),
              strong(" Plot Settings"),
              style = "display: flex; align-items: center; gap: 8px; color: white;"
            ),
            solidHeader = TRUE, status = "primary", width = 3,
            conditionalPanel(
              condition = "output.spatial_has_images == true",
              param_group_collapse(
                id = paste0(tab_name, "_data"), title = "Data Selection",
                icon_name = "database", color = "#3b82f6",
                subtitle = subtitle_data,
                withSpinner(uiOutput(paste0(prefix, "Image.UI")), proxy.height = "10px"),
                uiOutput(paste0(prefix, "InfoNote.UI")),
                data_ui,
                spatial_ui_cells_shown(prefix)
              ),
              param_group_collapse(
                id = paste0(tab_name, "_options"), title = "Plot Options",
                icon_name = "sliders-h", color = "#f59e0b",
                collapse_all = TRUE,
                subtitle = subtitle_options,
                options_ui
              )
            ),
            conditionalPanel(
              condition = "output.spatial_has_images == false",
              p("No spatial images found in this object. Load a Visium, Visium HD, Xenium or Slide-seq object to use this page.",
                style = "font-size: 12px; color: #5C636A; margin: 0;")
            )
        )
    )
  )
}

spatial_linked_ui <- function() {
  tabItem(
    tabName = "spatial_linked",
    div(
      class = "se-page-hint",
      icon("circle-info"),
      tags$span("Brush a region in the UMAP or tissue panel to highlight the selected cells in both panels; click a point to highlight all cells of its group. Hover a point to see the cell id and group. Use Reset to clear the selection.")
    ),
    div(class = "row se-tight-row",
        box(title = "Linked Spatial Plot",
            uiOutput("SpatialLinkedContent.UI"),
            width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
        box(title = div(
              icon("sliders-h"),
              strong(" Plot Settings"),
              style = "display: flex; align-items: center; gap: 8px; color: white;"
            ),
            solidHeader = TRUE, status = "primary", width = 3,
            conditionalPanel(
              condition = "output.spatial_linked_ready == true",
              param_group_collapse(
                id = "spatial_linked_data", title = "Data Selection",
                icon_name = "database", color = "#3b82f6",
                subtitle = "Choose the reduction, dimensions, image and grouping to link.",
                withSpinner(uiOutput("SpatialLinkedReduction.UI"), proxy.height = "10px"),
                withSpinner(uiOutput("SpatialLinkedDims.UI"), proxy.height = "10px"),
                withSpinner(uiOutput("SpatialLinkedImage.UI"), proxy.height = "10px"),
                uiOutput("SpatialLinkedInfoNote.UI"),
                conditionalPanel(
                  condition = "output.SpatialLinkedImageKind != 'fov'",
                  withSpinner(uiOutput("SpatialLinkedImageScale.UI"), proxy.height = "10px")
                ),
                withSpinner(uiOutput("SpatialLinkedGroup.UI"), proxy.height = "10px")
              ),
              param_group_collapse(
                id = "spatial_linked_options", title = "Plot Options",
                icon_name = "sliders-h", color = "#f59e0b",
                collapse_all = TRUE,
                subtitle = "Point size, opacity, layout, labels, panel appearance, highlighting, and legend.",
                param_subgroup(
                  "Points",
                  sliderInput("SpatialLinkedDimPointSize", "UMAP point size:", min = 0.1, max = 5, value = 1, step = 0.1),
                  withSpinner(uiOutput("SpatialLinkedSpatialSize.UI"), proxy.height = "10px"),
                  sliderInput("SpatialLinkedUnselectedAlpha", "Opacity of unselected points:", min = 0, max = 1, value = 0.1, step = 0.05),
                  checkboxInput("SpatialLinkedGreyUnselected", "Draw unselected cells in grey", FALSE),
                  checkboxInput("SpatialLinkedShowLegend", "Show group legend", TRUE)
                ),
                param_subgroup(
                  "Layout",
                  selectInput("SpatialLinkedLayout", "Panel layout:",
                              choices = c("Side by side (one row)" = "side_by_side",
                                          "Stacked (two rows)" = "stacked"),
                              selected = "side_by_side")
                ),
                param_subgroup(
                  "UMAP labels",
                  checkboxInput("SpatialLinkedShowLabel", "Show cluster labels", FALSE),
                  conditionalPanel(
                    condition = "input.SpatialLinkedShowLabel == true",
                    sliderInput("SpatialLinkedLabelSize", "Label size:", min = 1, max = 12, value = 4, step = 0.5)
                  )
                ),
                conditionalPanel(
                  condition = "output.SpatialLinkedImageKind != 'fov'",
                  param_subgroup(
                    "Tissue image",
                    checkboxInput("SpatialLinkedCrop", "Crop spatial panel to spots", TRUE)
                  )
                ),
                conditionalPanel(
                  condition = "output.SpatialLinkedImageKind == 'fov'",
                  param_subgroup(
                    "FOV appearance",
                    checkboxInput("SpatialLinkedAxes", "Show axes", FALSE),
                    checkboxInput("SpatialLinkedDarkBackground", "Dark background", FALSE),
                    selectInput("SpatialLinkedFlipXY", "Flip axes (flip_xy):",
                                choices = c("Default" = "default", "TRUE (swap x/y)" = "true", "FALSE" = "false"),
                                selected = "default")
                  )
                )
              )
            ),
            conditionalPanel(
              condition = "output.spatial_linked_ready == false",
              p("This page needs a Seurat object with both a spatial image and a dimensionality reduction (e.g. UMAP, t-SNE or PCA).",
                style = "font-size: 12px; color: #5C636A; margin: 0;")
            )
        )
    )
  )
}

# Crop Spatial Region page: subsets the loaded spatial object to the cells inside a
# rectangle drawn on the tissue plot (or typed in as x / y bounds). The cropped
# object is written back to data$obj, so every other page works on it.
crop_region_ui <- function() {
  tabItem(
    tabName = "cropregion",
    div(
      class = "se-page-hint",
      icon("circle-info"),
      tags$span("Drag a rectangle on the plot to choose the region to keep, then apply the crop. The cropped object is shared by every page; use 'Restore loaded object' on this page to undo the crop as long as no new dataset is loaded.")
    ),
    div(
      class = "row se-tight-row",
      box(
        title = "Crop Spatial Region",
        width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE,
        conditionalPanel(
          condition = "output.spatial_has_images == true",
          plotOutput(
            "CropRegionPlot", height = "620px",
            brush = brushOpts(id = "CropRegionBrush", resetOnNew = FALSE, clip = TRUE)
          ),
          p("Drag a rectangle on the plot to select the region. The x / y bounds on the right follow the brush and can also be typed in; tick 'Zoom plot to region' there to magnify the selection.",
            style = "font-size: 12px; color: #5C636A; margin: 8px 0 0 0;")
        ),
        conditionalPanel(
          condition = "output.spatial_has_images == false",
          p("No spatial images found in this object. Load a Visium, Visium HD, Xenium or Slide-seq object to use this page.",
            style = "font-size: 12px; color: #5C636A; margin: 0;")
        )
      ),
      box(
        title = div(
          icon("sliders-h"),
          strong(" Crop Settings"),
          style = "display: flex; align-items: center; gap: 8px; color: white;"
        ),
        solidHeader = TRUE, status = "primary", width = 3,
        conditionalPanel(
          condition = "output.spatial_has_images == true",
          param_group_collapse(
            id = "cropregion_data", title = "Data Selection",
            icon_name = "database", color = "#3b82f6",
            subtitle = paste("Choose the image / FOV and the region of the plot to keep.",
                              "Reset selection clears the rectangle only; use Restore loaded object to undo a crop."),
            withSpinner(uiOutput("CropImage.UI"), proxy.height = "10px"),
            uiOutput("CropInfoNote.UI"),
            uiOutput("CropBounds.UI"),
            checkboxInput("CropZoom", "Zoom plot to region", FALSE),
            tags$div(
              title = paste("Put the x / y bounds back to the full extent of the plotted cells",
                            "and clear the rectangle. This only resets the selection on this page;",
                            "a crop already applied to the object stays - use Restore loaded object to undo it."),
              actionButton("CropRegionReset", "Reset selection",
                           class = "btn-default btn-action btn-block")
            )
          ),
          param_group_collapse(
            id = "cropregion_crop", title = "Crop",
            icon_name = "crop", color = "#f59e0b",
            subtitle = "Apply the region to the object, or restore the object as it was loaded.",
            uiOutput("CropSummary.UI"),
            uiOutput("CropState.UI"),
            actionButton("CropApply", "Crop object to region", class = "btn-warning btn-action btn-block"),
            actionButton("CropReset", "Restore loaded object", class = "btn-default btn-action btn-block")
          )
        ),
        conditionalPanel(
          condition = "output.spatial_has_images == false",
          p("Cropping needs a spatial image in the loaded object.",
            style = "font-size: 12px; color: #5C636A; margin: 0;")
        )
      )
    ),
    # Live preview for the Crop Spatial Region brush. Shiny's own brush box is
    # hidden by CSS (it jumps: after a re-render Shiny re-places it from the
    # data coordinates and the placement is off on this coord_fixed() plot).
    # This draws a fixed-position rectangle that simply follows the mouse while
    # a new brush is being dragged; Shiny's brush input keeps working normally
    # and the committed selection is drawn by the server as the red dashed
    # rectangle. The div is created once and reused (class se-crop-preview).
    tags$script(HTML("
      (function() {
        function plotEl() { return document.getElementById('CropRegionPlot'); }
        var box = null, brushOn = false, startX = 0, startY = 0;
        var clip = null, lastDiv = null;

        function boxEl() {
          if (box) return box;
          box = document.createElement('div');
          box.className = 'se-crop-preview';
          document.body.appendChild(box);
          return box;
        }
        function draw(x, y) {
          var b = boxEl();
          var x1 = Math.max(clip.left, Math.min(clip.right, x));
          var y1 = Math.max(clip.top, Math.min(clip.bottom, y));
          b.style.left = Math.min(startX, x1) + 'px';
          b.style.top = Math.min(startY, y1) + 'px';
          b.style.width = Math.abs(x1 - startX) + 'px';
          b.style.height = Math.abs(y1 - startY) + 'px';
          b.style.display = 'block';
        }
        function hide() { if (box) box.style.display = 'none'; }

        $(document).on('mousedown', function(e) {
          if (e.which !== 1) return;
          var el = plotEl();
          if (!el || !el.contains(e.target)) return;
          var img = el.querySelector('img');
          if (!img) return;
          // Shiny's brush creates a fresh div when a new brush starts; if the
          // same div is still there the mousedown resizes / moves the old box.
          var cur = document.getElementById('CropRegionPlot_brush');
          brushOn = !!cur && cur !== lastDiv;
          lastDiv = cur;
          if (!brushOn) return;
          startX = e.clientX;
          startY = e.clientY;
          clip = img.getBoundingClientRect();
          $(document).on('mousemove.croppreview', function(ev) {
            if (brushOn) draw(ev.clientX, ev.clientY);
          });
          $(document).on('mouseup.croppreview', function() {
            brushOn = false;
            hide();
            $(document).off('mousemove.croppreview mouseup.croppreview');
          });
        });
      })();
    "))
  )
}

#' generate the body UI for each menu item specified in `explorer_sidebar_ui`
#' @param tab_list a tag list for the body UI of shiny dashboard
#' @import shinydashboard
#' @import shiny shinyWidgets shinyBS knitr
#' @importFrom shinydashboard tabItem
#' @importFrom shinycssloaders withSpinner
#' @importFrom shinyBS bsCollapse bsCollapsePanel
#' @export
#' @return a filled tag list for body UI
#' @examples
#' tab_list <- list()
#' tab_list <- explorer_body_ui(tab_list = tab_list)
#'
explorer_body_ui <- function(tab_list){
  tab_list[["dimplot"]] = tabItem(tabName = "dimplot",
                                  div(
                                    class = "se-page-hint",
                                    icon("circle-info"),
                                    tags$span("The plot updates automatically as you change the settings. Hover over a parameter label to see what it does.")
                                  ),
                                  div(class = "row se-tight-row",
                                    box(title = "Dimensional Reduction Plot",
                                        div(id = "dimplot_plot_container",
                                            uiOutput("dimplot_resizable_ui")),
                                        # show the button on right end, refer to: https://stackoverflow.com/questions/28749693/shiny-r-aligning-buttons
                                        div(style = "display:inline-block; float:right",downloadButton("downloaddimplot", label = "Download PDF", class = "btn-default btn-action")),
                                        width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
                                    box(title = div(
                                          icon("sliders-h"),
                                          strong(" Plot Settings"),
                                          style = "display: flex; align-items: center; gap: 8px; color: white;"
                                        ),
                                        solidHeader = TRUE, status = "primary", width = 3,
                                        # Data Selection Group
                                        param_group_collapse(
                                          id = "dimplot_data", title = "Data Selection",
                                          icon_name = "database", color = "#3b82f6",
                                          subtitle = "Choose the embedding, the grouping, and the column used to split the plot.",
                                          withSpinner(uiOutput("DimDimensionReduction.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("DimClusterResolution.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("DimSplit.UI"), proxy.height = "10px")
                                        ),
                                        # Plot Options
                                        param_group_collapse(
                                          id = "dimplot_options", title = "Plot Options",
                                          icon_name = "sliders-h", color = "#f59e0b",
                                          collapse_all = TRUE,
                                          subtitle = "Plot style, axes, points, labels, highlight, panels, legend, and the plotting area.",
                                          selectInput("DimPlotStyle", "Plot style:",
                                                      choices = c("Standard axes" = "standard",
                                                                  "Minimal arrow axes" = "arrows"),
                                                      selected = "standard"),
                                          conditionalPanel(
                                            condition = "input.DimPlotStyle == 'arrows'",
                                            param_subgroup(
                                              "Arrow axes",
                                              sliderInput("DimArrowLength", "Arrow length (% of axis range):",
                                                          min = 10, max = 60, value = 38.2, step = 0.5),
                                              sliderInput("DimArrowLineWidth", "Arrow line width:",
                                                          min = 0.1, max = 2, value = 0.6, step = 0.1),
                                              sliderInput("DimArrowHeadSize", "Arrow head length (cm):",
                                                          min = 0.1, max = 0.8, value = 0.3, step = 0.05),
                                              checkboxInput("DimArrowShowAxisLabels", label = "Show axis labels", TRUE),
                                              conditionalPanel(
                                                condition = "input.DimArrowShowAxisLabels == true",
                                                sliderInput("DimArrowAxisTextSize", "Axis label size:",
                                                            min = 2, max = 10, value = 4, step = 0.5)
                                              ),
                                              conditionalPanel(
                                                condition = "input.DimSplit != null && input.DimSplit != 'None'",
                                                checkboxInput("DimArrowAllPanels", label = "Draw arrows on every panel", FALSE)
                                              )
                                            )
                                          ),
                                          param_subgroup(
                                            "Points & labels",
                                            sliderInput("DimPointSize", label = "Point size:", min = 0.001, max = 2, value = 0.8),
                                            sliderInput("DimPointOpacity", label = "Point opacity:", min = 0.1, max = 1, value = 1, step = 0.05),
                                            checkboxInput("DimShowLabel", label = "Show cluster label", TRUE),
                                            conditionalPanel(
                                              condition = "input.DimShowLabel == true",
                                              sliderInput("DimLabelSize", label = "Label size:", min = 0, max = 20, value = 7),
                                              checkboxInput("DimLabelBox", label = "Boxed labels", FALSE),
                                              checkboxInput("DimLabelRepel", label = "Repel labels", FALSE)
                                            )
                                          ),
                                          param_subgroup(
                                            "Highlight",
                                            withSpinner(uiOutput("DimHighlightedClusters.UI"), proxy.height = "10px"),
                                            uiOutput("DimManyClustersHint.UI")
                                          ),
                                          conditionalPanel(
                                            condition = "input.DimSplit != null && input.DimSplit != 'None'",
                                            param_subgroup(
                                              "Panels",
                                              sliderInput("DimStripTextSize", "Panel title size:",
                                                          min = 8, max = 24, value = 14, step = 1)
                                            )
                                          ),
                                          param_subgroup(
                                            "Legend",
                                            checkboxInput("DimShowLegend", label = "Show legend", TRUE),
                                            conditionalPanel(
                                              condition = "input.DimShowLegend == true",
                                              selectInput("DimLegendPos", "Legend position:",
                                                          choices = c("Right" = "right", "Top" = "top", "Bottom" = "bottom"),
                                                          selected = "right")
                                            ),
                                            p("Colors can be set in Cluster Colors (sidebar).",
                                              style = "font-size: 11px; color: #5C636A; margin: 6px 0 0 0;")
                                          ),
                                          param_subgroup(
                                            "Canvas",
                                            checkboxInput("DimPlotMode", label = "Automatically adjust plotting area", TRUE),
                                            uiOutput("dimplot_size_ui")
                                          )
                                        )
                                    )
                                  )
  )
  tab_list[["featureplot"]] = tabItem(tabName = "featureplot",
                                      div(
                                        class = "se-page-hint",
                                        icon("circle-info"),
                                        tags$span("The plot updates automatically as you change the settings. Hover over a parameter label to see what it does.")
                                      ),
                                      div(class = "row se-tight-row",
                                        box(title = "Features on Dimensional Reduction Plot",
                                            uiOutput("featureplot_resizable_ui"),
                                            div(style = "display:inline-block; float:right", downloadButton("downloadfeatureplot", label = "Download PDF", class = "btn-default btn-action")),
                                            width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
                                        box(title = div(
                                              icon("sliders-h"),
                                              strong(" Plot Settings"),
                                              style = "display: flex; align-items: center; gap: 8px; color: white;"
                                            ),
                                            solidHeader = TRUE, status = "primary", width = 3,
                                            # Data Selection Group
                                            param_group_collapse(
                                              id = "featureplot_data", title = "Data Selection",
                                              icon_name = "database", color = "#10b981",
                                              subtitle = "Type the genes to draw, then choose the embedding, assay, slot, grouping, and split column.",
                                              textAreaInput("FeatureGeneSymbol", "Gene Symbol:", value = "", height = '80px', resize = "vertical"),
                                              uiOutput("Featurehints.UI"),
                                              withSpinner(uiOutput("FeatureDimensionReduction.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("FeatureAssays.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("FeatureAssaySlots.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("FeatureClusterResolution.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("FeatureSplit.UI"), proxy.height = "10px")
                                            ),
                                            # Plot Options
                                            param_group_collapse(
                                              id = "featureplot_options", title = "Plot Options",
                                              icon_name = "sliders-h", color = "#f59e0b",
                                              collapse_all = TRUE,
                                              subtitle = "Plot style, axes, points, labels, expression, panels, and the plotting area.",
                                              selectInput("FeaturePlotStyle", "Plot style:",
                                                          choices = c("Standard axes" = "standard",
                                                                      "Minimal arrow axes" = "arrows"),
                                                          selected = "standard"),
                                              conditionalPanel(
                                                condition = "input.FeaturePlotStyle == 'arrows'",
                                                param_subgroup(
                                                  "Arrow axes",
                                                  sliderInput("FeatureArrowLength", "Arrow length (% of axis range):",
                                                              min = 10, max = 60, value = 38.2, step = 0.5),
                                                  sliderInput("FeatureArrowLineWidth", "Arrow line width:",
                                                              min = 0.1, max = 2, value = 0.6, step = 0.1),
                                                  sliderInput("FeatureArrowHeadSize", "Arrow head length (cm):",
                                                              min = 0.1, max = 0.8, value = 0.3, step = 0.05),
                                                  checkboxInput("FeatureArrowShowAxisLabels", label = "Show axis labels", TRUE),
                                                  conditionalPanel(
                                                    condition = "input.FeatureArrowShowAxisLabels == true",
                                                    sliderInput("FeatureArrowAxisTextSize", "Axis label size:",
                                                                min = 2, max = 10, value = 4, step = 0.5)
                                                  ),
                                                  checkboxInput("FeatureArrowAllPanels", label = "Draw arrows on every panel", FALSE)
                                                )
                                              ),
                                              param_subgroup(
                                                "Points & labels",
                                                sliderInput("FeaturePointSize", label = "Point size:", min = 0.001, max = 5, value = 0.8),
                                                sliderInput("FeaturePointAlpha", label = "Point opacity:", min = 0.1, max = 1, value = 1),
                                                checkboxInput("FeatureShowLabel", label = "Show cluster label", FALSE),
                                                conditionalPanel(
                                                  condition = "input.FeatureShowLabel == true",
                                                  sliderInput("FeatureLabelSize", label = "Label size:", min = 1, max = 20, value = 4)
                                                )
                                              ),
                                              param_subgroup(
                                                "Expression",
                                                colourpicker::colourInput("FeaturePlotLowestExprColor", "Lowest expression color:", "#E5E5E5", showColour = "both", palette = "square", width = "100%"),
                                                colourpicker::colourInput("FeaturePlotHighestExprColor", "Highest expression color:", "#FF0000", showColour = "both", palette = "square", width = "100%"),
                                                sliderInput("FeatureMinCutoff", label = "Min expression cutoff (%):", min = 0, max = 100, value = 0),
                                                sliderInput("FeatureMaxCutoff", label = "Max expression cutoff (%):", min = 0, max = 100, value = 100)
                                              ),
                                              param_subgroup(
                                                "Panels",
                                                sliderInput("FeatureTitleSize", label = "Panel title size:", min = 8, max = 32, value = 16, step = 1)
                                              ),
                                              param_subgroup(
                                                "Canvas",
                                                checkboxInput("FeaturePlotMode", label = "Automatically adjust plotting area", TRUE),
                                                uiOutput("featureplot_size_ui")
                                              )
                                            )
                                        )
                                      )
  )
  # ---- Spatial Cluster Plot page ----
  spatial_cluster_options_ui <- tagList(
    spatial_ui_points("SpatialCluster"),
    conditionalPanel(
      condition = "output.SpatialClusterImageKind != 'fov'",
      param_subgroup(
        "Labels",
        checkboxInput("SpatialClusterShowLabel", label = "Show group labels", FALSE),
        conditionalPanel(
          condition = "input.SpatialClusterShowLabel == true",
          sliderInput("SpatialClusterLabelSize", label = "Label size:", min = 1, max = 20, value = 5),
          checkboxInput("SpatialClusterLabelRepel", label = "Repel labels", FALSE)
        )
      )
    ),
    param_subgroup(
      "Highlight",
      withSpinner(uiOutput("SpatialClusterHighlightedClusters.UI"), proxy.height = "10px"),
      p("Selected clusters keep their colours; all other cells / spots are drawn in light grey. Leave empty to colour every cluster normally.",
        style = "font-size: 11px; color: #5C636A; margin: 4px 0 0 0;")
    ),
    spatial_ui_tissue("SpatialCluster"),
    conditionalPanel(
      condition = "output.SpatialClusterImageKind == 'fov' && output.SpatialClusterHasMolecules == true",
      param_subgroup(
        "Molecules (FOV only)",
        textAreaInput("SpatialClusterMolecules", "Molecules (one gene per line):", value = "", height = '60px', resize = "vertical"),
        numericInput("SpatialClusterNmol", "Max molecules per gene:", value = 10000, min = 100, max = 200000, step = 1000),
        sliderInput("SpatialClusterMolsSize", label = "Molecule point size:", min = 0.01, max = 2, value = 0.1, step = 0.01),
        sliderInput("SpatialClusterMolsAlpha", label = "Molecule opacity:", min = 0.05, max = 1, value = 1, step = 0.05),
        checkboxInput("SpatialClusterHideCellColors", label = "Hide cell colours (molecules only)", FALSE),
        checkboxInput("SpatialClusterCustomMolsCols", label = "Custom molecule colours", FALSE),
        conditionalPanel(
          condition = "input.SpatialClusterCustomMolsCols == true",
          uiOutput("SpatialClusterMolsColors.UI")
        ),
        uiOutput("SpatialClusterMolsNote.UI"),
        p("Lower Point opacity (e.g. 0.3) to make molecules stand out. When a gene has more molecules than the cap, Seurat randomly subsamples them on every render.",
          style = "font-size: 11px; color: #5C636A; margin: 4px 0 0 0;")
      )
    ),
    spatial_ui_legend("SpatialCluster", blend_aware = FALSE),
    spatial_ui_canvas("SpatialCluster")
  )
  tab_list[["spatial_cluster"]] = spatial_tab_item(
    tab_name = "spatial_cluster", prefix = "SpatialCluster",
    title = "Spatial Cluster Plot", plot_id = "spatialclusterplot",
    download_id = "downloadspatialclusterplot",
    data_ui = withSpinner(uiOutput("SpatialClusterResolution.UI"), proxy.height = "10px"),
    options_ui = spatial_cluster_options_ui,
    subtitle_data = "Choose the image / FOV, then colour it and optionally highlight cluster groups.",
    subtitle_options = "Points, labels, highlight, tissue image, boundaries, molecules, legend, and the plotting area."
  )

  # ---- Spatial Feature Plot page ----
  spatial_feature_options_ui <- tagList(
    spatial_ui_points("SpatialFeature"),
    spatial_ui_tissue("SpatialFeature"),
    param_subgroup(
      "Expression",
      sliderInput("SpatialFeatureMinCutoff", label = "Min expression cutoff (%):", min = 0, max = 100, value = 0),
      sliderInput("SpatialFeatureMaxCutoff", label = "Max expression cutoff (%):", min = 0, max = 100, value = 100),
      conditionalPanel(
        condition = "output.SpatialFeatureImageKind == 'fov'",
        checkboxInput("SpatialFeatureBlend", label = "Blend two features (co-expression)", FALSE),
        conditionalPanel(
          condition = "input.SpatialFeatureBlend != true",
          colourpicker::colourInput("SpatialFeatureLowColor", "Lowest expression color:", "#E5E5E5", showColour = "both", palette = "square", width = "100%"),
          colourpicker::colourInput("SpatialFeatureHighColor", "Highest expression color:", "#FF0000", showColour = "both", palette = "square", width = "100%")
        ),
        conditionalPanel(
          condition = "input.SpatialFeatureBlend == true",
          p("Blend needs exactly 2 genes: the first uses Feature 1 color, the second Feature 2 color. Seurat draws both features, their blend and a colour key; multiple boundaries are overlaid automatically.",
            style = "font-size: 11px; color: #5C636A; margin: 0 0 6px 0;"),
          sliderInput("SpatialFeatureBlendThreshold", label = "Blend threshold (low -> high signal):", min = 0.05, max = 0.95, value = 0.5, step = 0.05),
          colourpicker::colourInput("SpatialFeatureBlendNegativeColor", "Double-negative color:", "#D3D3D3", showColour = "both", palette = "square", width = "100%"),
          colourpicker::colourInput("SpatialFeatureBlendFeature1Color", "Feature 1 color:", "#FF0000", showColour = "both", palette = "square", width = "100%"),
          colourpicker::colourInput("SpatialFeatureBlendFeature2Color", "Feature 2 color:", "#00FF00", showColour = "both", palette = "square", width = "100%")
        )
      )
    ),
    spatial_ui_legend("SpatialFeature", blend_aware = TRUE),
    spatial_ui_canvas("SpatialFeature")
  )
  tab_list[["spatial_feature"]] = spatial_tab_item(
    tab_name = "spatial_feature", prefix = "SpatialFeature",
    title = "Spatial Feature Plot", plot_id = "spatialfeatureplot",
    download_id = "downloadspatialfeatureplot",
    data_ui = tagList(
      textAreaInput("SpatialFeatureGeneSymbol", "Gene Symbol:", value = "", height = '80px', resize = "vertical"),
      uiOutput("SpatialFeaturehints.UI"),
      withSpinner(uiOutput("SpatialFeatureAssays.UI"), proxy.height = "10px"),
      uiOutput("SpatialFeatureAssayNote.UI"),
      withSpinner(uiOutput("SpatialFeatureAssaySlots.UI"), proxy.height = "10px")
    ),
    options_ui = spatial_feature_options_ui,
    subtitle_data = "Choose the image / FOV, genes and the assay / slot to colour the image by expression.",
    subtitle_options = "Points, tissue image, boundaries, expression scale, legend, and the plotting area."
  )
  tab_list[["spatial_linked"]] = spatial_linked_ui()
  tab_list[["cropregion"]] = crop_region_ui()
  tab_list[["vlnplot"]] = tabItem(tabName = "vlnplot",
                                  div(
                                    class = "se-page-hint",
                                    icon("circle-info"),
                                    tags$span("The plot updates automatically as you change the settings. Hover over a parameter label to see what it does.")
                                  ),
                                  div(class = "row se-tight-row",
                                    box(title = "Features Violin Plot",
                                        uiOutput("vlnplot_resizable_ui"),
                                        div(style = "display:inline-block; float:right", downloadButton("downloadvlnplot", label = "Download PDF", class = "btn-default btn-action")),
                                        width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
                                    box(title = div(
                                          icon("sliders-h"),
                                          strong(" Plot Settings"),
                                          style = "display: flex; align-items: center; gap: 8px; color: white;"
                                        ),
                                        solidHeader = TRUE, status = "primary", width = 3,

                                        # Data Selection
                                        param_group_collapse(
                                          id = "vlnplot_data", title = "Data Selection",
                                          icon_name = "database", color = "#3b82f6",
                                          subtitle = "Genes to plot, the assay and grouping to read, and the column used to split violins.",
                                          textAreaInput("VlnGeneSymbol", "Gene Symbols:", value = "", height = '80px', resize = "vertical"),
                                          uiOutput("Vlnhints.UI"),
                                          withSpinner(uiOutput("VlnAssays.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("VlnAssaySlots.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("VlnClusterResolution.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("VlnIdentsSelected.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("VlnSplitBy.UI"), proxy.height = "10px")
                                        ),

                                        # Plot Options
                                        param_group_collapse(
                                          id = "vlnplot_plot", title = "Plot Options",
                                          icon_name = "sliders-h", color = "#f59e0b",
                                          collapse_all = TRUE,
                                          subtitle = "Layout, violin shape, points, y-axis scale, axis text, legend, panels, and the plotting area.",
                                          param_subgroup(
                                            "Layout",
                                            conditionalPanel(
                                              condition = "output.Vlnplot_splitoption_twolevels",
                                              checkboxInput("VlnSplitPlot", label = "Split violin", FALSE)
                                            ),
                                            conditionalPanel(
                                              condition = "input.VlnSplitPlot == true && (input.VlnStackPlot != true || input.VlnFlipPlot == true)",
                                              p("Split violins use the colors defined for the Split by variable in Cluster Colors. Unsplit violins use the cluster-resolution colors; side-by-side split violins use cluster colors when defined.",
                                                style = "font-size: 11px; color: #92400E; margin: -4px 0 10px 0;")
                                            ),
                                            conditionalPanel(
                                              condition = "input.VlnSplitPlot == true && input.VlnStackPlot == true && input.VlnFlipPlot != true",
                                              p("Split violins in the stacked layout require Flip axes. Without it, split groups are shown side by side instead.",
                                                style = "font-size: 11px; color: #92400E; margin: -4px 0 10px 0;")
                                            ),
                                            conditionalPanel(
                                              condition = "input.VlnSplitPlot == true",
                                              uiOutput("VlnSplitColorHint.UI")
                                            ),
                                            conditionalPanel(
                                              condition = "output.Vlnplot_multiple_genes",
                                              checkboxInput("VlnStackPlot", label = "Stack Plot", FALSE)
                                            ),
                                            conditionalPanel(
                                              condition = "output.Vlnplot_StackPlot",
                                              p("Stacked violin plots do not draw jittered cells. Uncheck Stack Plot to use Point size and Point opacity.",
                                                style = "font-size: 11px; color: #5C636A; margin: -4px 0 10px 0;")
                                            ),
                                            conditionalPanel(
                                              condition = "output.Vlnplot_StackPlot",
                                              checkboxInput("VlnFlipPlot", label = "Flip axes", FALSE)
                                            ),
                                            conditionalPanel(
                                              condition = "output.Vlnplot_StackPlot && input.VlnSplitBy == 'None'",
                                              selectInput("VlnFillBy", "Color By:", choices = c(Feature = "feature", Cluster = "ident"))
                                            ),
                                            conditionalPanel(
                                              condition = "input.VlnStackPlot != true",
                                              selectInput("VlnSort", "Cluster order:",
                                                          choices = c("Metadata order" = "FALSE",
                                                                      "Increasing expression" = "increasing",
                                                                      "Decreasing expression" = "decreasing"),
                                                          selected = "FALSE")
                                            )
                                          ),
                                          param_subgroup(
                                            "Violin shape",
                                            sliderInput("VlnAdjust", label = "Violin bandwidth (adjust):", min = 0.3, max = 3, value = 1, step = 0.1)
                                          ),
                                          conditionalPanel(
                                            condition = "input.VlnStackPlot != true",
                                            param_subgroup(
                                              "Points",
                                              sliderInput("VlnPointSize", label = "Point size:", min = 0, max = 4, value = 0),
                                              conditionalPanel(
                                                condition = "input.VlnPointSize > 0",
                                                sliderInput("VlnPointAlpha", label = "Point opacity:", min = 0, max = 1, value = 1)
                                              ),
                                              p("Point size 0 hides the jittered cells.",
                                                style = "font-size: 11px; color: #5C636A; margin: 6px 0 0 0;")
                                            )
                                          ),
                                          param_subgroup(
                                            "Y axis",
                                            conditionalPanel(
                                              condition = "output.Vlnplot_multiple_genes",
                                              checkboxInput("VlnSameYLimits", label = "Same y-axis limits", FALSE)
                                            ),
                                            conditionalPanel(
                                              condition = "input.VlnStackPlot != true && input.VlnLog != true",
                                              numericInput("VlnYMax", label = "Y-axis maximum (blank = auto):", value = NA, min = 0, step = 0.5)
                                            ),
                                            checkboxInput("VlnLog", label = "Log10 expression axis", FALSE)
                                          ),
                                          param_subgroup(
                                            "Axes & text",
                                            selectInput("VlnXTextAngle", label = "X-axis text angle:",
                                                        choices = c("0°" = "0", "45°" = "45", "90°" = "90"),
                                                        selected = "0"),
                                            sliderInput("VlnXlabelSize", label = "X-axis text size (cluster labels):", min = 0, max = 20, value = 14),
                                            sliderInput("VlnYlabelSize", label = "Y-axis text size (expression ticks):", min = 0, max = 20, value = 10)
                                          ),
                                          param_subgroup(
                                            "Legend",
                                            checkboxInput("VlnShowLegend", "Show legend", TRUE),
                                            conditionalPanel(
                                              condition = "input.VlnShowLegend == true",
                                              sliderInput("VlnLegendNcol", "Legend columns:",
                                                          min = 1, max = 4, value = 1, step = 1)
                                            ),
                                            uiOutput("VlnLegendHint.UI"),
                                            p("Colors can be set in Cluster Colors (sidebar).",
                                              style = "font-size: 11px; color: #5C636A; margin: 6px 0 0 0;")
                                          ),
                                          conditionalPanel(
                                            condition = "output.Vlnplot_multiple_genes && input.VlnStackPlot != true",
                                            param_subgroup(
                                              "Panels",
                                              selectInput("VlnNcol", label = "Panels per row:",
                                                          choices = c("Auto" = "", "1" = "1", "2" = "2",
                                                                      "3" = "3", "4" = "4", "5" = "5", "6" = "6"),
                                                          selected = "")
                                            )
                                          ),
                                          param_subgroup(
                                            "Canvas",
                                            checkboxInput("VlnPlotMode", label = "Automatically adjust plotting area", TRUE),
                                            uiOutput("vlnplot_size_ui")
                                          )
                                        )
                                    )
                                  )
  )
  tab_list[["dotplot"]] = tabItem(tabName = "dotplot",
                                  div(
                                    class = "se-page-hint",
                                    icon("circle-info"),
                                    tags$span("The plot updates automatically as you change the settings. Hover over a parameter label to see what it does.")
                                  ),
                                  div(class = "row se-tight-row",
                                    box(title = "Features Dot Plot",
                                        uiOutput("dotplot_resizable_ui"),
                                        div(style = "display:inline-block; float:right", downloadButton("downloaddotplot", label = "Download PDF", class = "btn-default btn-action")),
                                        width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
                                    box(title = div(
                                          icon("sliders-h"),
                                          strong(" Plot Settings"),
                                          style = "display: flex; align-items: center; gap: 8px; color: white;"
                                        ),
                                        solidHeader = TRUE, status = "primary", width = 3,

                                        # Data Selection
                                        param_group_collapse(
                                          id = "dotplot_data", title = "Data Selection",
                                          icon_name = "database", color = "#3b82f6",
                                          subtitle = "Genes to plot, the assay to read, and the grouping and split columns.",
                                          textAreaInput("DotGeneSymbol", "Gene Symbols:", value = "", height = '80px', resize = "vertical"),
                                          uiOutput("Dothints.UI"),
                                          withSpinner(uiOutput("DotAssays.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("DotClusterResolution.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("DotIdentsSelected.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("DotSplitBy.UI"), proxy.height = "10px")
                                        ),

                                        # Filter Cells (kept as its own card)
                                        param_group_collapse(
                                          id = "dotplot_filter", title = "Filter Cells",
                                          icon_name = "filter", color = "#8b5cf6",
                                          subtitle = "Keep only cells matching these conditions before plotting.",
                                          withSpinner(uiOutput("IntraClusterDotplotSubsetCells.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("IntraClusterDotplotSubsetCellsSelectedClusters.UI"), proxy.height = "10px")
                                        ),

                                        # Plot Options
                                        param_group_collapse(
                                          id = "dotplot_plot", title = "Plot Options",
                                          icon_name = "sliders-h", color = "#f59e0b",
                                          collapse_all = TRUE,
                                          subtitle = "Layout, dots and colour, dot size, axis text, and the plotting area.",
                                          param_subgroup(
                                            "Layout & order",
                                            checkboxInput("DotFlipCoordinate", label = "Flip axes", FALSE),
                                            checkboxInput("DotClusterIdents", label = "Cluster x-axis groups (by similarity)", FALSE)
                                          ),
                                          param_subgroup(
                                            "Dots & colour",
                                            checkboxInput("DotScaleExpression", label = "Scale expression", TRUE),
                                            conditionalPanel(
                                              condition = "input.DotScaleExpression == true",
                                              numericInput("DotColMin", label = "Colour scale minimum:", value = -2.5, step = 0.5),
                                              numericInput("DotColMax", label = "Colour scale maximum:", value = 2.5, step = 0.5)
                                            ),
                                            conditionalPanel(
                                              condition = "output.DotPlot_Split_isNone",
                                              colourpicker::colourInput("DotPlotLowestExprColor", "Pick Color for lowest expression:", "#E5E5E5", showColour = "both", palette = "square", width = "100%"),
                                              colourpicker::colourInput("DotPlotHighestExprColor", "Pick Color for highest expression:", "#0000FF", showColour = "both", palette = "square", width = "100%")
                                            ),
                                            conditionalPanel(
                                              condition = "!output.DotPlot_Split_isNone",
                                              p("Split by is set: dots are coloured by split level and the colour pickers are hidden.",
                                                style = "font-size: 11px; color: #92400E; margin: -4px 0 10px 0;")
                                            ),
                                            sliderInput("DotDotMin", label = "Hide dots below (% cells expressing):", min = 0, max = 100, value = 0, step = 1)
                                          ),
                                          param_subgroup(
                                            "Dot size",
                                            sliderInput("DotDotScale", label = "Dot scale:", min = 1, max = 12, value = 6),
                                            selectInput("DotScaleBy", label = "Scale dot size by:",
                                                        choices = c("Radius" = "radius", "Size" = "size"),
                                                        selected = "radius"),
                                            numericInput("DotScaleMin", label = "Minimum size clamp (% expressed, blank = auto):", value = NA, min = 0, max = 100, step = 1),
                                            numericInput("DotScaleMax", label = "Maximum size clamp (% expressed, blank = auto):", value = NA, min = 0, max = 100, step = 1)
                                          ),
                                          param_subgroup(
                                            "Axes & text",
                                            selectInput("DotXTextAngle", label = "X-axis text angle:",
                                                        choices = c("0°" = "0", "45°" = "45", "90°" = "90"),
                                                        selected = "0"),
                                            sliderInput("DotXlabelSize", label = "X-axis text size (cluster labels):", min = 0, max = 20, value = 14),
                                            sliderInput("DotYlabelSize", label = "Y-axis text size (cluster labels):", min = 0, max = 20, value = 10)
                                          ),
                                          param_subgroup(
                                            "Legend",
                                            checkboxInput("DotShowLegend", label = "Show legend", TRUE),
                                            conditionalPanel(
                                              condition = "input.DotShowLegend == true",
                                              selectInput("DotLegendPos", label = "Legend position:",
                                                          choices = c("Right" = "right", "Top" = "top", "Bottom" = "bottom"),
                                                          selected = "right")
                                            ),
                                            conditionalPanel(
                                              condition = "!output.DotPlot_Split_isNone",
                                              p("Split by is set: only the Percent Expressed size legend is shown.",
                                                style = "font-size: 11px; color: #92400E; margin: 6px 0 0 0;")
                                            )
                                          ),
                                          param_subgroup(
                                            "Canvas",
                                            checkboxInput("DotPlotMode", label = "Automatically adjust plotting area", TRUE),
                                            uiOutput("dotplot_size_ui")
                                          )
                                        )
                                    )
                                  )
  )
  tab_list[["heatmap"]] = tabItem(tabName = "heatmap",
                                  div(
                                    class = "se-page-hint",
                                    icon("circle-info"),
                                    tags$span("The plot updates automatically as you change the settings. Hover over a parameter label to see what it does.")
                                  ),
                                  div(class = "row se-tight-row",
                                    box(title = "Features Heatmap Plot",
                                        uiOutput("heatmap_resizable_ui"),
                                        div(style = "display:inline-block; float:right", downloadButton("downloadheatmap", label = "Download PDF", class = "btn-default btn-action")),
                                        width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
                                    box(title = div(
                                          icon("sliders-h"),
                                          strong(" Plot Settings"),
                                          style = "display: flex; align-items: center; gap: 8px; color: white;"
                                        ),
                                        solidHeader = TRUE, status = "primary", width = 3,

                                        # Data Selection
                                        param_group_collapse(
                                          id = "heatmap_data", title = "Data Selection",
                                          icon_name = "database", color = "#3b82f6",
                                          subtitle = "Genes to plot, the assay and slot used for the heatmap, and the grouping shown across the columns.",
                                          textAreaInput("HeatmapGeneSymbol", "Gene Symbols:", value = "", height = '80px', resize = "vertical"),
                                          uiOutput("Heatmaphints.UI"),
                                          withSpinner(uiOutput("HeatmapAssays.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("HeatmapAssaySlots.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("HeatmapClusterResolution.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("HeatmapIdentsSelected.UI"), proxy.height = "10px")
                                        ),

                                        # Plot Options
                                        param_group_collapse(
                                          id = "heatmap_plot", title = "Plot Options",
                                          icon_name = "sliders-h", color = "#f59e0b",
                                          collapse_all = TRUE,
                                          subtitle = "Colour scale, group bar and separators, labels, and the plotting area.",
                                          param_subgroup(
                                            "Colour scale",
                                            numericInput("HeatmapDispMin", label = "Display minimum:", value = -2.5, step = 0.5),
                                            numericInput("HeatmapDispMax", label = "Display maximum (blank = auto):", value = NA, step = 0.5)
                                          ),
                                          param_subgroup(
                                            "Group bar & separators",
                                            checkboxInput("HeatmapShowGroupBar", label = "Show group bar", TRUE),
                                            conditionalPanel(
                                              condition = "input.HeatmapShowGroupBar == true",
                                              sliderInput("HeatmapGroupBarHeight", label = "Cluster group bar height:", min = 0, max = 0.1, value = 0.04, step = 0.01),
                                              checkboxInput("HeatmapShowClusterLabel", label = "Show cluster labels", TRUE)
                                            ),
                                            checkboxInput("HeatmapDrawLines", label = "Draw lines between groups", TRUE),
                                            conditionalPanel(
                                              condition = "input.HeatmapDrawLines == true",
                                              sliderInput("HeatmapLineWidth", label = "Group gap width (cells):", min = 1, max = 10, value = 1)
                                            )
                                          ),
                                          conditionalPanel(
                                            condition = "input.HeatmapShowGroupBar == true && input.HeatmapShowClusterLabel == true",
                                            param_subgroup(
                                              "Cluster labels",
                                              sliderInput("HeatmapTextSize", label = "Cluster label size:", min = 1, max = 20, value = 6, step = 0.5),
                                              sliderInput("HeatmapTextHjust", label = "Cluster label horizontal adjustment:", min = -10, max = 20, value = 0, step = 0.5),
                                              sliderInput("HeatmapTextVjust", label = "Cluster label vertical adjustment:", min = -5, max = 5, value = 0, step = 0.1),
                                              sliderInput("HeatmapTextRatateAngle", label = "Cluster label angle:", min = -90, max = 90, value = 0, step = 1)
                                            )
                                          ),
                                          param_subgroup(
                                            "Feature labels",
                                            sliderInput("HeatmapFeatureTextSize", label = "Feature label size:", min = 0, max = 20, value = 10)
                                          ),
                                          param_subgroup(
                                            "Legend",
                                            checkboxInput("HeatmapShowLegend", label = "Show legend", TRUE),
                                            conditionalPanel(
                                              condition = "input.HeatmapShowLegend == true",
                                              selectInput("HeatmapLegendPos", label = "Legend position:",
                                                          choices = c("Right" = "right", "Top" = "top", "Bottom" = "bottom"),
                                                          selected = "right")
                                            )
                                          ),
                                          param_subgroup(
                                            "Canvas",
                                            checkboxInput("HeatmapRaster", label = "Rasterize heatmap", TRUE),
                                            checkboxInput("HeatmapPlotMode", label = "Automatically adjust plotting area", TRUE),
                                            uiOutput("heatmap_size_ui")
                                          )
                                        )
                                    )
                                  )
  )
  tab_list[["averagedheatmap"]] = tabItem(tabName = "averagedheatmap",
                                  div(
                                    class = "se-page-hint",
                                    icon("circle-info"),
                                    tags$span("The plot updates automatically as you change the settings. Hover over a parameter label to see what it does.")
                                  ),
                                  div(class = "row se-tight-row",
                                    box(title = "Features Heatmap by Averaged Expression",
                                        uiOutput("averagedheatmap_resizable_ui"),
                                        div(style = "display:inline-block; float:right", downloadButton("downloadaveragedheatmap", label = "Download PDF", class = "btn-default btn-action")),
                                        width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
                                    box(title = div(
                                          icon("sliders-h"),
                                          strong(" Plot Settings"),
                                          style = "display: flex; align-items: center; gap: 8px; color: white;"
                                        ),
                                        solidHeader = TRUE, status = "primary", width = 3,

                                        # Data Selection
                                        param_group_collapse(
                                          id = "avgheatmap_data", title = "Data Selection",
                                          icon_name = "database", color = "#3b82f6",
                                          subtitle = "Genes to plot, the assay used for the averaged values, and the grouping averaged over.",
                                          textAreaInput("AveragedHeatmapGeneSymbol", "Gene Symbols:", value = "", height = '80px', resize = "vertical"),
                                          uiOutput("AveragedHeatmaphints.UI"),
                                          withSpinner(uiOutput("AveragedHeatmapAssays.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("AveragedHeatmapClusterResolution.UI"), proxy.height = "10px"),
                                          withSpinner(uiOutput("AveragedHeatmapIdentsSelected.UI"), proxy.height = "10px")
                                        ),

                                        # Plot Options
                                        param_group_collapse(
                                          id = "avgheatmap_plot", title = "Plot Options",
                                          icon_name = "sliders-h", color = "#f59e0b",
                                          collapse_all = TRUE,
                                          subtitle = "Ordering, colour scale, labels and border, and the plotting area.",
                                          param_subgroup(
                                            "Ordering",
                                            checkboxInput("AveragedHeatmapClusterClusters", label = "Cluster clusters (columns)", FALSE),
                                            checkboxInput("AveragedHeatmapClusterFeatures", label = "Cluster features (rows)", FALSE)
                                          ),
                                          param_subgroup(
                                            "Colour scale",
                                            numericInput("AveragedHeatmapRangeMin", label = "Z-score colour range minimum:", value = -2, step = 0.5),
                                            numericInput("AveragedHeatmapRangeMax", label = "Z-score colour range maximum:", value = 2, step = 0.5)
                                          ),
                                          param_subgroup(
                                            "Labels & border",
                                            sliderInput("AveragedHeatmapClusterTextSize", label = "Cluster text size:", min = 1, max = 30, value = 12),
                                            sliderInput("AveragedHeatmapClusterTextRatateAngle", label = "Cluster text angle:", min = -90, max = 90, value = 45),
                                            sliderInput("AveragedHeatmapFeatureTextSize", label = "Feature text size:", min = 1, max = 20, value = 10),
                                            checkboxInput("AveragedHeatmapShowRowNames", label = "Show feature names", TRUE),
                                            checkboxInput("AveragedHeatmapBorder", label = "Draw cell borders", FALSE)
                                          ),
                                          param_subgroup(
                                            "Canvas",
                                            checkboxInput("AveragedHeatmapPlotMode", label = "Automatically adjust plotting area", TRUE),
                                            uiOutput("averagedheatmap_size_ui")
                                          )
                                        )
                                    )
                                  )
  )
  tab_list[["ridgeplot"]] = tabItem(tabName = "ridgeplot",
                                    div(
                                      class = "se-page-hint",
                                      icon("circle-info"),
                                      tags$span("The plot updates automatically as you change the settings. Hover over a parameter label to see what it does.")
                                    ),
                                    div(class = "row se-tight-row",
                                      box(title = "Features Ridge Plot",
                                          uiOutput("ridgeplot_resizable_ui"),
                                          div(style = "display:inline-block; float:right", downloadButton("downloadridgeplot", label = "Download PDF", class = "btn-default btn-action")),
                                          width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
                                      box(title = div(
                                            icon("sliders-h"),
                                            strong(" Plot Settings"),
                                            style = "display: flex; align-items: center; gap: 8px; color: white;"
                                          ),
                                          solidHeader = TRUE, status = "primary", width = 3,

                                          # Data Selection
                                          param_group_collapse(
                                            id = "ridgeplot_data", title = "Data Selection",
                                            icon_name = "database", color = "#3b82f6",
                                            subtitle = "Genes to plot, the assay and slot to read, and the grouping shown along the y-axis.",
                                            textAreaInput("RidgeplotGeneSymbol", "Gene Symbols:", value = "", height = '80px', resize = "vertical"),
                                            uiOutput("Ridgeplothints.UI"),
                                            withSpinner(uiOutput("RidgeplotAssays.UI"), proxy.height = "10px"),
                                            withSpinner(uiOutput("RidgeplotAssaySlots.UI"), proxy.height = "10px"),
                                            withSpinner(uiOutput("RidgeplotClusterResolution.UI"), proxy.height = "10px"),
                                            withSpinner(uiOutput("RidgeplotIdentsSelected.UI"), proxy.height = "10px")
                                          ),

                                          # Plot Options
                                          param_group_collapse(
                                            id = "ridgeplot_plot", title = "Plot Options",
                                            icon_name = "sliders-h", color = "#f59e0b",
                                            collapse_all = TRUE,
                                            subtitle = "Panel layout, expression axis, axis text, panel titles, and the plotting area.",
                                            param_subgroup(
                                              "Layout",
                                              conditionalPanel(
                                                condition = "output.Ridgeplot_stack_show",
                                                checkboxInput("RidgeplotStackPlot", label = "Stack Plot", FALSE)
                                              ),
                                              conditionalPanel(
                                                condition = "input.RidgeplotStackPlot",
                                                selectInput("RidgeplotFillBy", "Color By:", choices = c(Feature = "feature", Cluster = "ident"))
                                              ),
                                              conditionalPanel(
                                                condition = "output.Ridgeplot_stack_show && output.Ridgeplot_stack_NotSelected",
                                                sliderInput("RidgeplotNumberOfColumns", label = "Number of columns:", min = 1, max = 10, value = 1)
                                              ),
                                              conditionalPanel(
                                                condition = "input.RidgeplotStackPlot != true",
                                                selectInput("RidgeplotSort", "Cluster order:",
                                                            choices = c("Metadata order" = "FALSE",
                                                                        "Increasing expression" = "increasing",
                                                                        "Decreasing expression" = "decreasing"),
                                                            selected = "FALSE")
                                              )
                                            ),
                                            param_subgroup(
                                              "Expression axis",
                                              checkboxInput("RidgeplotLog", label = "Log10 expression axis", FALSE),
                                              conditionalPanel(
                                                condition = "input.RidgeplotStackPlot != true && input.RidgeplotLog != true",
                                                numericInput("RidgeplotXMax", label = "Expression axis maximum (blank = auto):", value = NA, min = 0, step = 0.5)
                                              ),
                                              conditionalPanel(
                                                condition = "output.Ridgeplot_stack_show",
                                                checkboxInput("RidgeplotSameXLims", label = "Same expression-axis limits", FALSE)
                                              )
                                            ),
                                            param_subgroup(
                                              "Axes & text",
                                              sliderInput("RidgeplotXlabelSize", label = "X-axis text size (expression ticks):", min = 0, max = 20, value = 14),
                                              sliderInput("RidgeplotYlabelSize", label = "Y-axis text size (cluster labels):", min = 0, max = 20, value = 10)
                                            ),
                                            conditionalPanel(
                                              condition = "output.Ridgeplot_stack_show",
                                              param_subgroup(
                                                "Panels",
                                                sliderInput("RidgeplotTitleSize", label = "Panel title size:", min = 8, max = 32, value = 14, step = 1)
                                              )
                                            ),
                                            param_subgroup(
                                              "Canvas",
                                              checkboxInput("RidgeplotPlotMode", label = "Automatically adjust plotting area", TRUE),
                                              uiOutput("ridgeplot_size_ui")
                                            )
                                          )
                                      )
                                    )
  )
  tab_list[["cellratioplot"]] = tabItem(tabName = "cellratioplot",
                                    div(
                                      class = "se-page-hint",
                                      icon("circle-info"),
                                      tags$span("The plot updates automatically as you change the settings. Hover over a parameter label to see what it does.")
                                    ),
                                    div(class = "row se-tight-row",
                                      box(title = "Cell Percentage Plot",
                                          div(id = "cellratioplot_plot_container",
                                              uiOutput("cellratioplot_resizable_ui")),
                                          div(style = "display:inline-block; float:right", downloadButton("downloadcellratioplot", label = "Download PDF", class = "btn-default btn-action")),
                                          div(style = "margin-top: 50px;",
                                              hr(),
                                              DT::dataTableOutput('cellratiodata'),
                                              align="center"),
                                          width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
                                      box(title = div(
                                            icon("sliders-h"),
                                            strong(" Plot Settings"),
                                            style = "display: flex; align-items: center; gap: 8px; color: white;"
                                          ),
                                          solidHeader = TRUE, status = "primary", width = 3,

                                          # Data Selection (Fill, X, Facet)
                                          param_group_collapse(
                                            id = "cellratio_data", title = "Data Selection",
                                            icon_name = "database", color = "#3b82f6",
                                            subtitle = "What the x-axis, fill colours, and facets represent.",
                                            withSpinner(uiOutput("CellratioFillChoice.UI"), proxy.height = "10px"),
                                            withSpinner(uiOutput("CellratioXChoice.UI"), proxy.height = "10px"),
                                            withSpinner(uiOutput("CellratioFacetChoice.UI"), proxy.height = "10px")
                                          ),

                                          # Subset Cells
                                          param_group_collapse(
                                            id = "cellratio_subset", title = "Subset Cells",
                                            icon_name = "filter", color = "#8b5cf6",
                                            subtitle = "Restrict the cells used to compute the percentages.",
                                            withSpinner(uiOutput("CellratioSubsetCells.UI"), proxy.height = "10px"),
                                            uiOutput("CellratioSubsetCellsAddFilter.UI"),
                                            uiOutput("CellratioSubsetCellsHint.UI")
                                          ),

                                          # Plot Options
                                          param_group_collapse(
                                            id = "cellratio_plot", title = "Plot Options",
                                            icon_name = "sliders-h", color = "#f59e0b",
                                            collapse_all = TRUE,
                                            subtitle = "Plot style, legend, labels, flow/bar appearance, and the plotting area.",
                                                                                                                                    selectInput("CellratioPlotStyle", "Plot style:",
                                                        choices = c("Flow / alluvial (stacked bars)" = "flow",
                                                                    "Grouped bars" = "grouped"),
                                                        selected = "flow"),
                                            conditionalPanel(
                                              condition = "input.CellratioPlotStyle == 'grouped'",
                                              withSpinner(uiOutput("CellratioGroupLevel.UI"), proxy.height = "10px")
                                            ),

                                            param_subgroup(
                                              "Bars",
                                              conditionalPanel(
                                                condition = "input.CellratioPlotStyle == 'grouped'",
                                                sliderInput("CellratioBarWidth", "Bar width:",
                                                            min = 0.10, max = 0.60, value = 0.27, step = 0.01),
                                                sliderInput("CellratioBarGap", "Gap within group:",
                                                            min = 0, max = 0.30, value = 0.05, step = 0.01)
                                              ),
                                              conditionalPanel(
                                                condition = "input.CellratioPlotStyle != 'grouped'",
                                                sliderInput("CellratioColumnWidth", label = "Column width:", min = 0, max = 1, value = 0.7),
                                                sliderInput("CellratioFlowAlpha", label = "Flow alpha:", min = 0, max = 1, value = 0.3),
                                                sliderInput("CellratioFlowCurve", label = "Flow curve:", min = 0, max = 1, value = 0.3)
                                              )
                                            ),

                                            conditionalPanel(
                                              condition = "input.CellratioPlotStyle == 'grouped'",
                                              param_subgroup(
                                                "Y axis",
                                                selectInput("CellratioYMax", "Y-axis upper limit:",
                                                            choices = c("Auto" = "auto", "100%" = "100", "Custom..." = "custom"),
                                                            selected = "auto"),
                                                conditionalPanel(
                                                  condition = "input.CellratioYMax == 'custom'",
                                                  numericInput("CellratioYMaxCustom", "Custom upper limit (%):",
                                                               value = 75, min = 5, max = 100, step = 5)
                                                ),
                                                selectInput("CellratioYStep", "Y-axis tick step:",
                                                            choices = c("25%" = 0.25, "10%" = 0.1, "20%" = 0.2, "50%" = 0.5),
                                                            selected = 0.25)
                                              )
                                            ),

                                            param_subgroup(
                                              "Percent labels",
                                              checkboxInput("CellratioShowPercent", label = "Show percentages", FALSE),
                                              conditionalPanel(
                                                condition = "input.CellratioShowPercent == true",
                                                sliderInput("CellratioPercentSize", "Label size:",
                                                            min = 1, max = 12, value = 4, step = 0.5),
                                                selectInput("CellratioPercentDigits", "Decimal places:",
                                                            choices = c("0" = 0, "1" = 1, "2" = 2), selected = 1),
                                                conditionalPanel(
                                                  condition = "input.CellratioPlotStyle != 'grouped'",
                                                  sliderInput("CellratioPercentCutoff", "Hide labels below (%):",
                                                              min = 0, max = 20, value = 2.5, step = 0.5),
                                                  selectInput("CellratioPercentColor", "Label color:",
                                                              choices = c("Automatic" = "auto", "Black" = "black", "White" = "white"),
                                                              selected = "auto"),
                                                  checkboxInput("CellratioPercentListRare", "List small segments below plot", FALSE)
                                                )
                                              )
                                            ),

                                            param_subgroup(
                                              "Axes & text",
                                              checkboxInput("CellratioRotateAxis", label = "Rotate x-axis labels", FALSE),
                                              conditionalPanel(
                                                condition = "input.CellratioPlotStyle != 'grouped'",
                                                conditionalPanel(
                                                  condition = "input.CellratioFacetChoice == 'None'",
                                                  checkboxInput("CellratioShowSampleSize", label = "Show sample sizes on x-axis", FALSE)
                                                )
                                              ),
                                              sliderInput("CellratioAxisTextSize", "Axis text size:",
                                                          min = 6, max = 20, value = 13.2, step = 0.1),
                                              sliderInput("CellratioAxisTitleSize", "Axis title size:",
                                                          min = 8, max = 24, value = 16.5, step = 0.1)
                                            ),

                                            param_subgroup(
                                              "Legend",
                                              checkboxInput("CellratioShowLegend", "Show legend", TRUE),
                                              conditionalPanel(
                                                condition = "input.CellratioShowLegend == true",
                                                selectInput("CellratioLegendPos", "Legend position:",
                                                            choices = c("Top" = "top", "Right" = "right",
                                                                        "Bottom" = "bottom", "None" = "none"),
                                                            selected = "right"),
                                                conditionalPanel(
                                                  condition = "input.CellratioPlotStyle != 'grouped' && input.CellratioLegendPos == 'right'",
                                                  sliderInput("CellratioLegendNcol", "Legend columns:",
                                                              min = 1, max = 4, value = 1, step = 1)
                                                )
                                              ),
                                              uiOutput("CellratioManyClustersHint.UI")
                                            ),

                                            param_subgroup(
                                              "Canvas",
                                              checkboxInput("CellratioMode", label = "Automatically adjust plotting area", TRUE),
                                              uiOutput("cellratioplot_size_ui")
                                            )
                                          )
                                      )
                                    )
  )
  tab_list[["degs"]] = tabItem(tabName = "degs",

                               # Tab card styling - ONLY for DEGs page
                               tags$style("
                                   /* One closed card with underline tabs: the border lives
                                      on the card wrapper, the tab strip and the panel are
                                      borderless. */
                                   #degstabbox-container {
                                     padding-left: 0 !important;
                                     padding-right: 0 !important;
                                     margin-left: 0 !important;
                                     margin-right: 0 !important;
                                   }
                                   /* tabBox() wraps itself in a Bootstrap column whose 15px
                                      gutter made the card 15px narrower than the Information
                                      box above. Cancel the gutter on the card itself with
                                      negative margins so the rule does not depend on the
                                      wrapper's class name or nesting depth. */
                                   #degstabbox-container .nav-tabs-custom {
                                     background: #EAF5EE;
                                     border: 1px solid #CFE6D6;
                                     border-radius: 8px;
                                     box-shadow: 0 1px 3px rgba(0,0,0,0.06);
                                     margin-bottom: 15px;
                                     margin-left: -15px !important;
                                     margin-right: -15px !important;
                                     width: calc(100% + 30px) !important;
                                     box-sizing: border-box !important;
                                   }
                                   #degstabbox-container .nav-tabs-custom .nav-tabs {
                                     background: #EAF5EE;
                                     border: none;
                                     border-bottom: 1px solid #e5e7eb;
                                     border-radius: 8px 8px 0 0;
                                     padding: 10px 20px 0 20px;
                                     margin: 0 !important;
                                   }
                                   #degstabbox-container .nav-tabs-custom .nav-tabs li {
                                     border-top: none;
                                     margin: 0 0 -1px 0;
                                   }
                                   #degstabbox-container .nav-tabs-custom .nav-tabs li a {
                                     background: transparent;
                                     border: none;
                                     border-bottom: 2px solid transparent;
                                     border-radius: 0;
                                     color: #5C636A;
                                     padding: 8px 0;
                                     margin: 0 28px 0 0;
                                     transition: color 0.2s ease, border-color 0.2s ease;
                                   }
                                   #degstabbox-container .nav-tabs-custom .nav-tabs li a:hover {
                                     background: transparent;
                                     color: #047857;
                                   }
                                   #degstabbox-container .nav-tabs-custom .nav-tabs li.active:hover a,
                                   #degstabbox-container .nav-tabs-custom .nav-tabs li.active a {
                                     background: transparent;
                                     border: none;
                                     border-bottom: 2px solid #10b981;
                                     color: #047857;
                                     font-weight: 600;
                                   }
                                   #degstabbox-container .tab-content {
                                     background: #EAF5EE;
                                     border: none;
                                     border-radius: 0 0 8px 8px;
                                     padding: 20px;
                                     box-shadow: none;
                                     margin-left: 0 !important;
                                     margin-right: 0 !important;
                                   }
                                 "),

                               # Single fluidRow containing both Information Box and tabBox
                               div(
                                 class = "se-page-hint",
                                 icon("circle-info"),
                                 tags$span("Hover a tab for details, then click Analyze. Analyses can take a while, so save current results first.")
                               ),
                               fluidRow(id = "degs-main-row",

                                 # tabBox (bottom, full width)
                                 div(
                                   class = "col-xs-12",
                                   style = "margin-bottom: 10px;",
                                   div(id = "degstabbox-container",
                                     tabBox(
                                       # The title is laid out as its own row above the tabs
                                       # by the shared .nav-tabs > li.header rules.
                                       title = h4(
                                         icon("chart-line"),
                                         "Find Markers, DEGs & Spatial Features",
                                         style = "margin: 0; color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"
                                       ),
                                       id = "tabset_degs", width = 12,
                                       tabPanel("Cluster Markers",
                                                div(
                                                  # The tab card already provides the frame, so this panel adds
                                                  # no second fill or border of its own.
                                                  class = "se-section",
                                                  withSpinner(uiOutput("ClusterMarkersClusterResolution.UI"), proxy.height = "10px"),
                                                  withSpinner(uiOutput("ClusterMarkersFor.UI"), proxy.height = "10px")
                                                ),
                                                withSpinner(uiOutput("ClusterMarkersParams.UI"), proxy.height = "10px"),
                                                div(style = "text-align: center; margin-top: 25px;",
                                                  actionButton("DEGsClusterMarkersAnalysis",
                                                              icon = shiny::icon("magnifying-glass-chart"),
                                                              label = "Analyze",
                                                              class = "btn-primary btn-action")
                                            )),
                                   tabPanel("Conserved Markers",
                                            div(
                                              class = "se-section",
                                              h4(icon("layer-group"), "Clusters and conditions", style = "color: #1D4ED8; margin-bottom: 12px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                              p("Every condition is tested on its own: the cluster against the remaining cells of that condition. Only genes that pass the thresholds in every condition are kept, so a marker that holds in one condition only is not reported as conserved.",
                                                style = "color: #5C636A; margin-bottom: 15px;"),
                                              withSpinner(uiOutput("ConservedClusterResolution.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("ConservedGroupVar.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("ConservedIdents.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("ConservedSummaryOnly.UI"), proxy.height = "10px")
                                            ),
                                            withSpinner(uiOutput("ConservedPlan.UI"), proxy.height = "10px"),
                                            withSpinner(uiOutput("ConservedSharedParams.UI"), proxy.height = "10px"),
                                            # Per-condition semantics + runtime estimate
                                            # (the test is applied once per condition).
                                            uiOutput("ConservedCost.UI"),
                                            div(style = "text-align: center; margin-top: 25px;",
                                              actionButton("ConservedRun",
                                                           icon = shiny::icon("shield-halved"),
                                                           label = "Run conserved markers",
                                                           class = "btn-primary btn-action")
                                            )),
                                   tabPanel("Two-group DEGs",
                                            # Step 1 - Filter Cells
                                            div(
                                              class = "se-section",
                                              h4(icon("filter"), "Step 1: Filter Cells (Optional)", style = "color: #1D4ED8; margin-bottom: 12px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                              p("Click the + button to add multiple filter conditions. Cells matching ALL conditions (intersection) will be kept.", style = "color: #5C636A; margin-bottom: 8px;"),
                                              p("If no filters are modified, all cells will be kept by default.", style = "color: #5C636A; margin-bottom: 15px;"),
                                              withSpinner(uiOutput("IntraClusterDEGsFilterRows.UI"), proxy.height = "10px"),
                                              uiOutput("IntraClusterDEGsAddFilter.UI")
                                            ),
                                            # Step 2 - Set Comparison
                                            div(
                                              class = "se-section",
                                              h4(icon("balance-scale"), "Step 2: Set the comparison", style = "color: #BE185D; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                              withSpinner(uiOutput("IntraClusterDEGsCustomizedGroups.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("IntraClusterDEGsCustomizedGroupsCase.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("IntraClusterDEGsCustomizedGroupsControl.UI"), proxy.height = "10px")
                                              ,
                                              # Cell-level covariate adjustment: only the tests that                                               # really fit covariates are offered here.
                                              withSpinner(uiOutput("IntraClusterDEGsCovariates.UI"), proxy.height = "10px")
                                            ),
                                            withSpinner(uiOutput("TwoGroupParams.UI"), proxy.height = "10px"),
                                            div(style = "text-align: center; margin-top: 30px;",
                                              actionButton("IntraClusterDEGssAnalysis",
                                                          icon = shiny::icon("magnifying-glass-chart"),
                                                          label = "Analyze",
                                                          class = "btn-primary btn-action")
                                            )),
                                   tabPanel("Sample-level (pseudobulk)",
                                            div(
                                              class = "se-section se-pb-split",
                                              div(
                                                class = "se-pb-col",
                                                h4(icon("users"), "Step 1: Samples and conditions", style = "color: #1D4ED8; margin-bottom: 12px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                                p("Cells are summed into one profile per biological sample before any test, so the sample - not the cell - is the unit of replication. Cells from the same donor are never treated as independent replicates.", style = "color: #5C636A; margin-bottom: 12px;"),
                                                withSpinner(uiOutput("PbSampleCol.UI"), proxy.height = "10px"),
                                                withSpinner(uiOutput("PbGroupCol.UI"), proxy.height = "10px"),
                                                withSpinner(uiOutput("PbClusterCol.UI"), proxy.height = "10px"),
                                                withSpinner(uiOutput("PbFor.UI"), proxy.height = "10px"),
                                                numericInput("PbMinCells", "Minimum cells per sample profile:", value = 10, min = 1, step = 1),
                                                p("Profiles with fewer cells are dropped and reported. Raise this if a sample contributes very few cells to a group.", style = "color: #5C636A; font-size: 12px; margin-bottom: 0;")
                                              ),
                                              div(class = "se-pb-divider"),
                                              div(
                                                class = "se-pb-col",
                                                h4(icon("balance-scale"), "Step 2: Comparison and test", style = "color: #BE185D; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                                withSpinner(uiOutput("PbReference.UI"), proxy.height = "10px"),
                                               withSpinner(uiOutput("PbCovariate.UI"), proxy.height = "10px"),
                                               # Rendered on the server: with a covariate only
                                               # DESeq2 can fit the design, so wilcox/t are
                                               # greyed out instead of being switched silently.
                                               withSpinner(uiOutput("PbTest.UI"), proxy.height = "10px"),
                                              ),
                                            ),
                                            uiOutput("PbPlan.UI"),
                                            withSpinner(uiOutput("PbSharedParams.UI"), proxy.height = "10px"),
                                            div(style = "text-align: center; margin-top: 20px;",
                                              actionButton("PbRun",
                                                          icon = shiny::icon("magnifying-glass-chart"),
                                                          label = "Run sample-level DE",
                                                          title = "Run the sample-level test on the current design. Each comparison is computed separately and the run can be cancelled after the current one.",
                                                          class = "btn-primary btn-action")
                                            )),
                                   tabPanel("Spatially Variable Features", value = "spatial_vf_tab",
                                            div(
                                              class = "se-section",
                                              h4(icon("map-location-dot"), "Spatial image and features", style = "color: #1D4ED8; margin-bottom: 12px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                              p("Rank genes by spatial patterning across the tissue image with Seurat's FindSpatiallyVariableFeatures(). This analysis uses image coordinates rather than cluster groups; it runs on a local copy and does not modify the loaded object.", style = "color: #5C636A; margin-bottom: 15px;"),
                                              withSpinner(uiOutput("SpatialVFImage.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("SpatialVFAssay.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("SpatialVFAssayNote.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("SpatialVFLayer.UI"), proxy.height = "10px"),
                                              withSpinner(uiOutput("SpatialVFLayerNote.UI"), proxy.height = "10px")
                                            ),
                                            conditionalPanel(
                                              condition = "output.spatial_has_images",
                                            div(
                                              class = "se-section",
                                              h4(icon("sliders-h"), "Features and method", style = "color: #B45309; margin-bottom: 12px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                              tags$label(class = "se-field-label", `for` = "SpatialVFFeatureSource", "Features to test"),
                                              shinyWidgets::radioGroupButtons(
                                                inputId = "SpatialVFFeatureSource",
                                                label = NULL,
                                                choices = c("Variable features" = "variable",
                                                            "Custom features" = "custom",
                                                            "All features" = "all"),
                                                selected = "variable",
                                                status = "primary",
                                                justified = FALSE
                                              ),
                                              conditionalPanel(
                                                condition = "input.SpatialVFFeatureSource == 'variable'",
                                                div(style = "margin-top: 12px;",
                                                  numericInput("SpatialVFTopN", "Number of variable features to test:",
                                                               value = 100, min = 2, max = 2000, step = 10)
                                                )
                                              ),
                                              conditionalPanel(
                                                condition = "input.SpatialVFFeatureSource == 'custom'",
                                                div(style = "margin-top: 12px;",
                                                  textInput("SpatialVFCustomFeatures", "Feature names (comma or space separated):",
                                                            value = "", placeholder = "e.g. Gpx3, Slc5a2, Apoa4")
                                                )
                                              ),
                                              uiOutput("SpatialVFFeatureNote.UI"),
                                              withSpinner(uiOutput("SpatialVFMethod.UI"), proxy.height = "10px"),
                                              uiOutput("SpatialVFMethodNote.UI"),
                                              conditionalPanel(
                                                condition = "input.SpatialVFMethod == 'markvariogram'",
                                                numericInput("SpatialVFRMetric", "r.metric (mark variogram distance):",
                                                             value = 5, min = 0.1, step = 0.5)
                                              ),
                                              numericInput("SpatialVFTopFlag", "Flag top N features as spatially variable:",
                                                           value = 2000, min = 1, step = 100),
                                              checkboxInput("SpatialVFBin", "Average into a spatial grid (binning; needed for large images)", value = FALSE),
                                              conditionalPanel(
                                                condition = "input.SpatialVFBin",
                                                fluidRow(
                                                  column(6, numericInput("SpatialVFXcuts", "Grid bins (x):",
                                                                         value = 50, min = 2, max = 200, step = 1)),
                                                  column(6, numericInput("SpatialVFYcuts", "Grid bins (y):",
                                                                         value = 50, min = 2, max = 200, step = 1))
                                                )
                                              ),
                                              uiOutput("SpatialVFEstimate.UI")
                                            ),
                                            div(style = "text-align: center; margin-top: 20px;",
                                              actionButton("SpatialVFRun",
                                                          icon = shiny::icon("magnifying-glass-chart"),
                                                          label = "Find spatially variable features",
                                                          title = "Run FindSpatiallyVariableFeatures on a local copy of the selected assay. Binning, feature count and cell count are validated before running.",
                                                          class = "btn-primary btn-action")
                                            )
                                            )),
                                   tabPanel("Custom Parameters",
                                            div(
                                              class = "se-section",
                                              h4(icon("sliders-h"), "Analysis Parameters", style = "color: #B45309; margin-bottom: 20px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                              withSpinner(uiOutput("DEGsAssays.UI"), proxy.height = "10px"),
                                              div(style = "margin-top: 20px;",
                                                sliderInput("logfcthreshold", label = "logFC threshold:", min = 0, max = 1, value = 0.1),
                                                selectInput("testuse","Test use:", choices = c(wilcox = "wilcox", wilcox_limma = "wilcox_limma",
                                                                                                       T_test = "t", negbinom = "negbinom", poisson = "poisson",
                                                                                                       LR = "LR", MAST = "MAST", DESeq2 = "DESeq2")),
                                                # What the selected test actually fits, then the full
                                                # comparison (collapsed) for choosing between them.
                                                uiOutput("testuse_summary.UI"),
                                                tags$details(
                                                  style = "margin: 10px 0 16px 0;",
                                                  tags$summary(
                                                    style = "cursor: pointer; color: #B45309; font-weight: 600; font-size: 13px;",
                                                    icon("table-list"), " Compare the tests"),
                                                  div(style = "margin-top: 10px;", uiOutput("testuse_table.UI"))
                                                ),
                                               sliderInput("minpct", label = "Minimum expressing fraction (cells / sample profiles):", min = 0, max = 1, value = 0.01),
                                                sliderInput("mindiffpct", label = "Minimum Expression Percentage Difference:", min = 0, max = 1, value = 0)
                                              )
                                            ),
                                            div(style = "text-align: center;",
                                              actionButton("SetDefault",
                                                          icon = shiny::icon("save"),
                                                          label = "Reset to defaults",
                                                          class = "btn-warning btn-action")
                                            ))
                                     )  # end of tabBox
                                   )  # end of degstabbox-container div
                                 ),  # end of col-xs-12 div (tabBox)

                               conditionalPanel(
                                 condition = "!output.degs_markers_ready && !output.conserved_ready && !output.degs_twogroup_ready && !output.pb_ready && !output.spatial_vf_ready",
                                 div(class = "se-empty-state", style = "margin-left: 15px; margin-right: 15px;",
                                     icon("arrow-down"),
                                     tags$span("Set the options, then click Analyze. Results will appear here."))
                               ),
                                degs_results_panel()
                               )  # end of fluidRow containing both Information Box and tabBox
  )  # end of degs tabItem
  tab_list[["topgenes"]] = tabItem(tabName = "topgenes",

                               # The Step 2 card uses the shared .se-step-* styles defined
                               # in the global CSS block of dashboardBody.

                               # Page hint, then the settings and analysis row
                               div(
                                 class = "se-page-hint",
                                 icon("circle-info"),
                                 tags$span("Hover a ranking method for details, then click Analyze. Analyses can take a while, so save current results first.")
                               ),
                               fluidRow(id = "topgenes-main-row",

                                 # Step1: Common Settings (Left column, accounting for 3/12)
                                 div(
                                   class = "col-md-3",
                                   style = "margin-bottom: 10px;",
                                   div(
                                     style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px; height: 100%;",
                                     h4(icon("sliders-h"), "Step 1: Settings", style = "color: #047857; margin-top: 0; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                     withSpinner(uiOutput("TopGenesClusterResolution.UI"), proxy.height = "10px"),
                                     withSpinner(uiOutput("TopGenesSelectedClusters.UI"), proxy.height = "10px"),
                                     withSpinner(uiOutput("TopGenesAssays.UI"), proxy.height = "10px"),
                                     div(style = "margin-top: 15px;",
                                       checkboxInput("TopGenesClusterLevel", label = "By each cluster", TRUE)
                                     )
                                   )
                                 ),

                                 # Step2: Calculate Top Genes (Right column, accounting for 9/12)
                                 div(
                                   class = "col-md-9",
                                   style = "margin-bottom: 10px;",
                                   # One card with a header and a plain form body. The two
                                   # ranking modes are mutually exclusive settings, not pages,
                                   # so they are a segmented control instead of a tab strip.
                                   div(
                                     class = "se-step-card",
                                     div(
                                       class = "se-step-header",
                                       icon("chart-line", style = "color: #047857;"),
                                       h4("Step 2: Calculate Top Genes")
                                     ),
                                     div(
                                       class = "se-step-body",
                                       tags$label(class = "se-field-label", `for` = "TopGenesMethod", "Ranking method"),
                                       shinyWidgets::radioGroupButtons(
                                         inputId = "TopGenesMethod",
                                         label = NULL,
                                         choices = c("By cell" = "cell",
                                                     "By accumulated UMI counts" = "umi"),
                                         selected = "cell",
                                         status = "primary",
                                         justified = FALSE
                                       ),
                                       conditionalPanel(
                                         # Negated test: the panel is visible before the
                                         # radio input has reported its initial value.
                                         condition = "input.TopGenesMethod != 'umi'",
                                         div(
                                           class = "se-tg-pane",  # fills the card body; pushes Analyze to the bottom edge
                                           div(
                                             style = "margin-top: 18px;",
                                             sliderInput("TopGenesTopPercent", "UMI percentage cutoff",
                                                         min = 1, max = 50, value = 1, step = 1,
                                                         ticks = FALSE, post = "%", width = "100%"),
                                             p(class = "se-hint",
                                               "Keeps the genes that make up the top percentage of UMIs in each cell.")
                                           ),
                                           div(class = "se-actions",
                                             actionButton("TopGenesAnalysis",
                                                          icon = shiny::icon("magnifying-glass-chart"),
                                                          label = "Analyze",
                                                          class = "btn-primary btn-action"))
                                         ),
                                       ),
                                       conditionalPanel(
                                         condition = "input.TopGenesMethod == 'umi'",
                                         div(
                                           class = "se-tg-pane",  # fills the card body; pushes Analyze to the bottom edge
                                           div(
                                             style = "margin-top: 18px;",
                                             sliderInput("TopGenesTopN", "Top N genes",
                                                         min = 10, max = 1000, value = 100, step = 10,
                                                         ticks = FALSE, width = "100%"),
                                             p(class = "se-hint",
                                               "Returns the N genes with the highest accumulated UMI counts across the selected cells.")
                                           ),
                                           div(class = "se-actions",
                                             actionButton("TopAccumulatedGenesAnalysis",
                                                          icon = shiny::icon("magnifying-glass-chart"),
                                                          label = "Analyze",
                                                          class = "btn-primary btn-action"))
                                         ),
                                       )
                                     )
                                   )
                                 ),

                                 # Analysis Results
                                 conditionalPanel(
                                   condition = "!output.TopGenes_ready",
                                   div(class = "se-empty-state", style = "margin-left: 15px; margin-right: 15px;",
                                       icon("arrow-down"),
                                       tags$span("Set the options, then click Analyze. Results will appear here."))
                                 ),
                                 conditionalPanel(
                                   condition = "output.TopGenes_ready",
                                   div(style = "margin-top: 15px; margin-left: 15px; margin-right: 15px;",
                                     fluidRow(
                                       div(
                                         class = "col-xs-12",
                                         div(
                                           class = "box se-card",
                                           div(
                                             class = "box-header",
                                             style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
                                             div(
                                               style = "display: flex; align-items: center; gap: 10px;",
                                               icon("table", style = "color: #1D4ED8; font-size: 18px;"),
                                               h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Analysis Results")
                                             )
                                           ),
                                           div(
                                             class = "box-body",
                                             style = "padding: 20px;",
                                             uiOutput("topgenes_run_info"),
                                             uiOutput("topgenes_colguide"),
                                             # The table is a single <table> (no scrollX), so on very
                                             # narrow screens let the wrapper scroll rather than
                                             # letting the table overflow the card.
                                             div(style = "overflow-x: auto;",
                                               withSpinner(DT::dataTableOutput('dataset_topgenes')))
                                           )
                                         )
                                       )
                                     )
                                   )
                                 )
                               )
  )
  tab_list[["featuresummary"]] = tabItem(tabName = "featuresummary",

                               # Page hint, then the settings and analysis row
                               div(
                                 class = "se-page-hint",
                                 icon("circle-info"),
                                 tags$span("Set the options, then click Analyze; the results appear below. Unmatched features will be automatically ignored.")
                               ),
                               fluidRow(id = "featuresummary-main-row",

                                 # Settings (Left column, accounting for 3/12)
                                 div(
                                   class = "col-md-3",
                                   style = "margin-bottom: 10px;",
                                   div(
                                     style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px; height: 100%;",
                                     h4(icon("sliders-h"), "Settings", style = "color: #047857; margin-top: 0; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                     textAreaInput("FeatureSummarySymbol", "Gene Symbols:", value = "", height = '100px', resize = "vertical"),
                                     withSpinner(uiOutput("FeatureSummaryClusterResolution.UI"), proxy.height = "10px"),
                                     withSpinner(uiOutput("FeatureSummarySelectedClusters.UI"), proxy.height = "10px"),
                                     withSpinner(uiOutput("FeatureSummaryAssays.UI"), proxy.height = "10px"),
                                     div(style = "margin-top: 15px;",
                                       checkboxInput("FeatureSummaryClusterLevel", label = "By each cluster", TRUE)
                                     ),
                                     div(style = "margin-top: 20px; text-align: center;",
                                       actionButton("FeatureSummaryAnalysis",
                                                   icon = shiny::icon("magnifying-glass-chart"),
                                                   label = "Analyze",
                                                   class = "btn-primary btn-action")
                                     )
                                   )
                                 ),

                                 # Gene Short Summary (Right column, accounting for 9/12)
                                 div(
                                   class = "col-md-9",
                                   style = "margin-bottom: 10px;",
                                   conditionalPanel(
                                     condition = "!output.FeatureSummary_ready",
                                     div(class = "se-empty-state",
                                         icon("arrow-down"),
                                         tags$span("Set the options, then click Analyze. Results will appear here."))
                                   ),
                                   conditionalPanel(
                                     condition = "output.FeatureSummary_ready",
                                     div(
                                       class = "box se-card",
                                       div(
                                         class = "box-header",
                                         style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
                                         div(
                                           style = "display: flex; align-items: center; gap: 10px;",
                                           icon("table", style = "color: #1D4ED8; font-size: 18px;"),
                                           h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Feature Summary")
                                         )
                                       ),
                                       div(
                                         class = "box-body",
                                         style = "padding: 20px;",
                                         uiOutput("featuresummary_run_info"),
                                         uiOutput("featuresummary_colguide"),
                                         # Single <table> (no scrollX); scroll on narrow screens.
                                         div(style = "overflow-x: auto;",
                                           withSpinner(DT::dataTableOutput('dataset_featuresummary')))
                                       )
                                     )
                                   )
                                 )
                               )
  )
  tab_list[["featurecorrelation"]] = tabItem(tabName = "featurecorrelation",

                               # Tab card styling - ONLY for featurecorrelation page
                               tags$style(HTML("
                                   #featurecorrelationtabbox-container {
                                     padding-left: 0 !important;
                                     padding-right: 0 !important;
                                     margin-left: 0 !important;
                                     margin-right: 0 !important;
                                   }
                                   /* Cancel the tabBox wrapper column's 15px gutter on the
                                      card itself, so the rule does not depend on the
                                      wrapper's class name or nesting depth. */
                                   #featurecorrelationtabbox-container .nav-tabs-custom {
                                     background: #EAF5EE;
                                     border: 1px solid #CFE6D6;
                                     border-radius: 8px;
                                     box-shadow: 0 1px 3px rgba(0,0,0,0.06);
                                     margin-left: -15px !important;
                                     margin-right: -15px !important;
                                     width: calc(100% + 30px) !important;
                                     box-sizing: border-box !important;
                                   }
                                   #featurecorrelationtabbox-container .nav-tabs-custom .nav-tabs {
                                     background: #EAF5EE;
                                     border: none;
                                     border-bottom: 1px solid #e5e7eb;
                                     border-radius: 8px 8px 0 0;
                                     padding: 10px 20px 0 20px;
                                     margin: 0 !important;
                                   }
                                   #featurecorrelationtabbox-container .nav-tabs-custom .nav-tabs li {
                                     border-top: none;
                                     margin: 0 0 -1px 0;
                                   }
                                   #featurecorrelationtabbox-container .nav-tabs-custom .nav-tabs li a {
                                     background: transparent;
                                     border: none;
                                     border-bottom: 2px solid transparent;
                                     border-radius: 0;
                                     color: #5C636A;
                                     padding: 8px 0;
                                     margin: 0 28px 0 0;
                                     transition: color 0.2s ease, border-color 0.2s ease;
                                   }
                                   #featurecorrelationtabbox-container .nav-tabs-custom .nav-tabs li a:hover {
                                     background: transparent;
                                     color: #047857;
                                   }
                                   #featurecorrelationtabbox-container .nav-tabs-custom .nav-tabs li.active:hover a,
                                   #featurecorrelationtabbox-container .nav-tabs-custom .nav-tabs li.active a {
                                     background: transparent;
                                     border: none;
                                     border-bottom: 2px solid #10b981;
                                     color: #047857;
                                     font-weight: 600;
                                   }
                                   #featurecorrelationtabbox-container .tab-content {
                                     background: #EAF5EE;
                                     border: none;
                                     border-radius: 0 0 8px 8px;
                                     padding: 20px;
                                     box-shadow: none;
                                     margin-left: 0 !important;
                                     margin-right: 0 !important;
                                   }
                                         /* Step 1 and Step 2 share one height: the row is a                                          flex container, so both columns stretch to the                                          taller one instead of each sizing to its content.                                          Only above md; below it the two columns stack. */                                       @media (min-width: 992px) {                                         #featurecorrelation-main-row {                                           display: flex;                                           flex-wrap: wrap;                                           align-items: stretch;                                         }                                          #featurecorrelation-main-row > .col-md-3 {                                           flex: 0 0 25%;                                           max-width: 25%;                                         }                                          #featurecorrelation-main-row > .col-md-9 {                                           flex: 0 0 75%;                                           max-width: 75%;                                         }                                          /* The results + scatter pair keeps its own line. */                                         #featurecorrelation-main-row > .col-xs-12 {                                           flex: 0 0 100%;                                           max-width: 100%;                                         }                                       }                                        /* Carry the stretched height down to the tab card, or                                          its body would stop at its content and the two                                          boxes would still look unequal. */                                       #featurecorrelationtabbox-container,                                       #featurecorrelationtabbox-container > .col-sm-12,                                       #featurecorrelationtabbox-container .nav-tabs-custom {                                         height: 100%;                                       }                                        #featurecorrelationtabbox-container .nav-tabs-custom {                                         display: flex;                                         flex-direction: column;                                         margin-bottom: 0 !important;                                       }                                        #featurecorrelationtabbox-container .nav-tabs-custom > .tab-content {                                         flex: 1 1 auto;                                       }
                                 ")),

                               # Page hint, then the settings and analysis row
                               div(
                                 class = "se-page-hint",
                                 icon("circle-info"),
                                 tags$span("Hover a tab for details, then click Analyze. Analyses can take a while, so save current results first. Very lowly expressed genes are removed first, so a result may be empty. Click a row in the results table to load that gene pair into the scatter below.")
                               ),
                               fluidRow(id = "featurecorrelation-main-row",

                                 # Step 1: Common Settings(Left column, accounting for 3/12)
                                 div(
                                   class = "col-md-3",
                                   style = "margin-bottom: 10px;",
                                   div(
                                     style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px; height: 100%;",
                                     h4(icon("sliders-h"), "Step 1: Settings", style = "color: #047857; margin-top: 0; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                     withSpinner(uiOutput("FeatureCorrelationClusterResolution.UI"), proxy.height = "10px"),
                                     withSpinner(uiOutput("FeatureCorrelationIdentsSelected.UI"), proxy.height = "10px"),
                                     withSpinner(uiOutput("FeatureCorrelationAssays.UI"), proxy.height = "10px"),
                                     selectInput("correlationmethod", "Correlation Method:", choices = c(pearson = "pearson", spearman = "spearman"))
                                   )
                                 ),

                                 # Step 2: Calculate Correlation (Right column, accounting for 9/12)
                                 div(
                                   class = "col-md-9",
                                   style = "margin-bottom: 10px;",
                                   div(id = "featurecorrelationtabbox-container",
                                     tabBox(
                                       # The title is laid out as its own row above the tabs
                                       # by the shared .nav-tabs > li.header rules.
                                       title = h4(
                                         icon("chart-line"),
                                         "Step 2: Calculate Correlation",
                                         style = "margin: 0; color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"
                                       ),
                                       id = "tabset_featurecorrelation", width = 12,
                                       tabPanel("Top correlated pairs",
                                                div(class = "se-section", style = "max-width: 280px;",
                                                  numericInput("correlationTopN", "Top N gene pairs to return:",
                                                               value = 1000, min = 10, max = 100000, step = 100, width = '100%')
                                                ),
                                                div(style = "text-align: center; margin-top: 25px;",
                                                  actionButton("TopCorrelationAnalysis",
                                                              icon = shiny::icon("magnifying-glass-chart"),
                                                              label = "Analyze",
                                                              class = "btn-primary btn-action")
                                                )),
                                       tabPanel("Correlated with one gene",
                                                div(
                                                  # The tab card already provides the frame, so this panel
                                                  # adds no second fill or border of its own.
                                                  class = "se-section",
                                                  textInput(inputId = "MostCorrelatedAGene", label = "Gene symbol:", width = '100%')
                                                ),
                                                div(style = "text-align: center; margin-top: 25px;",
                                                  actionButton("MostCorrelatedAnalysis",
                                                              icon = shiny::icon("magnifying-glass-chart"),
                                                              label = "Analyze",
                                                              class = "btn-primary btn-action")
                                                )),
                                       tabPanel("All pairs in a gene list",
                                                div(
                                                  # The tab card already provides the frame, so this panel
                                                  # adds no second fill or border of its own.
                                                  class = "se-section",
                                                  textAreaInput(inputId = "CorrelationGeneList", label = "Gene list:", width = '100%', height = '100px', resize = "vertical")
                                                ),
                                                div(style = "text-align: center; margin-top: 25px;",
                                                  actionButton("calculatecorrelation",
                                                              icon = shiny::icon("magnifying-glass-chart"),
                                                              label = "Analyze",
                                                              class = "btn-primary btn-action")
                                                ))
                                     )
                                   )
                                 ),

                                 # Analysis Results
                                 # Analysis Results (1/3) and Scatter of two genes (2/3) share one row.
                                 # Flex instead of Bootstrap floats: the results table is wide, and a flex
                                 # item with min-width: 0 scrolls inside its own card instead of widening
                                 # its column and pushing the scatter onto the next line.
                                 div(
                                   class = "col-xs-12",
                                   style = "margin-bottom: 0;",
                                   div(
                                     class = "se-pair-row",
                                     div(
                                       class = "se-pair-results",
                                         conditionalPanel(
                                           condition = "!output.FeatureCorrelation_ready",
                                           div(class = "se-empty-state",
                                               icon("arrow-down"),
                                               tags$span("Set the options, then click Analyze. Results will appear here."))
                                         ),
                                         conditionalPanel(
                                           condition = "output.FeatureCorrelation_ready",
                                           div(
                                             class = "box se-card",
                                             div(
                                               class = "box-header",
                                               style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
                                               div(
                                                 style = "display: flex; align-items: center; gap: 10px;",
                                                 icon("table", style = "color: #1D4ED8; font-size: 18px;"),
                                                 h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Analysis Results")
                                               )
                                             ),
                                             div(
                                               class = "box-body",
                                               style = "padding: 20px;",
                                               uiOutput("correlation_run_info"),
                                               # Single <table> (no scrollX); scroll on narrow screens.
                                               div(style = "overflow-x: auto;",
                                                 withSpinner(DT::dataTableOutput('dataset_correlation')))
                                             )
                                           )
                                         )
                                     ),
                                     # Scatter of two features: the other half of the correlation loop.
                                     # Outside the ready panel, so a pair can also be typed by hand before
                                     # any correlation has been computed.
                                     div(
                                       class = "se-pair-scatter",
                                         div(
                                           class = "box se-card",
                                           div(
                                             class = "box-header",
                                             style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
                                             div(
                                               style = "display: flex; align-items: center; justify-content: space-between; gap: 10px; flex-wrap: wrap;",
                                               div(
                                                 style = "display: flex; align-items: center; gap: 10px;",
                                                 icon("chart-line", style = "color: #1D4ED8; font-size: 18px;"),
                                                 h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Scatter of two genes")
                                               ),
                                               tags$small(style = "color: #5C636A;",
                                                          "Click a row in the left table to load that gene pair.")
                                             )
                                           ),
                                           div(
                                             class = "box-body",
                                             style = "padding: 20px;",
                                             fluidRow(
                                               div(
                                                 class = "col-md-4",
                                                 style = "margin-bottom: 10px;",
                                                 div(
                                                   style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px; height: 100%;",
                                                   h4(icon("sliders-h"), "Plot Settings",
                                                      style = "color: #047857; margin-top: 0; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                                   textInput("FeatureScatterFeature1", "Feature 1:", width = "100%"),
                                                   textInput("FeatureScatterFeature2", "Feature 2:", width = "100%"),
                                                   withSpinner(uiOutput("FeatureScatterGroupBy.UI"), proxy.height = "10px"),
                                                   sliderInput("FeatureScatterPointSize", "Point size:", min = 0.1, max = 3, value = 1, step = 0.1),
                                                   sliderInput("FeatureScatterHWRatio", "Adjust Height/Width Ratio:", min = 0.1, max = 4, value = 0.7, step = 0.05),
                                                   checkboxInput("FeatureScatterSmooth", "Add a loess fit", value = FALSE)
                                                 )
                                               ),
                                               div(
                                                 class = "col-md-8",
                                                 # height = "auto" is what makes the ratio work: the
                                                 # element then grows with the image the server
                                                 # draws. With a fixed CSS height the image simply
                                                 # overflows and paints over the Download button.
                                                 withSpinner(plotOutput("featurescatter", height = "auto"),
                                                             proxy.height = "480px", hide.ui = FALSE),
                                                 div(style = "text-align: right; margin-top: 8px;",
                                                     downloadButton("downloadfeaturescatter", label = "Download PDF",
                                                                    class = "btn-default btn-action"))
                                               )
                                             )
                                           )
                                         )
                                     )
                                   )
                                 )
                               )
  )
  tab_list[["renameclusters"]] = tabItem(tabName = "renameclusters",
                               div(
                                 class = "se-page-hint",
                                 icon("circle-info"),
                                 tags$span("Rename the levels of one cluster resolution, check the preview, then Update. Download the mapping to reuse the names later.")
                               ),
                               div(id = "renameclusters-main-row", class = "row se-tight-row",
                                 # Rename Clusters Table (Left column, accounting for 9/12)
                                 div(
                                   class = "col-md-9",
                                   div(
                                     class = "box se-card se-card--full",
                                     div(
                                       class = "box-header",
                                       style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
                                       div(
                                         style = "display: flex; align-items: center; gap: 10px;",
                                         icon("table", style = "color: #1D4ED8; font-size: 18px;"),
                                         h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Rename Clusters")
                                       )
                                     ),
                                     div(
                                       class = "box-body",
                                       style = "padding: 20px;",
                                       withSpinner(DT::dataTableOutput('cell_annotation')),
                                       conditionalPanel(
                                         condition = "output.renameclusterscheck_OK",
                                         div(style = "margin-top: 20px;",
                                           plotOutput("renameclusterdimplot")
                                         )
                                       )
                                     )
                                   )
                                 ),

                                 # Settings (Right column, accounting for 3/12)
                                 div(
                                   class = "col-md-3",
                                   div(
                                     style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px; height: 100%;",
                                     h4(icon("sliders-h"), "Settings", style = "color: #047857; margin-top: 0; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                     withSpinner(uiOutput("renameclustersClusterResolution.UI"), proxy.height = "10px"),
                                     withSpinner(uiOutput("renameclustersDimensionReduction.UI"), proxy.height = "10px"),
                                     sliderInput("renameclustersLabelSize", "Preview label size:", min = 1, max = 20, value = 7, step = 0.5),
                                     textInput('renameclustersNewClusterName', 'New column name:', value = "group"),
                                     div(
                                       style = "background: #eff6ff; padding: 10px; border-radius: 4px; margin-top: 15px;",
                                       uiOutput("renameclustersNewClusterNamehints.UI")
                                     ),
                                     div(style = "margin-top: 20px; text-align: center;",
                                       actionButton("renameclustersCheck",
                                                   icon = shiny::icon("check"),
                                                   label = "Check",
                                                   class = "btn-primary btn-action")
                                     ),
                                     conditionalPanel(
                                       condition = "output.renameclusterscheck_OK",
                                       div(style = "margin-top: 15px;",
                                         div(style = "display: flex; flex-wrap: wrap; gap: 10px; justify-content: center;",
                                           actionButton("renameclustersSubmit",
                                                       icon = shiny::icon("arrows-rotate"),
                                                       label = "Update",
                                                       class = "btn-primary btn-action"),
                                           downloadButton("renameclustersDownload",
                                                         "Download",
                                                         icon = shiny::icon("file-arrow-down"),
                                                         class = "btn-default btn-action")
                                         ),
                                         div(
                                           style = "background: #fef3c7; border: 1px solid #f59e0b; padding: 10px; border-radius: 4px; margin-top: 15px;",
                                           p("Tips: Download the cluster name mapping file to save new cluster names permanently.", style = "font-size: 12px; margin: 0; color: #92400e;")
                                         )
                                       )
                                     )
                                   )
                                 )
                               )
  )
  tab_list[["reorderclusters"]] = tabItem(tabName = "reorderclusters",
    div(
      class = "se-page-hint",
      icon("circle-info"),
      tags$span("Drag the levels into the order you want, then Apply. Only the level order changes; no cell is reassigned.")
    ),
    div(id = "reorderclusters-main-row", class = "row se-tight-row",
      # Order preview (Left column, 9/12)
      div(
        class = "col-md-9",
        div(
          class = "box se-card se-card--full",
          div(
            class = "box-header",
            style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
            div(
              style = "display: flex; align-items: center; gap: 10px;",
              icon("sort", style = "color: #1D4ED8; font-size: 18px;"),
              h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Order Preview")
            )
          ),
          div(
            class = "box-body",
            style = "padding: 20px;",
            withSpinner(plotOutput("reorderclustersdimplot", height = "560px")),
            p("Reordering only changes factor levels (legend, axis, split and stack order). No cell is reassigned to another cluster.",
              style = "font-size: 12px; color: #5C636A; margin-top: 10px;")
          )
        )
      ),

      # Settings (Right column, 3/12)
      div(
        class = "col-md-3",
        div(
          style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px; height: 100%;",
          h4(icon("sliders-h"), "Settings",
             style = "color: #047857; margin-top: 0; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),

          withSpinner(uiOutput("reorderclustersClusterResolution.UI"), proxy.height = "10px"),
          withSpinner(uiOutput("reorderclustersDimensionReduction.UI"), proxy.height = "10px"),
          sliderInput("reorderclustersLabelSize", "Preview label size:",
                      min = 1, max = 20, value = 7, step = 0.5),

          withSpinner(uiOutput("reorderclustersOrder.UI"), proxy.height = "10px"),

          div(
            style = "margin-top: 20px; display: flex; flex-wrap: wrap; gap: 10px; justify-content: center;",
            actionButton("reorderclustersApply",
                         icon = shiny::icon("check"),
                         label = "Apply New Order",
                         class = "btn-primary btn-action"),
            actionButton("reorderclustersReset",
                         icon = shiny::icon("arrows-rotate"),
                         label = "Reset",
                         class = "btn-warning btn-action",
                         style = "padding: 10px 20px; border-radius: 8px; font-weight: 600;")
          ),

          div(
            style = "background: #fef3c7; border: 1px solid #f59e0b; padding: 10px; border-radius: 4px; margin-top: 15px;",
            p("Tips: drag the levels into the desired order, then click Apply. This updates the selected metadata column in place and changes only the factor level order, not the cluster assignment of any cell.",
              style = "font-size: 12px; margin: 0; color: #92400e;")
          )
        )
      )
    )
  )
  tab_list[["clustercolors"]] = tabItem(tabName = "clustercolors",
    div(
      class = "se-page-hint",
      icon("circle-info"),
      tags$span("Choose a resolution, set the colors, then Submit. Saved colors are used by every plot that colors cells by cluster.")
    ),
    div(id = "clustercolors-main-row", class = "row se-tight-row",

      # Settings
      div(
        class = "col-md-4",
        style = "margin-bottom: 10px;",
        div(
          style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px; height: 100%;",
          h4(icon("palette"), "Settings", style = "color: #047857; margin-top: 0; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),

          h5(icon("layer-group"), "Step 1: Cluster resolution",
             style = "color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
          withSpinner(uiOutput("ClusterColorsResolution.UI"), proxy.height = "10px"),

          hr(),
          h5(icon("palette"), "Step 2: Colors",
             style = "color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
          # flex-wrap + min-width:0 let the row shrink with the box: on a
          # narrow page the Apply button drops below the select instead of
          # being pushed outside the Settings box.
          div(style = "display: flex; flex-wrap: wrap; gap: 10px; align-items: flex-end;",
            div(style = "flex: 1 1 150px; min-width: 0;",
                selectInput("ClusterColorPalette", "Palette:",
                            choices = color_choice_vector, selected = "default",
                            width = "100%")),
            div(style = "flex: 0 0 auto;",
                actionButton("ClusterColorApplyPalette", "Apply",
                             icon = icon("wand-magic-sparkles"), class = "btn-primary btn-action-sm",
                             style = "margin-bottom: 15px; border-radius: 6px;"))
          ),
          div(style = "max-height: 320px; overflow-y: auto; padding-right: 4px;",
            uiOutput("ClusterColorPickers.UI")),
          checkboxInput("ClusterColorShowLabels", "Show cluster labels in preview", TRUE),
          conditionalPanel(
            condition = "input.ClusterColorShowLabels == true",
            sliderInput("ClusterColorLabelSize", "Label size:", min = 1, max = 20,
                        value = 7, step = 0.5)
          ),

          hr(),
          h5(icon("floppy-disk"), "Step 3: Save",
             style = "color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
          div(style = "display: flex; flex-wrap: wrap; gap: 8px;",
            actionButton("ClusterColorSubmit", "Submit", icon = icon("check"),
                         class = "btn-primary btn-action",
                         style = "flex: 1 1 110px; padding: 10px; border-radius: 8px; font-weight: 600;"),
            actionButton("ClusterColorReset", "Reset", icon = icon("arrows-rotate"),
                         class = "btn-warning btn-action",
                         style = "flex: 1 1 110px; padding: 10px; border-radius: 8px; font-weight: 600;")
          ),
          div(style = "margin-top: 8px;",
            actionLink("ClusterColorClearSaved", "Remove saved colors for this resolution",
                       style = "color: #B42318; font-size: 12px;")),
          div(style = "margin-top: 8px;", textOutput("ClusterColorStatus")),

          hr(),
          downloadButton("download_cluster_colors", "Export colors (CSV)",
                         class = "btn-default btn-action",
                         style = "width: 100%; padding: 10px; border-radius: 8px; font-weight: 600;"),
          div(style = "margin-top: 10px;",
            fileInput("ClusterColorImportFile", "Import colors (CSV)",
                      accept = ".csv", buttonLabel = "Browse...",
                      placeholder = "Two columns: cluster,color")),
          p("CSV format: two columns named cluster and color (hex, e.g. #E41A1C).",
            style = "font-size: 11px; color: #5C636A; margin: 0;")
        )
      ),

      # Preview
      div(
        class = "col-md-8",
        style = "margin-bottom: 10px;",
        div(
          class = "box se-card",
          div(
            class = "box-header",
            style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
            div(
              style = "display: flex; align-items: center; gap: 10px;",
              icon("image", style = "color: #1D4ED8; font-size: 18px;"),
              h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Preview")
            )
          ),
          div(
            class = "box-body",
            style = "padding: 20px;",
            # Same pattern as the Cluster Cells preview: the embedding used for the
            # preview can be switched without touching the colour assignment.
            div(style = "display: flex; align-items: center; gap: 10px; margin-bottom: 8px;",
              uiOutput("ClusterColorsPreviewReduction.UI")),
            withSpinner(plotOutput("clustercolors_preview", height = "520px")),
            p("Colors are applied to Dim Reduction Plot, Violin Plot (un-split and side-by-side split), Cell Percentage Plot, Ridge Plot (colored by cluster), the Heatmap Cell Level group bar and the Average Heatmap annotation bar. Split violins use the colors saved for the Split by variable.",
              style = "font-size: 12px; color: #5C636A; margin-top: 10px;")
          )
        )
      )
    )
  )

  tab_list[["geneclusters"]] = tabItem(tabName = "geneclusters",
    div(
      class = "se-page-hint",
      icon("circle-info"),
      tags$span("Pick a gene or metadata column, generate the histogram, choose cutoffs, then Check and Submit to add the annotation.")
    ),
    div(class = "row se-tight-row",
      box(title = "Gene Expression Histogram",
        plotOutput("geneclusters_histogram"),
        div(style = "display:inline-block; float:right",
            downloadButton("geneclustersHistogramDownload", label = "Download PDF",
                           class = "btn-default btn-action")),
        width = 9, height = 560, status = "primary", collapsible = TRUE, solidHeader = TRUE),
      box(title = div(
            icon("sliders-h"),
            strong(" Plot Settings"),
            style = "display: flex; align-items: center; gap: 8px; color: white;"
          ),
          solidHeader = TRUE, status = "primary", width = 3, height = 560,
        textInput("geneclustersGeneSymbol", "Gene Symbol or Metadata Column:", value = "", width = '100%'),
        div(
          style = "background-color: #e9ecef; border: 1px solid #3b82f6; padding: 5px; border-radius: 4px; margin-top: 5px; margin-bottom: 10px;",
          uiOutput("geneclusters_hints.UI")
        ),
        withSpinner(uiOutput("GeneclustersAssays.UI"), proxy.height = "10px"),
        withSpinner(uiOutput("geneclustersAssaySlots.UI"), proxy.height = "10px"),
        div(style = "margin-top: 12px;",
          numericInput("geneclustersBins", "Histogram bins:", value = 50,
                       min = 5, max = 500, step = 5, width = '100%'),
          selectInput("geneclustersYAxis", "Y axis scale:",
                      choices = list(
                        "Linear" = c("Cell count (default)" = "linear"),
                        "Non-linear" = c("Square root" = "sqrt",
                                         "Log (pseudo-log)" = "pseudo_log")),
                      selected = "linear", width = '100%')
        ),
        div(style = "margin-top: 15px;",
          actionButton("geneclustersPlotHistogram", label = "Generate Histogram",
            icon = icon("chart-bar"), class = "btn-primary btn-action",
            style = "width: 100%; padding: 10px; border-radius: 6px; font-weight: 600;")
        )
      )
    ),
    conditionalPanel(
      condition = "output.geneclusters_histogram_ready",
      fluidRow(
        div(class = "col-xs-12",
          style = "margin-top: 15px;",
          div(class = "box", style = "background: white; border: 2px solid #f59e0b; border-radius: 8px;",
            div(class = "box-body", style = "padding: 20px;",
              textInput("geneclustersCutoffs", "Cutoff values (comma-separated, e.g. 0.5, 1.0, 2.0):",
                value = "", width = "100%"),
              div(style = "margin-top: 10px;",
                actionButton("geneclustersApplyCutoffs", label = "Apply Cutoffs",
                  icon = icon("cut"), class = "btn-warning btn-action",
                  style = "padding: 10px 30px; border-radius: 6px; font-weight: 600;")
              )
            )
          )
        )
      )
    ),
    # Placeholder only once the cutoffs panel is available (histogram done) but
    # before the classification table exists.
    conditionalPanel(
      condition = "output.geneclusters_histogram_ready && !output.geneclusters_table_ready",
      div(class = "se-empty-state",
          icon("arrow-down"),
          tags$span("Enter cutoff values above and click Apply Cutoffs. The classification table will appear here."))
    ),
    conditionalPanel(
      condition = "output.geneclusters_table_ready",
      div(class = "row se-tight-row", style = "margin-top: 15px;",
        div(class = "col-md-9",
          div(class = "box se-card se-card--flat",
            div(class = "box-header", style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
              h4(icon("table"), "Classification Table", style = "color: #1D4ED8; font-weight: 600; margin: 0;")
            ),
            div(class = "box-body", style = "padding: 20px;",
              withSpinner(DT::dataTableOutput('geneclusters_table'))
            )
          )
        ),
        div(class = "col-md-3",
          div(style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px;",
            h4(icon("check"), "Actions", style = "color: #047857; margin-top: 0; margin-bottom: 15px; font-weight: 600;"),
            uiOutput("geneclustersColumnName.UI"),
            div(style = "margin-bottom: 15px;",
              actionButton("geneclustersCheck", label = "Check", icon = icon("check"),
                class = "btn-primary btn-action", style = "width: 100%; padding: 10px; border-radius: 6px; font-weight: 600;")
            ),
            actionButton("geneclustersSubmit", label = "Submit", icon = icon("upload"),
              class = "btn-primary btn-action", style = "width: 100%; padding: 10px; border-radius: 6px; font-weight: 600;"),
            div(style = "margin-top: 15px;",
              downloadButton("geneclustersDownload", "Download Mapping", icon = icon("file-arrow-down"),
                class = "btn-default btn-action", style = "width: 100%; padding: 10px; border-radius: 6px; font-weight: 600;")
            ),
            div(style = "background: #fef3c7; border: 1px solid #f59e0b; padding: 10px; border-radius: 4px; margin-top: 15px;",
              p("Tips: Click 'Check' to preview, then 'Submit' to add or replace the annotation.", style = "font-size: 12px; margin: 0; color: #92400e;")
            )
          )
        )
      )
    )
  )
  tab_list[["addmodulescore"]] = tabItem(tabName = "addmodulescore",
    div(
      class = "se-page-hint",
      icon("circle-info"),
      tags$span("Paste a gene set, click Check Genes, then name the score and compute it.")
    ),
    fluidRow(
      div(class = "col-sm-12",
        div(class = "box se-card se-card--config",
          div(class = "box-header", style = "padding: 14px 20px;",
            div(style = "display: flex; align-items: center; gap: 10px;",
              icon("calculator", style = "color: #1D4ED8; font-size: 18px;"),
              h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Module Score")
            )
          ),
          div(class = "box-body", style = "padding: 20px;",
            textAreaInput("ModuleScoreFeatures", "Gene Symbols:",
              value = "", height = '100px', resize = "vertical",
              placeholder = "Paste gene symbols, one per line or comma-separated"),
            withSpinner(uiOutput("ModuleScoreAssays.UI"), proxy.height = "10px"),
            div(style = "margin-top: 15px;",
              actionButton("ModuleScoreCheckGenes", label = "Check Genes",
                icon = icon("check"), class = "btn-primary btn-action",
                style = modulescore_action_button_style)
            ),
            hr(),
            uiOutput("ModuleScoreName.UI"),
            uiOutput("ModuleScoreSubmit.UI")
          )
        )
      )
    )
  )
  tab_list[["clustercells"]] = tabItem(tabName = "clustercells",
    div(
      class = "se-page-hint",
      icon("circle-info"),
      tags$span("Choose a reduction and parameters, then Compute. Nothing is written to the object until you click Save.")
    ),
    div(class = "row se-tight-row",
      div(
        class = "col-md-9",
        div(
          class = "box se-card se-card--full",
          div(
            class = "box-header",
            style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
            div(
              style = "display: flex; align-items: center; gap: 10px;",
              icon("image", style = "color: #1D4ED8; font-size: 18px;"),
              h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Cluster Preview")
            )
          ),
          div(
            class = "box-body",
            style = "padding: 20px;",
            conditionalPanel(
              condition = "!output.ClusterCells_ready",
              div(class = "se-empty-state",
                  icon("arrow-down"),
                  tags$span("Set the parameters on the right and click Compute. The preview appears here."))
            ),
            conditionalPanel(
              condition = "output.ClusterCells_ready",
              uiOutput("ClusterCells_run_info"),
              # Plot the same clusters on any other embedding after Compute.
              div(style = "display: flex; align-items: center; gap: 10px; margin-bottom: 8px;",
                uiOutput("ClusterCellsPreviewReduction.UI")
              ),
              withSpinner(plotOutput("ClusterCellsPreview", height = "520px")),
              DT::dataTableOutput("ClusterCellsSummary"),
              div(style = "text-align: right; margin-top: 10px;",
                downloadButton("ClusterCellsDownload", "Download mapping (CSV)", class = "btn-default btn-action"))
            )
          )
        )
      ),
      div(
        class = "col-md-3",
        div(
          style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px; height: 100%;",
          h4(icon("sliders-h"), "Settings", style = "color: #047857; margin-top: 0; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),

          h5(icon("database"), "Data", style = "color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
          withSpinner(uiOutput("ClusterCellsReduction.UI"), proxy.height = "10px"),
          withSpinner(uiOutput("ClusterCellsDims.UI"), proxy.height = "10px"),
          withSpinner(uiOutput("ClusterCellsAssay.UI"), proxy.height = "10px"),

          hr(),
          h5(icon("layer-group"), "Graph", style = "color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
          numericInput("ClusterCellsK", "Neighbors (k.param):", value = 20, min = 2, step = 1, width = "100%"),
          numericInput("ClusterCellsPrune", "Prune SNN (prune.SNN):", value = 0.0667, min = 0, max = 1, step = 0.01, width = "100%"),
          selectInput("ClusterCellsNNMethod", "Neighbor method:",
                      choices = c("annoy" = "annoy", "rann" = "rann"), width = "100%"),
          selectInput("ClusterCellsMetric", "Distance metric:",
                      choices = c("euclidean" = "euclidean", "cosine" = "cosine", "manhattan" = "manhattan"), width = "100%"),
          numericInput("ClusterCellsTrees", "Trees (annoy):", value = 50, min = 10, max = 200, step = 10, width = "100%"),

          hr(),
          h5(icon("chart-line"), "Clustering", style = "color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
          numericInput("ClusterCellsResolution", "Resolution:", value = 0.8, min = 0.01, max = 10, step = 0.1, width = "100%"),
          selectInput("ClusterCellsAlgorithm", "Algorithm:",
                      choices = c("1 - Louvain" = "1", "2 - Louvain refined" = "2",
                                  "3 - SLM" = "3", "4 - Leiden (needs leidenalg)" = "4"),
                      width = "100%"),
          numericInput("ClusterCellsSeed", "Random seed:", value = 0, min = 0, step = 1, width = "100%"),
          checkboxInput("ClusterCellsShowLabel", "Show cluster labels in preview", TRUE),

          hr(),
          h5(icon("tag"), "Output", style = "color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
          textInput("ClusterCellsName", "New metadata column:", value = "",
                    placeholder = "auto: assay_snn_res.<resolution>", width = "100%"),

          div(style = "text-align: center; margin-top: 15px;",
            actionButton("ClusterCellsCompute", "Compute",
                         icon = icon("play"),
                         class = "btn-primary btn-action")
          ),
          conditionalPanel(
            condition = "output.ClusterCells_ready",
            div(style = "text-align: center; margin-top: 10px;",
              actionButton("ClusterCellsSave", "Save to object",
                           icon = icon("check"),
                           class = "btn-primary btn-action",
                           style = "padding: 10px 20px; border-radius: 8px; font-weight: 600;")
            )
          )
        )
      )
    )
  )
  tab_list[["combinedclusters"]] = tabItem(tabName = "combinedclusters",
    div(
      class = "se-page-hint",
      icon("circle-info"),
      tags$span("Join two cluster resolutions with a connector, generate the table, then name and submit the new grouping.")
    ),
    div(class = "row se-tight-row",
      box(title = "Combination Table",
        conditionalPanel(
          condition = "!output.combinedclusters_ready",
          div(class = "se-empty-state",
              icon("arrow-down"),
              tags$span("Choose two resolutions and a connector on the right, then click Generate. The table will appear here."))
        ),
        conditionalPanel(
          condition = "output.combinedclusters_ready",
          withSpinner(DT::dataTableOutput('combinedclusters_table'))
        ),
        width = 9, status = "primary", collapsible = TRUE, solidHeader = TRUE),
      box(title = div(
            icon("sliders-h"),
            strong(" Plot Settings"),
            style = "display: flex; align-items: center; gap: 8px; color: white;"
          ),
          solidHeader = TRUE, status = "primary", width = 3,
        withSpinner(uiOutput("CombinedClusterResolution.UI"), proxy.height = "10px"),
        withSpinner(uiOutput("CombinedClusterResolutionSecond.UI"), proxy.height = "10px"),
        selectInput("CombinedClusterConnector", "Connector:",
          choices = c("-" = "-", "+" = "+", "_" = "_"), selected = "_"),
        div(style = "margin-top: 15px;",
          actionButton("combinedclustersGenerate", label = "Generate",
            icon = icon("table"), class = "btn-primary btn-action",
            style = "width: 100%; padding: 10px; border-radius: 6px; font-weight: 600;")
        ),
        hr(),
        uiOutput("combinedclustersName.UI"),
        uiOutput("combinedclustersSubmit.UI")
      )
    )
  )
  tab_list[["featuresdf"]] = tabItem(tabName = "featuresdf",
                               div(
                                 class = "se-page-hint",
                                 icon("circle-info"),
                                 tags$span("Look up genes across assays. The table is read-only; use the search box to filter it.")
                               ),
                               fluidRow(id = "featuresdf-main-row",
                                 div(
                                   class = "col-xs-12",
                                   div(
                                     class = "box se-card se-card--inspect",
                                     div(
                                       class = "box-header",
                                       style = "padding: 14px 20px; border-bottom: 2px solid #10b981;",
                                       div(
                                         style = "display: flex; align-items: center; gap: 10px;",
                                         icon("search", style = "color: #047857; font-size: 18px;"),
                                         h4(style = "margin: 0; color: #047857; font-weight: 600;", "Search Features")
                                       )
                                     ),
                                     div(
                                       class = "box-body",
                                       style = "padding: 20px;",
                                       withSpinner(uiOutput("FeaturesDataframeAssays.UI"), proxy.height = "10px"),
                                       div(
                                         class = "se-dt-wrap",
                                         withSpinner(DT::dataTableOutput('dataset_features'))
                                       )
                                     )
                                   )
                                 )
                               )
  )
  tab_list[["cellmetadata"]] = tabItem(tabName = "cellmetadata",
                               div(
                                 class = "se-page-hint",
                                 icon("circle-info"),
                                 tags$span("Browse the cell-level metadata of the current object and download it as a CSV.")
                               ),
                               fluidRow(id = "cellmetadata-main-row",
                                 div(
                                   class = "col-xs-12",
                                   div(
                                     class = "box se-card se-card--inspect",
                                     div(
                                       class = "box-header",
                                       style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
                                       div(
                                         style = "display: flex; align-items: center; gap: 10px;",
                                         icon("table", style = "color: #1D4ED8; font-size: 18px;"),
                                         h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Cell Metadata")
                                       )
                                     ),
                                     div(
                                       class = "box-body",
                                       style = "padding: 20px;",
                                       withSpinner(tagList(
                                         downloadButton("download_meta_data", "Download", class = "meta-download-btn"),
                                         DT::dataTableOutput('dataset_meta')
                                       ))
                                     )
                                   )
                                 )
                               )
  )
  tab_list[["objectstructure"]] = tabItem(tabName = "objectstructure",
                               div(
                                 class = "se-page-hint",
                                 icon("circle-info"),
                                 tags$span("Inspect the slots of the Seurat object. Increase the depth to print nested slots.")
                               ),
                               fluidRow(id = "objectstructure-main-row",
                                 div(
                                   class = "col-xs-12",
                                   div(
                                     class = "box se-card se-card--inspect",
                                     div(
                                       class = "box-header",
                                       style = "padding: 14px 20px; border-bottom: 2px solid #8b5cf6;",
                                       div(
                                         style = "display: flex; align-items: center; gap: 10px;",
                                         icon("code", style = "color: #6D28D9; font-size: 18px;"),
                                         h4(style = "margin: 0; color: #6D28D9; font-weight: 600;", "Structure of Seurat Object")
                                       )
                                     ),
                                     div(
                                       class = "box-body",
                                       style = "padding: 20px;",
                                       div(
                                         style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px; margin-bottom: 20px;",
                                         h4(icon("sliders-h"), "Display Settings", style = "color: #6D28D9; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
                                         sliderInput("ObjectStrutureLevel", label = "Structure Depth:", min = 1, max = 10, value = 3)
                                       ),
                                       withSpinner(verbatimTextOutput("object_structure"))
                                     )
                                   )
                                 )
                               )
  )
  # Object export. Can be turned off for multi-user deployments with
  # options(SeuratExplorerEnableObjectExport = FALSE).
  if (isTRUE(getOption("SeuratExplorerEnableObjectExport", TRUE))) {
    tab_list[["exportdata"]] = tabItem(tabName = "exportdata",
      div(
        class = "se-page-hint",
        icon("circle-info"),
        tags$span("Exports the in-session object with the metadata added here; the file on disk is never modified. A large object takes a while and the page stays unresponsive until the download starts.")
      ),
      # The shared tight-row class keeps this seam identical to the other
      # two-column pages (8px instead of Bootstrap's 30px gutter at md and up).
      div(id = "exportdata-main-row", class = "row se-tight-row",

        # Settings
        div(
          class = "col-md-4",
          style = "margin-bottom: 10px;",
          div(
            style = "background: #EAF5EE; border: 1px solid #CFE6D6; padding: 14px 20px 20px; border-radius: 8px; height: 100%;",
            h4(icon("sliders-h"), "Settings", style = "color: #047857; margin-top: 0; margin-bottom: 15px; font-weight: 600; display: flex; align-items: center; gap: 8px;"),

            h5(icon("filter"), "Step 1: Filter Cells (optional)",
               style = "color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
            p("Cells matching ALL conditions are kept. Two rows on the same column are intersected.",
              style = "color: #5C636A; font-size: 12px; margin-bottom: 10px;"),
            withSpinner(uiOutput("ExportFilterRows.UI"), proxy.height = "10px"),
            uiOutput("ExportAddFilter.UI"),
            checkboxInput("ExportKeepNA", "Keep cells with NA in a filter column", FALSE),

            hr(),
            h5(icon("file-arrow-down"), "Step 2: Output format",
               style = "color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
            radioButtons("ExportFormat", NULL,
                         choices = c("qs2 (QSZ compression)" = "qs2", "rds (R data)" = "rds"),
                         selected = "qs2", inline = TRUE),
            conditionalPanel(
              condition = "input.ExportFormat == 'rds'",
              selectInput("ExportRdsCompress", "Compression:",
                          choices = c("gzip (default)" = "gzip",
                                      "xz (smallest, slowest)" = "xz",
                                      "none (fastest, largest)" = "none"),
                          selected = "gzip")
            ),
            conditionalPanel(
              condition = "input.ExportFormat == 'qs2'",
              selectInput("ExportQsLevel", "Compression level:",
                          choices = c("3 (smallest, default)" = "3", "2 (balanced)" = "2",
                                      "1 (fastest)" = "1", "0 (none)" = "0"),
                          selected = "3")
            ),

            hr(),
            h5(icon("cogs"), "Step 3: Options",
               style = "color: #047857; font-weight: 600; display: flex; align-items: center; gap: 8px;"),
            checkboxInput("ExportDropScaleData", "Drop scale.data (smaller file)", FALSE),
            checkboxInput("ExportDroplevels", "Drop empty factor levels", FALSE),
            checkboxInput("ExportWriteProvenance", "Record export parameters in obj@misc", TRUE),

            div(style = "margin-top: 15px;",
              actionButton("ExportResetFilters", "Reset filters",
                           icon = icon("arrows-rotate"), class = "btn-warning btn-action",
                           style = "width: 100%; padding: 10px; border-radius: 8px; font-weight: 600;")),
            div(style = "margin-top: 15px;", uiOutput("ExportDownload.UI"))
          )
        ),

        # Preview
        div(
          class = "col-md-8",
          style = "margin-bottom: 10px;",
          div(
            class = "box se-card",
            div(
              class = "box-header",
              style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
              div(
                style = "display: flex; align-items: center; gap: 10px;",
                icon("table", style = "color: #1D4ED8; font-size: 18px;"),
                h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Export Preview")
              )
            ),
            div(
              class = "box-body",
              style = "padding: 20px;",
              uiOutput("ExportSummary.UI"),
              hr(),
              div(style = "max-width: 320px;", withSpinner(uiOutput("ExportPreviewGroup.UI"))),
              withSpinner(DT::dataTableOutput("export_preview_table"))
            )
          )
        )
      )
    )
  }

  tab_list[["about"]] = tabItem(tabName = "about",
                                fluidRow(
                                  box(title = "About Seurat Explorer", solidHeader = TRUE, status = "primary", width = 12,
                                      withSpinner(uiOutput("about_page")))
                                )
  )
  return(tab_list)
}


#' Shared global styles
#'
#' The style block used by both SeuratExplorer and SeuratExplorerServer, so the
#' two apps cannot drift apart.
#'
#' @return A `tags$head` object holding the shared styles.
#' @export
explorer_global_css <- function() {
      tags$head(
        tags$style(HTML("
          /* Global font optimization */
          body {
            font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif;
          }

          /* Keep the document's vertical scrollbar slot permanently reserved.
             The document (html) is the real scroll container: AdminLTE's
             app.js sets the heights of body, html and .wrapper to auto, so
             `.wrapper` never scrolls itself and a gutter reserved on it would
             only take 15px away from every page. A permanent root slot keeps
             the page width constant whether or not the scrollbar thumb is
             shown, so auto-sized plots cannot feed a scrollbar shift back
             into their measured width and short / tall pages line up. */
          html {
            overflow-y: scroll;
            scrollbar-gutter: stable;
          }

          /* Make html the ONLY vertical scroll container. AdminLTE gives both
             body and .wrapper `overflow-y: auto`; on any page whose content
             is shorter than the minimum height (content-wrapper min-height =
             max(window - header, sidebar height), set by AdminLTE's fix()),
             the absolutely positioned .main-sidebar sticks out ~10px below
             .wrapper, so .wrapper (and then body) grew a second scrollbar
             with an almost full-height thumb next to the document scrollbar.
             `overflow-x: clip` keeps wide content from widening the page and,
             unlike `hidden`, lets `overflow-y: visible` stay visible, so the
             10px sidebar overhang simply becomes part of the document scroll
             instead of creating a nested scroll container. */
          html body {
            overflow-x: clip;
            overflow-y: visible;
          }

          html .wrapper {
            overflow-x: clip;
            overflow-y: visible;
          }

          /* Bootstrap's modal scrollbar compensation assumes body owns the
             vertical scrollbar: it compares document.body.clientWidth with
             window.innerWidth and, when the modal opens, writes an inline
             padding-right (the scrollbar width) on body and fixed navbars.
             Here the permanent scrollbar belongs to html (overflow-y: scroll +
             scrollbar-gutter: stable) and does not disappear when a modal
             opens, so that compensation only shifts the page left and leaves
             an empty gutter next to the real scrollbar that looks like a
             second scrollbar slot. Neutralise it while a modal is open. */
          html body.modal-open {
            padding-right: 0 !important;
          }

          html body.modal-open .navbar-fixed-top,
          html body.modal-open .navbar-fixed-bottom {
            padding-right: 0 !important;
          }

          /* Sidebar menu: compact spacing */
          .sidebar-menu .treeview-menu li a {
            white-space: nowrap;
            padding: 4px 5px 4px 12px !important;
          }

          /* Panels sit at one fixed depth. A pointer passing over the page is
             not a state change, so the card does not lift on hover. */
          .box {
            border-radius: 6px;
            box-shadow: 0 1px 3px rgba(0,0,0,0.1);
          }

          .box.box-solid .box-title {
            font-weight: 600;
          }

          /* One heading inset for every card header, including the
             shinydashboard boxes whose default is 10px. Inline headers already
             use 14px; this brings the rest in line. */
          .box > .box-header {
            padding-top: 14px;
          }

          /* Result cards. The same surface, edge and shadow used to be written
             inline on every results panel, so a colour change meant editing a
             dozen strings. One class keeps them identical and leaves the value
             in a single place. */
          .se-card {
            /* Results and previews: a pale blue keeps them in the brand family
               without colouring the data itself (plots and tables stay white).
               The tint is low-chroma, so text contrast is unaffected. */
            background: #E9F2FB;
            border: 1px solid #D2E2F4;
            border-radius: 8px;
            box-shadow: 0 1px 3px rgba(0, 0, 0, 0.06);
          }

          /* The header edge was a 2px accent colour inline on every card; the
             card's own edge now carries the separation. */
          .se-card > .box-header {
            border-bottom: 1px solid #e5e7eb !important;
          }

          .se-card--full {
            height: 100%;
          }

          /* The same card without the drop shadow, for a card that already
             sits inside a shaded container. */
          .se-card--flat {
            box-shadow: none;
          }

          /* Card taxonomy by role, not by page: green marks a panel the user
             configures, pale blue marks computed output, warm grey marks
             read-only source data. All three stay low-chroma, so body text
             contrast is unchanged. */
          .se-card--config {
            /* Desaturated sage, not a status green: the tint marks a panel you
               configure, while #047857 stays reserved for success. */
            background: #EAF5EE;
            border-color: #CFE6D6;
          }

          .se-card--inspect {
            background: #F3EFE7;
            border-color: #E1DACB;
          }
          /* Result tables. DataTables' autoWidth = TRUE writes a pixel width
             taken from the cell contents, so a narrow table was sized to its
             text (centred in the card instead of spanning it) and a wide one
             grew past the card and covered the External Links panel. The
             result tables now render with autoWidth = FALSE, which gives the
             table 100% of its container; the wrapper is the only element
             allowed to scroll, so a table can never widen its card. */
          .se-dt-wrap {
            width: 100%;
            max-width: 100%;
            overflow-x: auto;
          }

          .se-dt-wrap .dataTables_wrapper {
            width: 100%;
          }

          .se-dt-wrap table.dataTable {
            width: 100% !important;
            margin-left: 0;
            margin-right: 0;
          }

          /* Long unbroken tokens (gene ids, comparison names) wrap instead of
             pushing a column past the card edge. */
          .se-dt-wrap table.dataTable th,
          .se-dt-wrap table.dataTable td {
            white-space: normal;
            overflow-wrap: break-word;
          }

          /* Cell Metadata toolbar: the Shiny Download button is moved into
             the DataTables button bar next to the built-in Copy button.
             Lay the two out in one flex row with a small gap and restyle the
             download link to match the DataTables .dt-button look instead of
             the larger Bootstrap/app action-button style. */
          #dataset_meta div.dt-buttons {
            display: inline-flex;
            align-items: center;
            gap: 8px;
          }

          #dataset_meta div.dt-buttons > .dt-button {
            margin: 0 !important;
          }

          #download_meta_data.meta-download-btn {
            display: inline-block !important;
            box-sizing: border-box !important;
            margin: 0 !important;
            padding: 0.5em 1em !important;
            border: 1px solid rgba(0, 0, 0, 0.3) !important;
            border-radius: 2px !important;
            background-color: rgba(0, 0, 0, 0.1) !important;
            background-image: linear-gradient(to bottom, rgba(230, 230, 230, 0.1) 0%, rgba(0, 0, 0, 0.1) 100%) !important;
            color: inherit !important;
            font-family: inherit !important;
            font-size: 0.88em !important;
            font-weight: 400 !important;
            line-height: 1.6em !important;
            white-space: nowrap;
            text-decoration: none !important;
            box-shadow: none !important;
            cursor: pointer;
          }

          #download_meta_data.meta-download-btn:hover,
          #download_meta_data.meta-download-btn:focus,
          #download_meta_data.meta-download-btn:active {
            border-color: #666 !important;
            background-color: rgba(0, 0, 0, 0.1) !important;
            background-image: linear-gradient(to bottom, rgba(153, 153, 153, 0.1) 0%, rgba(0, 0, 0, 0.1) 100%) !important;
            color: inherit !important;
            text-decoration: none !important;
            box-shadow: none !important;
          }

          #download_meta_data.meta-download-btn:focus {
            outline: 2px solid rgb(53, 132, 228) !important;
            outline-offset: 0 !important;
          }

          /* One result card holds the three analyses as tabs. */
          .se-res-tabs .nav-tabs {
            border-bottom: 1px solid #D2E2F4;
            margin-bottom: 16px;
          }

          .se-res-tabs .nav-tabs > li > a {
            border: 0;
            border-bottom: 2px solid transparent;
            border-radius: 0;
            background: transparent;
            color: #5C636A;
            padding: 8px 0;
            margin-right: 26px;
          }

          .se-res-tabs .nav-tabs > li > a:hover,
          .se-res-tabs .nav-tabs > li > a:focus {
            background: transparent;
            border-bottom-color: #bfdbfe;
            color: #1D4ED8;
          }

          .se-res-tabs .nav-tabs > li.active > a,
          .se-res-tabs .nav-tabs > li > a.active,
          .se-res-tabs .nav-tabs > li.active > a:hover,
          .se-res-tabs .nav-tabs > li > a.active:hover,
          .se-res-tabs .nav-tabs > li.active > a:focus,
          .se-res-tabs .nav-tabs > li > a.active:focus {
            border: 0;
            border-bottom: 2px solid #1D4ED8;
            background: transparent;
            color: #1D4ED8;
            font-weight: 600;
          }

          /* Row count next to a tab label; empty until that analysis has run. */
          .se-res-tabs .nav-tabs > li > a span {
            color: #64748b;
            font-weight: 500;
          }

          .se-res-tabs .tab-content {
            padding: 0;
          }

           /* External Links as one inline toolbar under the result table. It is
              always present and never changes the table width, so selecting a
              row or switching species cannot re-lay-out the table above it. */
           .se-links-bar {
             display: flex;
             align-items: flex-end;
             flex-wrap: wrap;
             gap: 14px;
             margin-top: 14px;
             padding-top: 12px;
             border-top: 1px solid #D2E2F4;
             min-height: 74px;
           }

           .se-links-bar .form-group {
             margin-bottom: 0;
           }

           .se-links-bar .se-links-field > label {
             font-size: 12px;
             color: #5C636A;
             margin-bottom: 2px;
           }

           .se-links-body {
             flex: 1 1 320px;
             min-width: 0;
             min-height: 34px;
           }

           .se-links-row {
             display: flex;
             align-items: center;
             flex-wrap: wrap;
             gap: 8px;
             min-height: 34px;
           }

           .se-links-gene {
             color: #374151;
             margin-right: 4px;
           }

           /* Row count under the comparison filter: keeps a filtered table from
              being mistaken for the whole result. */
           .se-rows-note {
             font-size: 12px;
             color: #64748b;
             margin: 0 0 8px 0;
           }

           .se-links-hint {
             color: #64748b;
             font-size: 13px;
           }

           .se-links-bar .se-link-btn.btn {
             padding: 3px 10px;
             font-size: 12.5px;
           }

          /* Optimize button style */
          .btn {
            border-radius: 6px;
            font-weight: 500;
            transition: background-color 0.15s ease, border-color 0.15s ease,
                        color 0.15s ease, box-shadow 0.15s ease;
          }

          /* A button shows hover through its fill, not by lifting off the page.
             Disabled controls have to read as inert at a glance. */
          .btn[disabled],
          .btn.disabled,
          fieldset[disabled] .btn {
            opacity: 0.65;
            box-shadow: none !important;
            cursor: not-allowed;
          }

          .btn-primary[disabled],
          .btn-primary.disabled {
            background-color: #cfd8e3 !important;
            border-color: #cfd8e3 !important;
            color: #475569 !important;
          }

          .btn-primary[disabled] .action-label,
          .btn-primary.disabled .action-label {
            color: #475569 !important;
          }

          /* One primary action style on every analysis page: same fill (the
             global primary), same height and radius. The section colour stays
             on the surrounding card instead of moving onto the button. */
          /* !important is deliberate: many buttons still carry an inline
             padding/radius/gradient. The class wins on those presentational
             properties only; inline width, flex and margin stay untouched. */
          .btn-action {
            padding: 10px 24px !important;
            border-radius: 6px !important;
            font-size: 14px !important;
            font-weight: 600 !important;
            line-height: 1.4;
            background-image: none !important;
            box-shadow: none !important;
          }

          /* Secondary action (download, copy, neutral toggles): same height
             as the primary action, neutral surface instead of the accent. */
          .btn-default {
            background-color: #ffffff !important;
            border-color: #cfd8e3;
            color: #374151;
          }

          .btn-default:hover,
          .btn-default:focus,
          .btn-default:active {
            background-color: #f3f7fa !important;
            border-color: #b6c2cc;
            color: #1f2937;
          }

          /* Compact action used inside panels: add filter, apply palette. */
          .btn-action-sm {
            padding: 5px 12px !important;
            border-radius: 4px !important;
            font-size: 13px !important;
            font-weight: 500 !important;
            line-height: 1.4;
            background-image: none !important;
            box-shadow: none !important;
          }

          /* Modal Dialog Styles */
          .modal-content {
            border-radius: 8px;
            box-shadow: 0 10px 25px rgba(0,0,0,0.15);
          }

          .modal-header {
            border-radius: 8px 8px 0 0;
            padding: 16px 20px;
          }

          .modal-body {
            padding: 20px;
          }

          .modal-footer {
            border-top: 1px solid #dee2e6;
            padding: 16px 20px;
          }

          .modal-footer .btn {
            border-radius: 6px;
            padding: 8px 16px;
            font-weight: 500;
          }

          /* Collapsible parameter group styles */
          summary::-webkit-details-marker,
          summary::marker {
            display: none;
          }

          .param-group-chevron {
            transition: transform 0.18s ease;
            display: inline-block;
          }

          details:not([open]) .param-group-chevron {
            transform: rotate(-90deg);
          }

          /* One-click 'Collapse all' / 'Expand all' for the sub-menus of a card:
             a small icon-only button in the card's <summary>, between the
             title and the chevron (see param_collapse_all_button()). The
             sub-menus are plain <details open> elements, so the chevron
             rotation above still does the animation; this button only flips
             their open attribute and swaps its own icon. */
          .se-collapse-all {
            display: inline-flex;
            align-items: center;
            justify-content: center;
            width: 24px;
            height: 24px;
            padding: 0;
            flex: 0 0 auto;
            background-color: transparent;
            border: 1px solid transparent;
            border-radius: 6px;
            cursor: pointer;
            transition: background-color 0.15s ease, border-color 0.15s ease;
          }

          .se-collapse-all:hover,
          .se-collapse-all:focus {
            background-color: rgba(15, 23, 42, 0.06);
            border-color: rgba(15, 23, 42, 0.10);
          }

          .se-collapse-all .se-ca-icon {
            font-size: 12px;
            line-height: 1;
          }

          /* data-state mirrors the sub-menus: 'expanded' offers Collapse all,
             'collapsed' offers Expand all. Swapping the icon in CSS keeps the
             Font Awesome markup untouched by the script. */
          .se-collapse-all .se-ca-icon-expand { display: none; }
          .se-collapse-all[data-state=collapsed] .se-ca-icon-expand { display: inline-block; }
          .se-collapse-all[data-state=collapsed] .se-ca-icon-collapse { display: none; }

          /* A folded card hides its sub-menus, so the button has no job there. */
          details:not([open]) > summary .se-collapse-all { display: none; }

          /* Accessibility: AA text tokens and fixed shinydashboard surfaces */
          :root {
            /* Two names, one blue: #2563EB was a third near-identical value.
               Keep the token for compatibility, but point it at the text blue. */
            --se-primary: #1D4ED8;
            --se-primary-text: #1D4ED8;
            --se-success-text: #047857;
            /* Warning text on a light surface. #B45309 stays as the filled
               warning button and the section heading; this token is the text
               tone and now matches the Tips boxes and inline hints. */
            --se-warning-text: #92400E;
            --se-pink-text: #BE185D;
            --se-violet-text: #6D28D9;
            --se-muted-text: #5C636A;
            /* Filled brand surface (header, primary buttons) and its states. */
            --se-accent: #256b8e;
            --se-accent-dark: #1e576f;
            --se-border: #cfd8e3;
            --se-focus: #1D4ED8;
          }

          .skin-blue .main-header .navbar,
          .skin-blue .main-header .logo,
          .skin-blue .main-header .logo:hover {
            background-color: #256b8e !important;
          }

          /* Current-dataset summary in the top-right header: centre it
             vertically in the 50px header regardless of the surrounding
             navbar link padding, and keep it on one line with an ellipsis
             when the viewport is narrow. */
          .main-header .navbar-custom-menu > .navbar-nav > li.se-header-status {
            display: flex;
            align-items: center;
            height: 50px;
            max-width: 42vw;
            padding: 0 12px 0 4px;
          }

          .main-header .se-header-status > #header_status {
            display: flex;
            align-items: center;
            min-width: 0;
            max-width: 100%;
          }

          .main-header .se-header-status-text {
            display: block;
            max-width: 100%;
            overflow: hidden;
            text-overflow: ellipsis;
            white-space: nowrap;
            color: #eaf2f8;
            font-size: 12px;
            line-height: 1.2;
          }

          .main-header .se-header-status-text.is-empty {
            color: #dfe6ec;
          }

          /* GitHub repositories dropdown (custom header menu): no AdminLTE
             header row or notification badge, a narrower light-blue panel,
             and pill-shaped link rows with hover/focus feedback. */
          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu {
            position: relative;
          }

          .main-header .se-github-menu > .dropdown-toggle {
            display: flex;
            align-items: center;
            justify-content: center;
            height: 50px;
            padding: 0 15px;
            color: #ffffff;
            transition: background-color 0.15s ease, color 0.15s ease;
          }

          .main-header .se-github-menu > .dropdown-toggle:hover,
          .main-header .se-github-menu.open > .dropdown-toggle {
            background-color: rgba(255, 255, 255, 0.14);
            color: #ffffff;
            text-decoration: none;
          }

          .main-header .se-github-menu > .dropdown-toggle:focus-visible {
            outline: 2px solid rgba(255, 255, 255, 0.85);
            outline-offset: -2px;
            background-color: rgba(255, 255, 255, 0.14);
          }

          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu > .dropdown-menu {
            position: absolute;
            top: 100%;
            right: 0;
            left: auto;
            width: 215px;
            min-width: 195px;
            max-width: min(230px, calc(100vw - 24px));
            margin: 2px 0 0 0;
            padding: 6px;
            background-color: #EAF4FB;
            border: 1px solid #B9D6E8;
            border-radius: 6px;
            box-shadow: 0 6px 16px rgba(37, 107, 142, 0.18);
            overflow: visible;
          }

          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu > .dropdown-menu::before {
            content: '';
            position: absolute;
            top: -6px;
            right: 19px;
            width: 10px;
            height: 10px;
            background-color: #EAF4FB;
            border-left: 1px solid #B9D6E8;
            border-top: 1px solid #B9D6E8;
            transform: rotate(45deg);
          }

          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu > .dropdown-menu > li {
            margin: 0;
            padding: 0;
          }

          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu .menu {
            list-style: none;
            margin: 0;
            padding: 0;
            max-height: none;
            overflow: visible;
          }

          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu .menu > li {
            margin: 0;
            padding: 0;
          }

          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu .menu > li + li {
            margin-top: 2px;
          }

          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu .menu > li > a.se-github-link {
            display: flex;
            align-items: center;
            gap: 6px;
            padding: 9px 10px;
            border-radius: 4px;
            color: #1F3A4D;
            font-size: 13px;
            line-height: 1.4;
            text-decoration: none;
            white-space: nowrap;
            transition: background-color 0.15s ease, color 0.15s ease;
          }

          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu .menu > li > a.se-github-link:hover,
          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu .menu > li > a.se-github-link:focus {
            background-color: #D4E9F5;
            color: #12384B;
            text-decoration: none;
          }

          .main-header .navbar-custom-menu > .navbar-nav > li.se-github-menu .menu > li > a.se-github-link:focus-visible {
            outline: 2px solid #1D4ED8;
            outline-offset: -2px;
          }

          .main-header .se-github-menu .se-github-item-icon {
            flex: 0 0 15px;
            width: 15px;
            text-align: center;
            color: #256b8e;
            font-size: 14px;
          }

          .main-header .se-github-menu .se-github-item-label {
            flex: 1 1 auto;
            min-width: 0;
            overflow: hidden;
            text-overflow: ellipsis;
          }

          .main-header .se-github-menu .se-github-external-icon {
            flex: 0 0 auto;
            margin-left: 4px;
            color: #256b8e;
            font-size: 10px;
            opacity: 0.8;
          }

          .main-header .se-github-menu .menu > li > a.se-github-link:hover .se-github-external-icon {
            opacity: 1;
          }

          .sidebar-menu .treeview-menu > li > a {
            color: #c4d1d8 !important;
          }

          /* Current page in the sidebar. The muted colour above applies to every
             sub-item link with !important, which also hid the built-in active
             state; restate it explicitly so the selected page is obvious. */
          .sidebar-menu .treeview-menu > li.active > a,
          .sidebar-menu .treeview-menu > li.active > a:hover,
          .sidebar-menu .treeview-menu > li.active > a:focus {
            color: #ffffff !important;
            background-color: rgba(255, 255, 255, 0.14) !important;
            font-weight: 600;
            box-shadow: inset 3px 0 0 #67c1e8;
          }

          .box.box-solid.box-primary > .box-header {
            background-color: #256b8e !important;
          }

          /* AdminLTE paints a primary box outline with its own #3c8dbc. Keep
             the whole surface on the app accent instead of a second blue. */
          .box.box-primary {
            border-top-color: var(--se-accent);
          }

          .box.box-solid.box-primary {
            border-color: var(--se-accent);
          }

          .label-info,
          .badge-info {
            background-color: #0e7490 !important;
            color: #fff !important;
          }

          .sidebar-menu .label-info {
            font-size: 10px !important;
            padding: 2px 4px !important;
          }

          .btn-primary,
          .btn-primary:visited {
            background-color: #256b8e !important;
            border-color: #256b8e !important;
            color: #fff !important;
          }

          /* actionButton wraps its label in .action-label. Do not paint that
             inner span: it must stay transparent over the button surface. */
          .btn-primary .action-label,
          .btn-primary a {
            background-color: transparent !important;
            color: #fff !important;
          }

          /* The !important fill above also pins every pseudo-state, which left
             primary buttons with no visible hover. Restate the pressed and
             hovered fills explicitly, one step darker than the rest state. */
          .btn-primary:hover,
          .btn-primary:focus,
          .btn-primary:active,
          .btn-primary.active,
          .open > .dropdown-toggle.btn-primary {
            background-color: #1e576f !important;
            border-color: #1e576f !important;
          }

          .btn-info {
            background-color: #0e7490 !important;
            border-color: #0e7490 !important;
            color: #fff !important;
          }

          .btn-info .action-label {
            background-color: transparent !important;
            color: #fff !important;
          }

          .btn-info:hover,
          .btn-info:focus,
          .btn-info:active,
          .btn-info.active {
            background-color: #0b5f78 !important;
            border-color: #0b5f78 !important;
          }

          .btn-warning,
          .btn-warning:visited {
            background-color: #B45309 !important;
            border-color: #B45309 !important;
            color: #fff !important;
          }

          .btn-warning .action-label,
          .btn-warning a {
            background-color: transparent !important;
            color: #fff !important;
          }

          .btn-warning:hover,
          .btn-warning:focus,
          .btn-warning:active,
          .btn-warning.active {
            background-color: #92400e !important;
            border-color: #92400e !important;
          }

          /* Canvas: a step darker than white, so the white result cards read as
             raised surfaces instead of merging into the page. `body` raises the
             specificity over AdminLTE's own .content-wrapper rule. */
          body .content-wrapper {
            /* !important wins regardless of which AdminLTE skin rule loads
               first; nothing sets this background inline. */
            background-color: #E9EDF2 !important;
          }

          .content-wrapper a {
            color: var(--se-primary-text);
          }

          #ClusterColorClearSaved {
            color: #B42318 !important;
            min-height: 24px;
            line-height: 24px;
            padding: 4px 0;
          }

          .bootstrap-select .filter-option-inner-inner,
          .bootstrap-select .bs-placeholder,
          .selectize-control .bs-placeholder,
          .selectize-control .filter-option-inner-inner,
          .selectize-control .selectized {
            color: var(--se-muted-text) !important;
          }

          input[id$='-selectized'] {
            min-width: 24px !important;
            min-height: 24px !important;
          }

          .irs-single,
          .irs-from,
          .irs-to {
            background-color: #256b8e !important;
            color: #fff !important;
          }

          .irs-bar {
            border-color: #256b8e !important;
            background-color: #256b8e !important;
          }

          /* In the 3/12 settings column a 10+ step slider prints every number
             under the track and they collide. Keep the track and the value
             bubble; drop only the unreadable grid numerals in that column. */
          .col-md-3 .irs-grid-text,
          .col-sm-3 .irs-grid-text {
            display: none !important;
          }

          /* jQuery-UI ships a blue striped corner grip on resizable plots,
             which belongs to no part of this palette. Replace it with a
             quiet grey grip that still reads as draggable. */
          .ui-resizable-handle {
            background-image: none !important;
          }

          .ui-resizable-se {
            width: 14px !important;
            height: 14px !important;
            right: 4px !important;
            bottom: 4px !important;
            border-radius: 3px;
            background-color: #cbd5e1 !important;
            box-shadow: inset 0 0 0 1px #94a3b8;
          }

          .ui-resizable-se:hover {
            background-color: #94a3b8 !important;
          }

          .form-control,
          .form-control:disabled,
          .form-control[readonly] {
            color: #495057;
          }

          .form-control::placeholder {
            color: var(--se-muted-text) !important;
            opacity: 1;
          }

          /* The caret is a browser surface too: keep it on the app accent
             instead of the platform default. */
          .form-control,
          textarea.form-control {
            caret-color: var(--se-accent);
          }

          /* Theme the native focus glow from the palette instead of leaving
             Bootstrap's default #66afe9 halo. */
          .form-control:focus {
            border-color: var(--se-focus);
            box-shadow: 0 0 0 3px rgba(29, 78, 216, 0.15);
          }

          .selectize-control .selectize-input.focus {
            border-color: var(--se-focus);
            box-shadow: 0 0 0 3px rgba(29, 78, 216, 0.15);
          }

          /* Native checkboxes and radios follow the brand accent. */
          .checkbox input[type='checkbox'],
          .radio input[type='radio'] {
            accent-color: var(--se-accent);
          }

          .se-sr-only {
            position: absolute;
            width: 1px;
            height: 1px;
            padding: 0;
            margin: -1px;
            overflow: hidden;
            clip: rect(0, 0, 0, 0);
            white-space: nowrap;
            border: 0;
          }

          .box-tools .btn-box-tool {
            min-width: 28px;
            min-height: 28px;
            padding: 3px 4px;
          }

          .box-body details > summary {
            min-height: 32px;
            padding: 4px 0;
          }

          /* One focus ring for every interactive element, drawn outside the
             element so a panel's overflow never clips it. */
          .param-group-summary:focus-visible,
          .se-collapse-all:focus-visible,
          .btn:focus-visible,
          .content-wrapper a:focus-visible,
          .se-page-hint-close:focus-visible,
          .se-hint-toggle:focus-visible,
          .se-colguide > summary:focus-visible,
          .sidebar-menu a:focus-visible,
          [id$='tabbox-container'] .nav-tabs a:focus-visible {
            outline: 2px solid var(--se-focus);
            outline-offset: 2px;
            border-radius: 4px;
          }

          .selectize-control .selectize-input {
            min-height: 32px;
          }

          .selectize-control .selectized {
            min-width: 24px !important;
            min-height: 24px !important;
          }

          /* Keep native checkbox/radio sizing: Bootstrap positions the input
             with a negative margin, so enlarging it overlaps the label text. */
          .checkbox,
          .radio {
            min-height: 24px;
          }

          .checkbox label,
          .radio label {
            min-height: 24px;
            line-height: 24px;
          }

          /* tabBox title row.
             shinydashboard renders the tabBox() `title` as a right-floated
             <li class='header'> inside the tab strip, so it competes with the tab
             labels for the same line: on narrow windows it wraps to two lines or
             drops onto the strip's bottom border. Lay it out as its own
             full-width row above the tabs instead, so the tab labels never share
             a line with it. Applies to the DEGs and Feature Correlation tab
             boxes. */
          [id$='tabbox-container'] .nav-tabs-custom > ul.nav-tabs {
            display: flex;
            flex-wrap: wrap;
            align-items: flex-end;
          }

          [id$='tabbox-container'] .nav-tabs-custom > ul.nav-tabs > li.header {
            order: -1;
            flex: 0 0 100%;
            float: none !important;
            /* 4px on top of the tab strip's own 10px = the shared 14px inset. */
            padding: 4px 0 8px 0;
            margin: 0;
            line-height: 1.35;
            font-size: inherit;
            border: none;
          }

          /* Step card: header + plain form body. Used by the Top Genes page,
             where the two ranking modes are a segmented control rather than a
             tab strip, so the card keeps a single closed outline. */
          .se-step-card {
            /* Configuration: the ranking method and the Analyze button live
               here, the table it produces is a separate card below. */
            background: #EAF5EE;
            border: 1px solid #CFE6D6;
            border-radius: 8px;
            box-shadow: 0 1px 3px rgba(0,0,0,0.06);
          }

          .se-step-header {
            display: flex;
            align-items: center;
            gap: 8px;
            /* 14px: the heading inset shared by settings panels and box
               headers, so side-by-side headings start on the same line. */
            padding: 14px 20px 12px 20px;
            border-bottom: 1px solid #eef2f7;
          }

          .se-step-header h4 {
            margin: 0;
            font-size: 18px;
            font-weight: 600;
            /* Matches the green used by the Step 1 settings panel, so the two
               halves of the page read as the same role. */
            color: #047857;
          }

          .se-step-body {
            padding: 20px;
          }

          .se-step-body .control-label,
          .se-step-body .se-field-label {
            display: block;
            font-weight: 600;
            color: #374151;
            margin: 0 0 8px 0;
          }

          /* Top Genes: Step 1 and Step 2 are one control surface, so both
             cards share a height. Same pattern as the Feature Correlation
             page: above md the row becomes a flex container with the 3/12
             and 9/12 widths pinned, so the columns keep the narrow 4px
             gutters defined further down instead of sizing to their own
             content and pushing Step 2 to the right. Below md everything
             stays a plain Bootstrap stack. */
          @media (min-width: 992px) {
            #topgenes-main-row {
              display: flex;
              flex-wrap: wrap;
              align-items: stretch;
            }

            #topgenes-main-row > .col-md-3 {
              flex: 0 0 25%;
              max-width: 25%;
            }

            #topgenes-main-row > .col-md-9 {
              flex: 0 0 75%;
              max-width: 75%;
            }

            /* Results table and empty state keep a line of their own. */
            #topgenes-main-row > .shiny-panel-conditional {
              flex: 0 0 100%;
              max-width: 100%;
            }
          }

          /* Carry the stretched height down to the two cards. */
          #topgenes-main-row > [class*='col-'] {
            display: flex;
          }

          #topgenes-main-row > [class*='col-'] > div {
            flex: 1 1 auto;
            width: 100%;
          }

          /* Step 2: the body fills the remaining height and the visible
             ranking pane pushes its Analyze button to the bottom edge, so
             the extra space reads as part of the card instead of a gap
             under the button. Shiny hides a conditionalPanel through the
             shiny-conditional--shown class, so the flex is gated on it - a
             bare display: flex would outrank that rule and show both
             ranking panes at once. */
          #topgenes-main-row .se-step-card {
            display: flex;
            flex-direction: column;
          }

          #topgenes-main-row .se-step-body {
            flex: 1 1 auto;
            display: flex;
            flex-direction: column;
          }

          #topgenes-main-row .se-step-body > .shiny-panel-conditional.shiny-conditional--shown {
            flex: 1 1 auto;
            display: flex;
            flex-direction: column;
          }

          #topgenes-main-row .se-tg-pane {
            flex: 1 1 auto;
            display: flex;
            flex-direction: column;
          }

          #topgenes-main-row .se-tg-pane .se-actions {
            /* Beats the 16px default so the button can sit on the bottom
               edge of the card. */
            margin-top: auto;
          }

          .se-hint {
            margin: 8px 0 0 0;
            color: #5C636A;
            font-size: 13px;
            line-height: 1.5;
          }

          /* Notes and tips that renderUI() in server.R used to draw with a
             repeated inline style on every page. One class each keeps the
             same message identical everywhere and lets the palette move them
             in one place. */
          .se-note-box {
            background-color: #e9ecef;
            border: 1px solid #3b82f6;
            padding: 5px;
            border-radius: 4px;
            margin-top: 5px;
            margin-bottom: 10px;
          }

          .se-tip-box {
            background-color: #e7f3ff;
            padding: 10px;
            border-radius: 4px;
          }

          .se-note-text {
            font-size: 12px;
            margin: 0;
            color: #004085;
          }

          /* A plain section inside a tab card. The DEGs steps used to be tinted
             cards nested inside the tab container; a card inside a card competes
             with the tab strip for the same edge. A hairline rule and spacing
             separate the steps instead, and the heading colour still names them. */
          .se-section {
            padding: 20px 0;
            border-top: 1px solid #e5e7eb;
          }

          .se-section:first-child {
            padding-top: 0;
            border-top: 0;
          }

          /* Sample-level (pseudobulk): the two steps sit side by side with a
             dashed rule between them, and stack below the md breakpoint. */
          .se-pb-split {
            display: flex;
            align-items: flex-start;
            gap: 28px;
          }

          .se-pb-split > .se-pb-col {
            flex: 1 1 0;
            min-width: 0;
          }

          .se-pb-divider {
            align-self: stretch;
            border-left: 1px dashed #cbd5e1;
          }

          @media (max-width: 991px) {
            .se-pb-split {
              flex-direction: column;
              gap: 16px;
            }

            .se-pb-divider {
              align-self: auto;
              width: 100%;
              border-left: 0;
              border-top: 1px dashed #cbd5e1;
            }
          }

          .se-actions {
            display: flex;
            justify-content: center;
            margin-top: 16px;
          }

          /* Short usage banner shown at the top of a page. */
          .se-page-hint {
            position: relative;
            display: flex;
            align-items: center;
            gap: 8px;
            /* 16px: the same step used between a page hint and the content
               below it on pages that carry a section rule. */
            margin: 0 0 16px 0;
            padding: 8px 36px 8px 12px;
            background: #eff6ff;
            border: 1px solid #bfdbfe;
            border-radius: 6px;
            color: #1e40af;
            font-size: 13px;
            line-height: 1.5;
          }

          .se-page-hint-close {
            position: absolute;
            top: 50%;
            right: 8px;
            transform: translateY(-50%);
            border: none;
            background: transparent;
            color: inherit;
            font-size: 18px;
            line-height: 1;
            padding: 0 6px;
            cursor: pointer;
            opacity: 0.65;
            border-radius: 4px;
          }

          .se-page-hint-close:hover,
          .se-page-hint-close:focus {
            opacity: 1;
            background: rgba(30, 64, 175, 0.12);
          }

          /* Floating control that brings the page hints back after they were
             dismissed; only visible while the hints are hidden. */
          .se-hint-toggle {
            position: fixed;
            right: 18px;
            bottom: 18px;
            z-index: 1040;
            width: 34px;
            height: 34px;
            padding: 0;
            border-radius: 50%;
            border: 1px solid #bfdbfe;
            background: #eff6ff;
            color: #1e40af;
            font-size: 15px;
            font-weight: 600;
            line-height: 1;
            cursor: pointer;
            box-shadow: 0 2px 6px rgba(0, 0, 0, 0.15);
            display: none;
            align-items: center;
            justify-content: center;
          }

          .se-hint-toggle:hover,
          .se-hint-toggle:focus {
            background: #dbeafe;
          }

          /* Placeholder shown in a results area before the first analysis run. */
          .se-empty-state {
            display: flex;
            align-items: center;
            justify-content: center;
            gap: 8px;
            /* One step below whatever precedes the placeholder, so it sits on
               the same rhythm as a page hint's bottom margin. */
            margin: 16px 0 0 0;
            padding: 22px 16px;
            border: 1px dashed #cbd5e1;
            border-radius: 8px;
            background: #f8fafc;
            color: #5C636A;
            font-size: 13px;
            text-align: center;
          }

          /* Collapsible column guide shown above result tables. */
          .se-colguide {
            margin: 0 0 10px 0;
          }

          .se-colguide > summary {
            display: inline-flex;
            align-items: center;
            gap: 6px;
            cursor: pointer;
            color: #1D4ED8;
            font-size: 13px;
            font-weight: 600;
            list-style: none;
          }

          .se-colguide > summary::-webkit-details-marker {
            display: none;
          }

          .se-colguide[open] > summary {
            margin-bottom: 8px;
          }

          .se-colguide-table {
            margin: 0;
            font-size: 13px;
            max-width: 900px;
          }

          .se-colguide-table > thead > tr > th {
            color: #374151;
            font-weight: 600;
            border-top: none;
          }

          .se-colguide-table > tbody > tr > td {
            color: #5C636A;
            vertical-align: top;
          }

          .se-colguide-raw {
            display: block;
            /* #9CA3AF sat at 2.6:1 on white; this tone clears 4.5:1. */
            color: #6B7280;
            font-size: 11px;
            margin-top: 2px;
          }

          /* Segmented method switch (#TopGenesMethod).
             shinyWidgets gives every button the same btn-<status> class, and the
             global .btn-primary rule paints them all with !important, so the
             selected button is indistinguishable. Restate both states
             explicitly: white outline for unselected, solid accent for selected. */
          #TopGenesMethod .btn-group {
            display: inline-flex;
          }

          #TopGenesMethod .btn-group > .btn {
            background: #ffffff !important;
            background-image: none !important;
            border: 1px solid #cfd8e3 !important;
            border-radius: 6px !important;
            color: #374151 !important;
            font-weight: 500;
            box-shadow: none !important;
            /* Space the pills apart and cancel Bootstrap's -1px collapsed border. */
            margin: 0 12px 0 0 !important;
            padding: 8px 16px;
          }

          #TopGenesMethod .btn-group > .btn:hover:not(.active) {
            background: #f3f6fb !important;
          }

          #TopGenesMethod .btn-group > .btn.active {
            background: #1D4ED8 !important;
            border-color: #1D4ED8 !important;
            color: #ffffff !important;
            font-weight: 600;
            box-shadow: none !important;
            position: relative;
            z-index: 2;
          }

          /* Two-column analysis pages (3/12 settings + 9/12 content).
             Bootstrap's two 15px gutters left a 30px channel between the two
             panels, wider than the 8px gap each page has between its Information
             box and the panel below. Narrow both gutters to 4px so the panel
             spacing matches in both directions. Only applies while the columns
             sit side by side; below md they stack and keep their normal gutters. */
          @media (min-width: 992px) {
            #topgenes-main-row > .col-md-3,
            #featuresummary-main-row > .col-md-3,
            #featurecorrelation-main-row > .col-md-3 {
              padding-right: 4px !important;
            }

            #topgenes-main-row > .col-md-9,
            #featuresummary-main-row > .col-md-9,
            #featurecorrelation-main-row > .col-md-9 {
              padding-left: 4px !important;
            }
          }

          /* The same channel for pages whose two columns are not a 3/12 + 9/12
             pair in that order (9/12 first, 8/12, or boxes that render as
             col-sm-*). One class replaces copying the id rules per page. The
             -4px row margin keeps the panels flush with the container edge
             exactly as Bootstrap's -15px row margin plus 15px columns does. */
          @media (min-width: 992px) {
            .se-tight-row {
              margin-left: -4px;
              margin-right: -4px;
            }

            .se-tight-row > [class*='col-'] {
              padding-left: 4px !important;
              padding-right: 4px !important;
            }
          }

          /* Feature Correlation: results (1/3) and scatter (2/3) share one row.
             Flex, not Bootstrap floats: the results card holds a DataTable whose
             width is content driven, and a float column would either overflow or
             wrap. min-width: 0 makes the table scroll inside its own card instead
             of widening the column, and keeps the two cards side by side at every
             window size where the grid is side by side. */
          .se-pair-row {
            display: flex;
            align-items: flex-start;
            gap: 8px;
          }

          .se-pair-row > .se-pair-results {
            flex: 1 1 33.3333%;
            min-width: 0;
            margin-bottom: 10px;
          }

          .se-pair-row > .se-pair-scatter {
            flex: 2 1 66.6667%;
            min-width: 0;
            margin-bottom: 10px;
          }

          /* Phone widths stack the pair; every desktop window keeps 1/3 + 2/3.
             The breakpoint is sm (767px), not md: the pair must stay side by side
             on a small laptop window, unlike the 3/12 + 9/12 settings columns. */
          @media (max-width: 767px) {
            .se-pair-row {
              display: block;
            }
          }

          /* Feature Correlation: the tab strip already adds 10px at the top,
             so 4px more brings the title to the shared 14px inset. */
          #featurecorrelationtabbox-container .nav-tabs-custom > ul.nav-tabs > li.header {
            padding-top: 4px;
          }

          /* Responsive optimization */
          @media (max-width: 768px) {
            .content-wrapper {
              padding: 10px;
            }

            .box {
              margin-bottom: 10px;
            }
          }

          /* Browser surfaces -------------------------------------------------
             Selection, scrollbars and table numerals ship with browser
             defaults. They are themed from the palette so the parts we did not
             draw still belong to the app. */
          ::selection {
            background: rgba(37, 107, 142, 0.22);
          }

          html {
            scrollbar-color: #b6c2cc #eef2f7;
          }

          ::-webkit-scrollbar {
            width: 10px;
            height: 10px;
          }

          ::-webkit-scrollbar-track {
            background: #eef2f7;
          }

          ::-webkit-scrollbar-thumb {
            background: #b6c2cc;
            border: 2px solid #eef2f7;
            border-radius: 6px;
          }

          ::-webkit-scrollbar-thumb:hover {
            background: #94a3b8;
          }

          /* Data tables use the app's body size, and digits share a width so
             numeric columns line up down the page. */
          .dataTables_wrapper {
            font-size: 13px;
          }

          table.dataTable td,
          table.dataTable th {
            font-variant-numeric: tabular-nums;
          }

          /* Highlight the row under the pointer so wide result tables can be
             read across without losing the line. */
          table.dataTable tbody tr:hover {
            background-color: #f3f7fa !important;
          }

          /* The DataTables stylesheet bundled with DT paints a selected row's
             text white (blue row, white labels). The inline cell editor DT
             drops into a cell is a bare <input> with a white background, and
             it inherits that white text colour from the cell. In the Rename
             Clusters table every row is selected as soon as it enters edit
             mode, so typed characters render white-on-white and stay
             invisible until the cell is blurred and the table re-renders with
             the committed value. Give in-cell editors their own readable
             colours so text shows while typing. `.active` is the
             selected-row class DataTables uses in the Bootstrap styles. */
          table.dataTable tbody tr.selected td input,
          table.dataTable tbody tr.selected td textarea,
          table.dataTable tbody tr.selected td select,
          table.dataTable tbody tr.active td input,
          table.dataTable tbody tr.active td textarea,
          table.dataTable tbody tr.active td select {
            /* !important: DataTables sets the colour on the <td>; an explicit
               declaration on the control is what keeps it readable. */
            color: #212529 !important;
            -webkit-text-fill-color: #212529 !important;
            background-color: #ffffff !important;
            caret-color: var(--se-accent);
          }

          /* Editable mapping tables keep one column width from the first paint
             to the last edit. The browser's default table layout sizes a column
             from its contents, and the inline editor DT drops into a cell is an
             <input> whose intrinsic width is wider than the text it replaces:
             opening the editor used to widen that column and shrink its
             neighbour, and the column kept the wider size after the commit
             because DataTables measured that layout on the next draw.
             se-fixed-table (set by editable_mapping_datatable()) makes the
             layout fixed, so the percentages declared through columnDefs decide
             the column widths and cell contents can no longer move them. */
          table.se-fixed-table {
            table-layout: fixed;
            width: 100%;
          }

          /* The editor fills its cell instead of dictating its width; the border
             box keeps its padding and caret inside the column. */
          table.se-fixed-table td input,
          table.se-fixed-table td textarea,
          table.se-fixed-table td select {
            width: 100%;
            max-width: 100%;
            box-sizing: border-box;
          }

          /* A long unbroken name wraps inside its column instead of spilling
             over the neighbouring cell. */
          table.se-fixed-table td {
            overflow-wrap: anywhere;
          }

          @media (prefers-reduced-motion: reduce) {
            *,
            *::before,
            *::after {
              transition-duration: 0.01ms !important;
              animation-duration: 0.01ms !important;
              animation-iteration-count: 1 !important;
            }
          }

          /* Spatial pages and Spatially Variable Features are only offered
             when the loaded object carries a supported spatial image. The
             server toggles body.se-has-spatial for such objects. */
          body:not(.se-has-spatial) .sidebar-menu li:has(> a[data-value=spatial_cluster]),
          body:not(.se-has-spatial) .sidebar-menu li:has(> a[data-value=spatial_feature]),
          body:not(.se-has-spatial) .sidebar-menu li:has(> a[data-value=spatial_linked]),
          body:not(.se-has-spatial) .sidebar-menu li:has(> a[data-value=cropregion]),
          body:not(.se-has-spatial) .sidebar-menu li.se-spatial-divider,
          body:not(.se-has-spatial) #tabset_degs li:has(> a[data-value=spatial_vf_tab]),
          body:not(.se-has-spatial) #DegsResultTabs li:has(> a[data-value=spatial_vf]),
          body:not(.se-has-spatial) .tab-pane[data-value=spatial_vf_tab],
          body:not(.se-has-spatial) .tab-pane[data-value=spatial_vf] {
            display: none !important;
          }
          /* Crop Spatial Region: the Shiny brush box is hidden entirely. On
             this coord_fixed() plot Shiny re-places the box from the data
             coordinates whenever the plot is re-rendered (also while the
             mouse button is still down) and the placement lands ~10 px right
             and ~54 px below the dragged rectangle, so the box jumps. The
             live preview while dragging is drawn by the script in
             crop_region_ui() instead (a fixed-position overlay rectangle,
             class se-crop-preview, that simply follows the mouse); Shiny's
             brush input keeps working and the committed selection is shown
             by the red dashed rectangle drawn by the server. */
          #CropRegionPlot_brush {
            display: none !important;
          }
          .se-crop-preview {
            position: fixed;
            display: none;
            border: 1px solid #036;
            background: rgba(153, 204, 255, 0.25);
            pointer-events: none;
            z-index: 10000;
          }
        "))
      )
}

#' Shared client-side helpers
#'
#' Parameter tooltips, page-hint dismissal, accessibility fixes and the plot
#' width observer used by both SeuratExplorer and SeuratExplorerServer.
#'
#' @return A tag list of script blocks.
#' @export
explorer_global_scripts <- function() {
  tagList(
        # Parameter hints: put the one-line explanations from param_hints() on the
        # label of each matching input. Re-runs when Shiny binds an output and when
        # the DOM changes, so inputs created by renderUI get the tooltip too.
        tags$script(HTML(sprintf("
          (function() {
            var hints = %s;
            var optionHints = %s;
            // A tab label can carry a trailing row count, e.g. Cluster Markers
            // (13,491), so fall back to the longest matching prefix; an exact
            // option text still wins.
            function optionHintFor(map, text) {
              if (map[text]) return map[text];
              var keys = Object.keys(map).sort(function(a, b) { return b.length - a.length; });
              for (var i = 0; i < keys.length; i++) {
                if (text.indexOf(keys[i]) === 0) return map[keys[i]];
              }
              return null;
            }
            function applyOptions() {
              Object.keys(optionHints).forEach(function(id) {
                var root = document.getElementById(id);
                if (!root) return;
                var map = optionHints[id];
                root.querySelectorAll('button, label.btn, a').forEach(function(btn) {
                  if (btn.title) return;
                  var text = (btn.textContent || '').trim();
                  var hint = optionHintFor(map, text);
                  if (hint) {
                    btn.title = hint;
                    btn.style.cursor = 'help';
                  }
                });
              });
            }
            var HINT_KEY = 'se-page-hints-hidden';
            function hintsAreHidden() {
              try { return window.sessionStorage.getItem(HINT_KEY) === '1'; }
              catch (e) { return false; }
            }
            function setHintsHidden(hidden) {
              try {
                if (hidden) { window.sessionStorage.setItem(HINT_KEY, '1'); }
                else { window.sessionStorage.removeItem(HINT_KEY); }
              } catch (e) {}
              applyHintVisibility();
            }
            function applyHintVisibility() {
              var hidden = hintsAreHidden();
              document.querySelectorAll('.se-page-hint').forEach(function(box) {
                box.style.display = hidden ? 'none' : '';
              });
              var toggle = document.getElementById('se-hint-toggle');
              if (toggle) { toggle.style.display = hidden ? 'flex' : 'none'; }
            }
            function addHintCloseButtons() {
              document.querySelectorAll('.se-page-hint').forEach(function(box) {
                if (box.querySelector('.se-page-hint-close')) return;
                var btn = document.createElement('button');
                btn.type = 'button';
                btn.className = 'se-page-hint-close';
                btn.title = 'Hide all page hints';
                btn.setAttribute('aria-label', 'Hide all page hints');
                btn.textContent = String.fromCharCode(215);
                btn.addEventListener('click', function() { setHintsHidden(true); });
                box.appendChild(btn);
              });
              if (!document.getElementById('se-hint-toggle')) {
                var toggle = document.createElement('button');
                toggle.id = 'se-hint-toggle';
                toggle.type = 'button';
                toggle.className = 'se-hint-toggle';
                toggle.title = 'Show page hints';
                toggle.setAttribute('aria-label', 'Show page hints');
                toggle.textContent = '?';
                toggle.addEventListener('click', function() { setHintsHidden(false); });
                document.body.appendChild(toggle);
              }
              applyHintVisibility();
            }
            function apply() {
              Object.keys(hints).forEach(function(id) {
                var el = document.getElementById(id);
                if (!el || el.getAttribute('data-se-hint')) return;
                var label = null;
                if (el.labels && el.labels.length) { label = el.labels[0]; }
                if (!label && el.closest) {
                  var group = el.closest('.form-group');
                  if (group) { label = group.querySelector('label'); }
                }
                if (!label && el.closest) { label = el.closest('label'); }
                if (!label) { label = document.querySelector('label[for=' + id + ']'); }
                if (!label) return;
                if (!label.title) { label.title = hints[id]; }
                label.style.cursor = 'help';
                el.setAttribute('data-se-hint', '1');
              });
              applyOptions();
              addHintCloseButtons();
            }
            function later() { setTimeout(apply, 0); }
            if (window.jQuery) { jQuery(document).on('shiny:bound shiny:connected', later); }
            window.addEventListener('load', later);
            later();
            var timer = null;
            new MutationObserver(function() {
              clearTimeout(timer);
              timer = setTimeout(apply, 150);
            }).observe(document.body, { childList: true, subtree: true });
          })();
        ", param_hints_js(param_hints()), param_option_hints_js(param_option_hints())))),
        tags$script(HTML("
          (function() {
            var lastWidth = null;
            var timer = null;

            function sendWidth(width) {
              clearTimeout(timer);
              timer = setTimeout(function() {
                if (window.Shiny) {
                  Shiny.setInputValue('dimplot_measured_width', Math.round(width),
                                      {priority: 'event'});
                }
              }, 200);
            }

            function measure() {
              var el = document.getElementById('dimplot_plot_container');
              if (!el) return;
              var width = el.getBoundingClientRect().width;
              if (!width) return;
              // Ignore scrollbar-width changes (~15-17px) otherwise the plot height
              // can toggle the scrollbar and feed an endless resize loop.
              if (lastWidth === null || Math.abs(width - lastWidth) >= 30) {
                lastWidth = width;
                sendWidth(width);
              }
            }

            if (window.ResizeObserver) {
              var observer = new ResizeObserver(measure);
              var tries = 0;
              (function attach() {
                var el = document.getElementById('dimplot_plot_container');
                if (el) {
                  observer.observe(el);
                  measure();
                } else if (tries++ < 40) {
                  setTimeout(attach, 250);
                }
              })();
            } else {
              $(window).on('resize', measure);
              measure();
            }
          })();
        ")),
        # Width of the Cell Percentage Plot container, measured the same way as
        # the DimPlot width: changes smaller than ~30px (e.g. a scrollbar
        # appearing, or the layout settling after a sidebar group is collapsed)
        # are ignored, so the auto height cannot keep feeding back into the
        # output width and re-render the plot in an endless loop.
        tags$script(HTML("
          (function() {
            var lastWidth = null;
            var timer = null;

            function sendWidth(width) {
              clearTimeout(timer);
              timer = setTimeout(function() {
                if (window.Shiny) {
                  Shiny.setInputValue('cellratioplot_measured_width', Math.round(width),
                                      {priority: 'event'});
                }
              }, 200);
            }

            function measure() {
              var el = document.getElementById('cellratioplot_plot_container');
              if (!el) return;
              var width = el.getBoundingClientRect().width;
              if (!width) return;
              if (lastWidth === null || Math.abs(width - lastWidth) >= 30) {
                lastWidth = width;
                sendWidth(width);
              }
            }

            if (window.ResizeObserver) {
              var observer = new ResizeObserver(measure);
              var tries = 0;
              (function attach() {
                var el = document.getElementById('cellratioplot_plot_container');
                if (el) {
                  observer.observe(el);
                  measure();
                } else if (tries++ < 40) {
                  setTimeout(attach, 250);
                }
              })();
            } else {
              $(window).on('resize', measure);
              measure();
            }
          })();
        ")),
        tags$script(HTML("
          (function() {
            document.documentElement.lang = 'en';

            function fixA11y() {
              // shinydashboard puts aria-selected on navigation links, where it is
              // not an allowed attribute. The visual active state is class-based.
              document.querySelectorAll('.sidebar-menu a[aria-selected]').forEach(function(a) {
                a.removeAttribute('aria-selected');
              });

              // Font Awesome icons carry aria-label with role=presentation. Keep
              // them decorative, but preserve the control name when the icon is
              // the only content of a button/link.
              document.querySelectorAll('i[aria-label]').forEach(function(i) {
                var label = i.getAttribute('aria-label');
                var control = i.closest('button,a');
                if (control && !control.getAttribute('aria-label') &&
                    !control.textContent.trim()) {
                  control.setAttribute('aria-label',
                                       control.getAttribute('title') ||
                                       label.replace(/ icon$/, ''));
                }
                i.removeAttribute('aria-label');
                i.setAttribute('aria-hidden', 'true');
              });

              // colourpicker renders label=NULL. Associate every picker with the
              // visible cluster label in the same row.
              document.querySelectorAll('input[id^=\"clustercolor_\"]').forEach(function(input) {
                if (input.getAttribute('aria-label')) return;
                var row = input.closest('.row');
                var label = row ? row.querySelector('.col-sm-5') : null;
                var text = label ? label.textContent.trim() : '';
                input.setAttribute('aria-label', text ? 'Color for ' + text : 'Cluster color');
              });

              // The header GitHub dropdown is icon-only.
              document.querySelectorAll('.main-header .dropdown-toggle').forEach(function(a) {
                if (!a.getAttribute('aria-label') && a.querySelector('.fa-github')) {
                  a.setAttribute('aria-label', 'GitHub repositories');
                }
              });

              // Legacy shinyWidgets::downloadBttn wraps an empty Shiny download
              // link in a button. Keep the link out of the tab order.
              document.querySelectorAll('.bttn .shiny-download-link').forEach(function(a) {
                a.style.display = 'none';
                a.setAttribute('aria-hidden', 'true');
                a.setAttribute('tabindex', '-1');
                a.setAttribute('aria-live', 'off');
              });
            }

            fixA11y();
            new MutationObserver(fixA11y).observe(document.body, {
              childList: true,
              subtree: true,
              attributes: true,
              attributeFilter: ['aria-label', 'role']
            });
          })();
        ")),
        # DataTables lays a table out when it is first bound. A table rendered
        # while its tab was hidden keeps the geometry of a zero-width
        # container, so re-layout the visible tables whenever a tab is shown.
        tags$script(HTML("
          (function() {
            function adjustVisibleTables() {
              jQuery('table.dataTable').each(function() {
                if (!jQuery(this).is(':visible')) return;
                var api = jQuery(this).DataTable();
                if (api && api.columns) { api.columns.adjust(); }
              });
            }
            // tabPanel() copies its title into a title= attribute on the pane,
            // which the browser shows as a hover tooltip. A tab label that
            // carries the row count contains HTML, so that tooltip would show
            // raw markup: drop the attribute instead.
            function dropPaneTitles() {
              jQuery('.tab-pane[title]').removeAttr('title');
            }
            var tries = 0;
            (function bind() {
              if (!window.jQuery) {
                if (tries++ < 50) { window.setTimeout(bind, 100); }
                return;
              }
              jQuery(document).on('shown.bs.tab', function() {
                window.setTimeout(function() { adjustVisibleTables(); dropPaneTitles(); }, 30);
              });
              dropPaneTitles();
              adjustVisibleTables();
            })();
          })();
        ")),
        # Spatial pages and Spatially Variable Features are shown only for
        # objects with a supported spatial image. The server sends the flag;
        # when it turns false, move off any tab that has just been hidden.
        tags$script(HTML("
          Shiny.addCustomMessageHandler('se-spatial-availability', function(has) {
            var show = has === true;
            if (window.jQuery) {
              window.jQuery('body').toggleClass('se-has-spatial', show);
            } else if (document.body) {
              document.body.classList.toggle('se-has-spatial', show);
            }
            if (!show && window.jQuery) {
              var $ = window.jQuery;
              if ($('.sidebar-menu li.active > a[data-value^=spatial_]').length) {
                $('.sidebar-menu a[data-value=dimplot]').first().trigger('click');
              }
              if ($('#tabset_degs li.active > a[data-value=spatial_vf_tab]').length) {
                var degsTab = $('#tabset_degs li').filter(':visible').first().children('a');
                if (degsTab.length) degsTab.trigger('click');
              }
              if ($('#DegsResultTabs li.active > a[data-value=spatial_vf]').length) {
                var resTab = $('#DegsResultTabs li').filter(':visible').first().children('a');
                if (resTab.length) resTab.trigger('click');
              }
            }
          });
        ")),
        # One-click "Collapse all" / "Expand all" for the sub-menus of a
        # parameter card. A button rendered by param_collapse_all_button()
        # carries its card id in data-se-collapse-all and toggles the open
        # attribute of every details.param-subgroup inside that card. Purely
        # client side: no Shiny input is written and no output is invalidated,
        # so folding the sub-menus never re-renders the plot.
        tags$script(HTML("
          (function() {
            var SEEN = 'data-se-collapse-seen';

            function buttonCard(btn) {
              var id = btn.getAttribute('data-se-collapse-all');
              return id ? document.getElementById(id) : null;
            }

            function subgroupsOf(card) {
              if (!card || !card.querySelectorAll) return [];
              return Array.prototype.slice.call(
                card.querySelectorAll('details.param-subgroup'));
            }

            function anyOpen(subs) {
              for (var i = 0; i < subs.length; i++) {
                if (subs[i].open) return true;
              }
              return false;
            }

            function setText(el, text) {
              if (el && el.textContent !== text) el.textContent = text;
            }

            // The button always mirrors the DOM: with at least one sub-menu
            // open it offers 'Collapse all', with all of them closed 'Expand
            // all'. Cards whose sub-menus are all conditional and absent keep
            // the button hidden.
            function syncButton(btn) {
              var card = buttonCard(btn);
              if (!card) return;
              var subs = subgroupsOf(card);
              btn.style.display = subs.length ? '' : 'none';
              var open = anyOpen(subs);
              var state = open ? 'expanded' : 'collapsed';
              if (btn.getAttribute('data-state') !== state) {
                btn.setAttribute('data-state', state);
              }
              var tip = open ? 'Collapse all sub-menus' : 'Expand all sub-menus';
              if (btn.title !== tip) btn.title = tip;
              if (btn.getAttribute('aria-label') !== tip) btn.setAttribute('aria-label', tip);
              setText(btn.querySelector('.se-ca-label'),
                      open ? 'Collapse all' : 'Expand all');
            }

            function syncAll() {
              document.querySelectorAll('[data-se-collapse-all]').forEach(syncButton);
            }

            document.addEventListener('click', function(e) {
              var t = e.target;
              var btn = t && t.closest ? t.closest('[data-se-collapse-all]') : null;
              if (!btn) return;
              // The button lives inside the card's <summary>: cancel the click
              // so the card itself does not fold, then toggle its sub-menus.
              e.preventDefault();
              e.stopPropagation();
              var card = buttonCard(btn);
              if (!card) return;
              var subs = subgroupsOf(card);
              if (!subs.length) return;
              var open = !anyOpen(subs);
              subs.forEach(function(d) {
                d.open = open;
                d.setAttribute(SEEN, '1');
              });
              // Sub-menus rendered later follow the last bulk choice.
              card.setAttribute('data-se-subgroup-state', open ? 'open' : 'collapsed');
              syncButton(btn);
            }, false);

            // The native toggle event does not bubble, so listen in the
            // capture phase to keep the label right when a sub-menu is opened
            // or closed by hand.
            document.addEventListener('toggle', function(e) {
              var d = e.target;
              if (!d || !d.classList || !d.classList.contains('param-subgroup')) return;
              var card = d.closest ? d.closest('details[id]') : null;
              if (!card) return;
              var btn = card.querySelector('[data-se-collapse-all]');
              if (btn) syncButton(btn);
            }, true);

            function refresh() {
              syncAll();
              document.querySelectorAll('details[data-se-subgroup-state=collapsed]')
                .forEach(function(card) {
                  subgroupsOf(card).forEach(function(d) {
                    if (d.getAttribute(SEEN)) return;
                    d.open = false;
                    d.setAttribute(SEEN, '1');
                  });
                });
            }

            var pending = null;
            function schedule() {
              clearTimeout(pending);
              pending = setTimeout(refresh, 150);
            }

            if (window.MutationObserver && document.body) {
              new MutationObserver(function(muts) {
                for (var i = 0; i < muts.length; i++) {
                  var added = muts[i].addedNodes;
                  for (var j = 0; added && j < added.length; j++) {
                    if (added[j].nodeType === 1) { schedule(); return; }
                  }
                }
              }).observe(document.body, { childList: true, subtree: true });
            }
            if (window.jQuery) { jQuery(document).on('shiny:connected shiny:bound', schedule); }
            window.addEventListener('load', schedule);
            schedule();
          })();
        "))
  )
}

#' Shared head for SeuratExplorer and SeuratExplorerServer
#'
#' Convenience wrapper returning both the shared styles and the shared scripts.
#'
#' @return A tag list with the shared style and script blocks.
#' @export
explorer_global_head <- function() {
  tagList(
    explorer_global_css(),
    explorer_global_scripts()
  )
}

#' Header dataset-status item for shinydashboard
#'
#' Returns the top-level `<li>` item that hosts the current-dataset summary
#' (`uiOutput("header_status")`) in the dashboard header. Shared by
#' SeuratExplorer and SeuratExplorerServer so both packages render the same
#' header markup and pick up the `.se-header-status` styles from
#' `explorer_global_css()`.
#'
#' @return A `shiny.tag` `<li>` element accepted by
#'   `shinydashboard::dashboardHeader()`.
#' @export
explorer_header_status_item <- function() {
  tags$li(class = "dropdown se-header-status", uiOutput("header_status"))
}

#' Header dataset-status text
#'
#' Builds the compact one-line dataset summary shown by the `header_status`
#' output: project/sample name, cell and feature counts, default assay and the
#' current-session modification counter. When `label` is `NULL` or empty the
#' "No dataset loaded" placeholder is returned instead. The span carries the
#' shared `.se-header-status-text` classes and a `title` attribute with the
#' full summary for hover when the text is truncated on narrow windows.
#'
#' @param label Character scalar with the sample/project label, or `NULL`/empty
#'   for the empty state.
#' @param cells,features Numeric cell and feature counts (used when `label` is
#'   supplied).
#' @param assay Character scalar with the default assay name.
#' @param modified Modification counter for the current session.
#' @return A `shiny.tag` `<span>` element.
#' @export
explorer_header_status_ui <- function(label = NULL, cells = 0, features = 0,
                                      assay = "-", modified = 0L) {
  if (is.null(label) || length(label) != 1L || is.na(label) || !nzchar(label)) {
    return(tags$span(class = "se-header-status-text is-empty",
                     title = "No dataset loaded",
                     "No dataset loaded"))
  }
  if (length(assay) != 1L || is.na(assay) || !nzchar(assay)) assay <- "-"
  if (is.null(modified) || length(modified) != 1L || is.na(modified)) {
    modified <- 0L
  }
  status_text <- paste0(label, " \u00b7 ",
                        format(cells, big.mark = ","), " cells \u00b7 ",
                        format(features, big.mark = ","), " features \u00b7 ",
                        "assay ", assay, " \u00b7 modified ", modified)
  tags$span(
    class = "se-header-status-text",
    title = status_text,
    tags$b(label), " \u00b7 ",
    format(cells, big.mark = ","), " cells \u00b7 ",
    format(features, big.mark = ","), " features \u00b7 ",
    "assay ", tags$b(assay),
    " \u00b7 modified ", tags$b(modified)
  )
}

#' Shared GitHub repositories menu for the dashboard header
#'
#' Returns the custom `<li class="dropdown se-github-menu">` item with links to
#' the SeuratExplorer and SeuratExplorerServer repositories. Used by both
#' SeuratExplorer and SeuratExplorerServer so the dropdown markup and the
#' `.se-github-menu` styles in `explorer_global_css()` cannot drift apart
#' between the two packages.
#'
#' @return A `shiny.tag` `<li>` element accepted by
#'   `shinydashboard::dashboardHeader()`.
#' @export
explorer_github_menu_ui <- function() {
  repo_item <- function(text, href) {
    tags$li(
      tags$a(
        href = href,
        target = "_blank",
        rel = "noopener noreferrer",
        class = "se-github-link",
        shiny::icon("github", class = "se-github-item-icon"),
        tags$span(class = "se-github-item-label", text),
        shiny::icon("arrow-up-right-from-square", class = "se-github-external-icon")
      )
    )
  }
  tags$li(
    class = "dropdown se-github-menu",
    tags$a(
      href = "#",
      class = "dropdown-toggle",
      `data-toggle` = "dropdown",
      `aria-haspopup` = "true",
      `aria-expanded` = "false",
      `aria-label` = "GitHub repositories",
      title = "GitHub repositories",
      shiny::icon("github")
    ),
    tags$ul(
      class = "dropdown-menu",
      `aria-label` = "GitHub repositories",
      tags$li(
        tags$ul(
          class = "menu",
          repo_item("Seurat Explorer", "https://github.com/fentouxungui/SeuratExplorer"),
          repo_item("Seurat Explorer Server", "https://github.com/fentouxungui/SeuratExplorerServer")
        )
      )
    )
  )
}

#' UI
#' @import shiny shinydashboard shinyWidgets
#' @export
#' @return the UI part of the shiny app
#' @examples
#' ui()
#'
ui <-  function(){
  # Header ----
  header <- shinydashboard::dashboardHeader(title = p(strong(em("Seurat Explorer"))),
                           explorer_header_status_item(),
                           explorer_github_menu_ui())

  # Sidebar ----
  sidebar <- shinydashboard::dashboardSidebar(
    # tags$head(tags$style(HTML('* {font-family: "Times New Roman"};'))),
    shinydashboard::sidebarMenu(
      shinydashboard::menuItem("Dataset", tabName = "dataset", icon = shiny::icon("database")),
      explorer_sidebar_ui()
     )
  )

  # BODY ----
  tab_list <- list()

  tab_list[["dataset"]] <- shinydashboard::tabItem(tabName = "dataset",
                                  fluidRow(
                                    # upload a file
                                    box(status = "primary", title = "Upload Data", width = 12, collapsible = TRUE, solidHeader = TRUE,
                                        fileInput("dataset_file", "Choose a Seurat object file (.rds or .qs2):", accept = c('.rds', ".qs2")),
                                        div(style = "display: flex; align-items: center; text-align: center; color: #5C636A; margin: 15px 0;",
                                            div(style = "flex: 1; border-bottom: 1px dashed #dee2e6;"),
                                            span(style = "padding: 0 10px;", "OR"),
                                            div(style = "flex: 1; border-bottom: 1px dashed #dee2e6;")),
                                        div(style = "text-align: center;",
                                            actionButton("demo_data", "Download and run demo data", icon = icon("download"), class = "btn-primary btn-action"),
                                            tags$small(style = "display: block; color: #5C636A; margin-top: 8px;",
                                                       "Downloads a Fly gut demo dataset (~74 MB, 1000 cells) and loads it automatically. The file is cached locally for later use.")),
                                        uiOutput("dataOverview"))
                                  )
  )

  tab_list <- explorer_body_ui(tab_list = tab_list)

  body <- shinydashboard::dashboardBody(
    shinyjs::useShinyjs(),
    explorer_global_css(),
    div(class= "tab-content", tab_list),
    explorer_global_scripts()
  )

  # combine
  ui_out <- shinydashboard::dashboardPage(header, sidebar, body,
                                         title = "Seurat Explorer")
  return(ui_out)
}




# One inline External Links toolbar, always present under the result table. It
# holds the two database selectors (created once, never re-rendered) and the
# per-gene links. Sitting below the table means a row selection can never change
# the table width, and nothing here runs behind a spinner, so clicking a row or
# switching species does not repaint the table above.
external_links_bar <- function(prefix, link_id) {
  div(
    class = "se-links-bar",
    div(
      class = "se-links-field",
      selectInput(paste0(prefix, "_species"), "Species",
                  choices = c("Human" = "human", "Mouse" = "mouse", "Fly" = "fly"),
                  selected = "human", width = "150px")
    ),
    div(
      class = "se-links-field",
      selectInput(paste0(prefix, "_featuretype"), "Feature type",
                  choices = c("Symbol" = "Symbol", "Ensembl ID" = "Ensembl",
                              "Entrez ID" = "EntrezID"),
                  selected = "Symbol", width = "150px")
    ),
    div(class = "se-links-body", uiOutput(link_id))
  )
}

# `value` is the store prefix, so a finished run can show its own tab through
# updateTabsetPanel(). The row count in the label is filled by
# register_result() and stays empty until that analysis has produced a table.
degs_result_tab <- function(prefix, label, title, link_id, extra = NULL) {
  tabPanel(
    title = tagList(label, textOutput(paste0(prefix, "_tab_n"), inline = TRUE)),
    value = prefix,
    conditionalPanel(
      condition = paste0("!output.", prefix, "_ready"),
      div(
        class = "se-empty-state",
        icon("circle-info"),
        tags$span(title, " has not been run yet. Set the options in the analysis tabs above, then click Analyze.")
      )
    ),
    conditionalPanel(
      condition = paste0("output.", prefix, "_ready"),
      uiOutput(paste0(prefix, "_info")),
      extra,
      uiOutput(paste0(prefix, "_guide")),
      # The wrapper is the only element allowed to scroll sideways, so a wide
      # table can never widen the card.
      div(
        class = "se-dt-wrap",
        withSpinner(DT::dataTableOutput(paste0("dataset_", prefix)))
      ),
      external_links_bar(prefix, link_id)
    )
  )
}

# All three analyses share one results card and are switched by tab. They used
# to be three stacked cards, so reading the last result always meant scrolling
# past the first two.
degs_results_panel <- function() {
  conditionalPanel(
    condition = "output.degs_markers_ready || output.conserved_ready || output.degs_twogroup_ready || output.pb_ready || output.spatial_vf_ready",
    div(
      class = "col-xs-12",
      div(
        style = "margin-top: 0;",
        div(
          class = "box se-card",
          div(
            class = "box-header",
            style = "padding: 14px 20px; border-bottom: 2px solid #3b82f6;",
            div(
              style = "display: flex; align-items: center; justify-content: space-between; gap: 10px; flex-wrap: wrap;",
              div(
                style = "display: flex; align-items: center; gap: 10px;",
                icon("table", style = "color: #1D4ED8; font-size: 18px;"),
                h4(style = "margin: 0; color: #1D4ED8; font-weight: 600;", "Analysis Results")
              ),
              tags$small(style = "color: #5C636A;",
                         "Each analysis keeps its own tab; switching tabs does not re-run anything.")
            )
          ),
          div(
            class = "box-body",
            style = "padding: 20px;",
            div(
              class = "se-res-tabs",
              tabsetPanel(
                id = "DegsResultTabs",
                type = "tabs",
                degs_result_tab("degs_markers", "Cluster Markers",
                                "Cluster Marker Results", "ExternalLinks.UI",
                                extra = tagList(uiOutput("degs_markers_cluster.UI"),
                                                uiOutput("degs_markers_rows.UI"))),
                degs_result_tab("conserved", "Conserved Markers",
                                "Conserved Marker Results", "ExternalLinks_conserved.UI",
                                extra = tagList(
                                  uiOutput("conserved_cluster.UI"),
                                  uiOutput("conserved_rows.UI"),
                                  uiOutput("conserved_warnings"),
                                  uiOutput("ConservedDownload.UI"))),
                degs_result_tab("degs_twogroup", "Two-group DEGs",
                                "Two-group DEG Results", "ExternalLinks_twogroup.UI",
                                extra = tagList(uiOutput("TwoGroupCovariateNote.UI"))),
                degs_result_tab("pb", "Sample-level (pseudobulk)",
                                "Sample-level Results (pseudobulk)",
                                "ExternalLinks_pb.UI",
                                extra = tagList(uiOutput("PbComparison.UI"),
                                                uiOutput("PbRowsNote.UI"))),
                degs_result_tab("spatial_vf", "Spatially Variable Features",
                                "Spatially Variable Feature Results",
                                "ExternalLinks_spatial_vf.UI",
                                extra = tagList(uiOutput("SpatialVFNotes.UI")))
              )
            )
          )
        )
      )
    )
  )
}
