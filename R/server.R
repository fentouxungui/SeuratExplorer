# server.R
## the server side

# Display metadata for the Top Genes result tables: header label, hover text
# and the longer explanation shown in the on-page column guide. Kept in one
# place so the three presentations cannot drift apart.
top_genes_column_dict <- function() {
  data.frame(
    column = c("celltype", "total.cells", "Gene", "total.pos.cells",
               "total.UMI.pct", "cut.Cells", "cut.pct.mean", "cut.pct.median",
               "MeanUMICounts", "PCT"),
    label = c("Cell group", "Cells in group", "Gene", "Cells expressing",
              "UMI share (%)", "Cells passing cutoff",
              "Mean share (%)", "Median share (%)",
              "Mean UMI counts", "UMI share (%)"),
    help = c("Cell group this row belongs to",
             "Number of cells in this group",
             "Gene symbol",
             "Cells in the group with a non-zero count for this gene",
             "Gene UMI count / total UMI count in the group",
             "Cells where this gene passed the per-cell UMI percentage cutoff",
             "Mean per-cell UMI share of this gene, among cells passing the cutoff",
             "Median per-cell UMI share of this gene, among cells passing the cutoff",
             "Gene UMI count / number of cells in the group",
             "Gene UMI count / total UMI count in the group"),
    full = c(
      "The cell group this row belongs to. 'AllSelectedCells' means the analysis was run without grouping.",
      "Number of cells in this group.",
      "Gene symbol.",
      "Number of cells in the group with a non-zero count for this gene.",
      "This gene's UMI counts divided by the total UMI counts of the group, shown as a percentage.",
      "Number of cells in which this gene exceeded the per-cell UMI percentage cutoff, i.e. how often it entered a cell's top-gene set.",
      "Mean, over the cells that passed the cutoff, of this gene's per-cell UMI share (its UMI count in that cell divided by the cell's total UMI count).",
      "Median of the same per-cell UMI share, across the cells that passed the cutoff.",
      "This gene's total UMI counts in the group divided by the number of cells in the group.",
      "This gene's UMI counts divided by the total UMI counts of the group, shown as a percentage."
    ),
    stringsAsFactors = FALSE
  )
}

# Render a character vector as a JavaScript array literal of single-quoted
# strings, for use inside DT::JS.
js_chr_array <- function(x) {
  x <- gsub("'", "\\\\'", x)
  paste0("[", paste0("'", x, "'", collapse = ","), "]")
}

# Shared callback for the app's editable mapping tables (Rename Clusters,
# Gene Based Cluster, Combination Based Cluster). It trims the editor value
# before DT commits it (matching trimws() on the server) and makes Enter
# confirm the current cell and open the next row's cell in the same column;
# on the last row Enter only confirms and leaves edit mode.
editable_dt_enter_callback <- function() {
  DT::JS("
    // `table` is the DataTables API instance supplied by DT.
    var body = $(table.table().body());

    // Trim leading/trailing spaces before DT commits the value, matching
    // trimws() in the *_cell_edit observers. Capture phase so this runs before
    // DT's own blur handler (blur does not bubble, but it is capturable).
    body[0].addEventListener('blur', function(e) {
      var input = e.target;
      if (!input) return;
      if (input.tagName !== 'INPUT' && input.tagName !== 'TEXTAREA') return;
      if (input.readOnly) return;
      if (!$(input).closest('td').length) return;
      if (typeof input.value === 'string') input.value = input.value.trim();
    }, true);

    // Enter: confirm the current cell, then start editing the next row's cell
    // in the same column. On the last row it only confirms.
    body.on('keydown', 'td input', function(e) {
      var native = e.originalEvent || e;
      var keyCode = native.keyCode || e.keyCode;
      if (native.key !== 'Enter' && keyCode !== 13) return;
      if (native.isComposing || keyCode === 229) return;
      if (native.shiftKey || native.ctrlKey || native.altKey || native.metaKey) return;
      if (this.readOnly) return;
      e.preventDefault();

      var td = $(this).closest('td')[0];
      var tr = $(this).closest('tr')[0];
      var rowIndex = table.row(tr).index(); // data index of the row
      var colPos = $(td).index();           // position in the row

      // Commit. Client-side DT stores the value and redraws, so the editor
      // turns back into plain text. Trim first: jQuery's trigger() runs DT's
      // blur handler before the native blur event, so the capture listener
      // above cannot be relied on for this path.
      if (typeof this.value === 'string') this.value = this.value.trim();
      $(this).trigger('blur');

      // The redraw replaced the row nodes, so re-read them in display order
      // and locate the row just edited by its data index (sorting on the
      // edited column may move it).
      var rows = table.rows({order: 'current'}).nodes().toArray();
      var pos = -1;
      for (var i = 0; i < rows.length; i++) {
        if (table.row(rows[i]).index() === rowIndex) { pos = i; break; }
      }
      if (pos < 0 || pos + 1 >= rows.length) return;

      var next = $(rows[pos + 1]).children('td').eq(colPos)[0];
      if (!next) return;
      if (next.scrollIntoView) next.scrollIntoView({block: 'nearest'});
      $(next).trigger('dblclick');
    });
  ")
}

# One definition of the editable-table configuration, so the three mapping tables
# (Rename Clusters, Gene Based Cluster, Combination Based Cluster) keep the same
# structure, formatting and edit behaviour.
#
# Column widths are fixed on purpose: the browser's default auto layout sizes a
# column from its contents, and the inline editor DT drops into a cell is an
# <input> whose intrinsic width is wider than the text it replaces, so opening the
# editor widened that column and shrank its neighbour, and the column stayed wide
# after the commit because DataTables measured the wider layout on the next draw.
# autoWidth = FALSE switches off DataTables' content-based width calculation,
# `widths` is applied through columnDefs, and the app CSS (table.se-fixed-table)
# puts the table into a fixed layout where those declared widths are
# authoritative.
editable_mapping_datatable <- function(data, disable_columns, info, widths = NULL) {
  if (is.null(widths) || length(widths) != ncol(data)) {
    widths <- rep(paste0(format(100 / max(1L, ncol(data)), digits = 4), "%"), ncol(data))
  }
  DT::datatable(
    data,
    class = "display se-fixed-table",
    editable = list(target = 'cell', disable = list(columns = disable_columns)),
    selection = "single",
    options = list(dom = 'lrtip', lengthChange = FALSE, pageLength = -1,
                   language = list(info = info),
                   autoWidth = FALSE,
                   columnDefs = lapply(seq_along(widths), function(i) {
                     list(targets = i - 1L, width = widths[[i]])
                   })),
    rownames = FALSE,
    callback = editable_dt_enter_callback()
  )
}

# Y-axis choices for the Gene Based Cluster histogram. "linear" keeps the cell
# count axis as it always was; the non-linear options compress the bin that
# holds the zero / near-zero cells so the sparsely populated tail stays
# visible. Ticks are always labelled with real cell counts (ggplot2
# inverse-transforms them), so a compressed axis cannot be misread as raw
# counts.
genecluster_y_scale <- function(scale = "linear") {
  if (identical(scale, "sqrt")) {
    return(ggplot2::scale_y_sqrt(
      breaks = scales::breaks_pretty(n = 5),
      labels = scales::label_number(accuracy = 1),
      expand = ggplot2::expansion(mult = c(0, 0.05))))
  }
  if (identical(scale, "pseudo_log")) {
    return(ggplot2::scale_y_continuous(
      trans = scales::pseudo_log_trans(sigma = 1),
      breaks = genecluster_pseudo_log_breaks,
      labels = scales::label_number(accuracy = 1),
      expand = ggplot2::expansion(mult = c(0, 0.05))))
  }
  ggplot2::scale_y_continuous(
    breaks = scales::breaks_pretty(n = 5),
    labels = scales::label_number(accuracy = 1),
    expand = ggplot2::expansion(mult = c(0, 0.05)))
}

genecluster_y_label <- function(scale = "linear") {
  if (identical(scale, "sqrt")) return("Cell Count (√ scale)")
  if (identical(scale, "pseudo_log")) return("Cell Count (pseudo-log scale)")
  "Cell Count"
}

# Tick positions for the pseudo-log axis. ggplot2 passes the raw data limits and
# labels the axis with the values returned here, so the candidates are real cell
# counts; the list is thinned so a compressed axis does not end up with ten
# labels. Without it the ticks land on values such as 3.2 cells.
genecluster_pseudo_log_breaks <- function(limits) {
  candidates <- c(0, 1, 2, 5, 10, 25, 50, 100, 250, 500, 1000, 2500, 5000, 10000)
  keep <- candidates[candidates >= min(limits) & candidates <= max(limits)]
  if (length(keep) < 3) return(scales::breaks_extended(n = 4L)(limits))
  if (length(keep) > 7) keep <- keep[unique(round(seq(1, length(keep), length.out = 7)))]
  keep
}

# Display metadata for the DEGs table (columns depend on the Seurat test used).
degs_column_dict <- function() {
  data.frame(
    column = c("cluster", "comparison", "gene", "p_val", "p_val_adj",
               "avg_log2FC", "avg_logFC", "avg_diff", "pct.1", "pct.2",
               "n_sample_case", "n_sample_control"),
    label = c("Cluster", "Comparison", "Gene", "p-value", "Adj. p-value",
              "log2 FC", "log2 FC (legacy)", "Avg. difference",
              "Cells in group 1", "Cells in group 2",
              "Samples (case)", "Samples (control)"),
    help = c("Cluster or cell group these markers were computed for",
             "case vs control (sample-level analyses only)",
             "Gene symbol",
             "Unadjusted p-value of the test",
             "p-value adjusted for multiple testing",
             "Average log2 fold change between the groups",
             "Average log fold change, as named by older Seurat versions",
             "Average difference in expression between the groups",
             "Fraction expressing the gene in group 1 (0-1)",
             "Fraction expressing the gene in group 2 (0-1)",
             "Biological samples in the case group",
             "Biological samples in the control group"),
    full = c(
      "The cluster the markers were computed for. In a sample-level analysis this is the cell group the comparison was restricted to, or 'All cells'.",
      "The two conditions compared in a sample-level (pseudobulk) analysis, written 'case vs control'. A positive log2 fold change means higher in the case (first) group. Empty for cell-level analyses.",
      "Gene symbol.",
      "Raw p-value from the differential expression test, before multiple-testing correction.",
      "p-value corrected for the number of genes tested. Use this to call significance.",
      "Average log2 fold change between the two groups. Positive means higher in the first (case) group.",
      "Average log fold change as reported by older Seurat versions; equivalent to avg_log2FC.",
      "Average difference in expression between the groups, reported by tests that do not use a log fold change.",
      "Fraction with non-zero expression in the first group: cells for cell-level tests, sample profiles for sample-level tests (0-1).",
      "Fraction with non-zero expression in the comparison group: cells for cell-level tests, sample profiles for sample-level tests (0-1).",
      "Number of biological samples contributing to the case group (sample-level analyses only).",
      "Number of biological samples contributing to the control group (sample-level analyses only)."
    ),
    stringsAsFactors = FALSE
  )
}

# Same shape as degs_column_dict(), but for the sample-level table: pct.1/pct.2
# count sample profiles rather than cells, and two sample-count columns are added.
pb_column_dict <- function() {
  data.frame(
    column = c("gene", "cluster", "comparison", "avg_log2FC", "p_val", "p_val_adj",
               "pct.1", "pct.2", "n_sample_case", "n_sample_control"),
    label = c("Gene", "Cell group", "Comparison", "log2 FC", "p-value", "Adj. p-value",
              "Profiles expressing (case)", "Profiles expressing (control)",
              "Samples (case)", "Samples (control)"),
    help = c("Gene symbol",
             "Cell group this comparison was restricted to",
             "case vs control; positive log2 FC = higher in the case group",
             "Average log2 fold change between the two conditions",
             "Unadjusted p-value of the test",
             "p-value adjusted for multiple testing",
             "Fraction of case-sample profiles with non-zero expression",
             "Fraction of control-sample profiles with non-zero expression",
             "Biological samples in the case group",
             "Biological samples in the control group"),
    full = c(
      "Gene symbol.",
      "The cell group this comparison was restricted to. 'All cells' when the analysis pooled every cell.",
      "The two conditions compared, written 'case vs control'. A positive log2 fold change means higher expression in the case (first) group.",
      "Average log2 fold change between the case and control conditions, computed on the summed sample profiles.",
      "Raw p-value from the test, before multiple-testing correction.",
      "p-value corrected for the number of genes tested. Use this to call significance.",
      "Fraction of case-group sample profiles in which the gene is detected (0-1). This is a fraction of samples, not of cells.",
      "Fraction of control-group sample profiles in which the gene is detected (0-1). This is a fraction of samples, not of cells.",
      "Number of biological samples contributing to the case group in this comparison.",
      "Number of biological samples contributing to the control group in this comparison."),
    stringsAsFactors = FALSE)
}

# Display metadata for the Feature Summary table.
feature_summary_column_dict <- function() {
  data.frame(
    column = c("CellType", "TotalCells", "Gene", "PCT", "Expr.mean", "Expr.median"),
    label = c("Cell group", "Cells in group", "Gene", "Cells expressing",
              "Mean expression", "Median expression"),
    help = c("Group this summary belongs to",
             "Number of cells in this group",
             "Gene symbol",
             "Fraction of cells with non-zero expression (0-1)",
             "Mean expression across all cells in the group",
             "Median expression across all cells in the group"),
    full = c(
      "The group this row summarizes. 'AllSelectedCells' means the analysis was run without grouping.",
      "Number of cells in the group.",
      "Gene symbol.",
      "Fraction of cells in the group with non-zero expression of the gene, 0-1.",
      "Mean normalized expression across all cells of the group, zeros included.",
      "Median normalized expression across all cells of the group, zeros included."
    ),
    stringsAsFactors = FALSE
  )
}

# Column labels plus a header tooltip callback built from a column dictionary.
# Columns missing from the dictionary keep their raw names and get no tooltip.
dt_column_artifacts <- function(df, dict) {
  dict <- dict[match(names(df), dict$column), , drop = FALSE]
  labels <- ifelse(is.na(dict$label), names(df), dict$label)
  help_text <- ifelse(is.na(dict$help), "", dict$help)
  list(
    labels = labels,
    header_callback = DT::JS(sprintf(
      "function(thead){var h=%s;var th=$(thead).find('th');var off=th.length-h.length;th.each(function(i){var k=i-off;if(k>=0&&h[k]){$(this).attr('title',h[k]);}});}",
      js_chr_array(help_text)))
  )
}

# Display rule shared by every analysis table: a numeric column printed in
# plain notation keeps at most three decimals. Percentages and p-values have
# their own formatters (a percentage carries no decimals of its own; a p-value
# switches to scientific notation instead, see dt_pvalue_render()).
dt_round_plain <- function(dt, df, columns, digits = 3) {
  for (col in intersect(columns, names(df))) {
    if (is.numeric(df[[col]])) {
      dt <- DT::formatRound(dt, columns = col, digits = digits)
    }
  }
  dt
}

# p-values: three significant digits, in scientific notation as soon as plain
# notation would need more than three decimals (0.000012 -> 1.20e-5). Only the
# display type is formatted, so ordering and filtering still see numbers.
dt_pvalue_render <- function() {
  DT::JS("function(data, type, row) {
    if (type !== 'display' || data === null || data === '') return data;
    var d = parseFloat(data);
    if (isNaN(d)) return data;
    if (d === 0) return '0';
    if (Math.abs(d) < 1e-3) return d.toExponential(2);
    return String(parseFloat(d.toFixed(3)));
  }")
}

# Collapsible "what do the columns mean" panel for a result table.
column_guide_ui <- function(df, dict) {
  if (is.null(df) || ncol(df) == 0) return(NULL)
  dict <- dict[match(names(df), dict$column), , drop = FALSE]
  keep <- !is.na(dict$column)
  if (!any(keep)) return(NULL)
  dict <- dict[keep, , drop = FALSE]
  tags$details(
    class = "se-colguide",
    tags$summary(
      icon("circle-info"),
      "What do the columns mean?",
      tags$span(class = "param-group-chevron", style = "font-size: 11px;", icon("chevron-down"))
    ),
    tags$table(
      class = "table table-condensed se-colguide-table",
      tags$thead(tags$tr(tags$th("Column"), tags$th("Meaning"))),
      tags$tbody(
        lapply(seq_len(nrow(dict)), function(i) {
          tags$tr(
            tags$td(tags$code(dict$label[i]), tags$span(class = "se-colguide-raw", dict$column[i])),
            tags$td(dict$full[i])
          )
        })
      )
    )
  )
}

#' server side functions related to `explorer_sidebar_ui`
#'
#' @param input server input
#' @param output server output
#' @param session server session
#' @param verbose for debug use
#' @param data the Seurat object and related parameters
#'
#' @import Seurat SeuratObject
#' @importFrom utils str head object.size
#' @importFrom grDevices dev.off pdf
#' @importFrom stats na.omit setNames ave
#' @importFrom shinyjs hide html runjs
#' @export
#' @return server side functions related to `explorer_sidebar_ui`
#'
explorer_server <- function(input, output, session, data, verbose=FALSE){
  temp_dir <- file.path(tempdir(), paste0("SeuratExplorer_", session$token)) # temporary directory, for save plots

  if (dir.exists(temp_dir)) {
    unlink(temp_dir, recursive = TRUE)
  }

  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)

  # Last rendered plot per output. The download handlers build the PDF from
  # this cache on demand, so renderPlot() draws once instead of twice.
  plot_cache <- new.env(parent = emptyenv())

  session$onSessionEnded(function() {
    if (dir.exists(temp_dir)) {
      unlink(temp_dir, recursive = TRUE)
    }
  })

  # to make shinyBS::updateCollapse() runs correctly, refer to: https://github.com/ebailey78/shinyBS/issues/92
  shiny::addResourcePath("sbs", system.file("www", package="shinyBS"))

  # `subset.Seurat` is a registered S3 method but is not exported by SeuratObject;
  # going through the generic keeps dispatch intact without reaching into another
  # package's namespace (which R CMD check flags).
  subset_Seurat <- function(object, ...) subset(object, ...)

  # batch define some output elements
  ## dimension reduction options for dimplot and featureplot
  dimension_reduction_UI_names <- c('DimDimensionReduction', 'FeatureDimensionReduction',
                                    'renameclustersDimensionReduction', 'reorderclustersDimensionReduction')
  dimension_reduction_df <- data.frame(Element =  paste0(dimension_reduction_UI_names, '.UI'), UIID = dimension_reduction_UI_names)
  output_dimension_reduction <- lapply(1:nrow(dimension_reduction_df), function(i){
    output[[dimension_reduction_df$Element[i]]] <- renderUI({
      req(data$obj)
      if(verbose){message(paste0("SeuratExplorer: preparing ", dimension_reduction_df$Element[i], "..."))}
      if (length(data$reduction_options) == 0) {
        div(
          style = "background-color: #fdf2f8; border: 1px solid #ec4899; border-left: 4px solid #ec4899; padding: 10px; border-radius: 4px; color: #92400e;",
          tags$strong("No dimensionality reduction found."),
          tags$p("This Seurat object has no reduction matching the configured keywords. See the loading warning for details.",
                 style = "margin-top: 6px; margin-bottom: 0; font-size: 12px;")
        )
      } else {
        # Keep the user's current choice when this selector is rebuilt
        # (annotations write data$obj, which invalidates this renderUI).
        current <- isolate(input[[dimension_reduction_df$UIID[i]]])
        selected <- if (!is.null(current) && current %in% data$reduction_options) {
          current
        } else {
          data$reduction_default
        }
        selectInput(dimension_reduction_df$UIID[i],
                    'Dimension Reduction:',
                    choices = data$reduction_options,
                    selected = selected) # set default reduction
      }
    })
  })

  ## cluster resolution options for dimplot, featureplot, etc.
  resolution_UI_names <- c('DimClusterResolution',
                           'FeatureClusterResolution',
                           'VlnClusterResolution',
                           'DotClusterResolution',
                           'HeatmapClusterResolution',
                           'AveragedHeatmapClusterResolution',
                           'RidgeplotClusterResolution',
                           'ClusterMarkersClusterResolution',
    'ConservedClusterResolution',
                           'TopGenesClusterResolution',
                           'FeatureSummaryClusterResolution',
                           'FeatureCorrelationClusterResolution',
                           'renameclustersClusterResolution',
                           'reorderclustersClusterResolution')
  resolution_df <- data.frame(Element = paste0(resolution_UI_names, '.UI'),
                              UIID = resolution_UI_names)
  output_resolution <- lapply(1:nrow(resolution_df), function(i){
    output[[resolution_df$Element[i]]] <- renderUI({
      req(data$obj)
      if(verbose){message(paste0("SeuratExplorer: preparing ", resolution_df$Element[i], "..."))}
      # Keep the user's current choice when this selector is rebuilt
      # (annotations write data$obj, which invalidates this renderUI).
      current <- isolate(input[[resolution_df$UIID[i]]])
      selected <- if (!is.null(current) && current %in% data$cluster_options) {
        current
      } else if (!is.null(data$cluster_default) &&
                 data$cluster_default %in% data$cluster_options) {
        data$cluster_default
      } else {
        data$cluster_options[1]
      }
      selectInput(resolution_df$UIID[i], 'Cluster Resolution:',
                  choices = data$cluster_options,
                  selected = selected)
    })
  })

  # Cluster Markers: what the markers are computed for. "All clusters" keeps the
  # FindAllMarkers behaviour; a single level restricts the run to that cluster
  # (ident.1) against the remaining cells (ident.2). The levels follow the
  # resolution column, and the selector is rebuilt - back to "All clusters" -
  # whenever that column or the object changes, because cluster "3" of another
  # resolution describes a different group of cells.
  output$ClusterMarkersFor.UI <- renderUI({
    req(data$obj, input$ClusterMarkersClusterResolution)
    if(verbose){message("SeuratExplorer: preparing ClusterMarkersFor.UI...")}
    col <- input$ClusterMarkersClusterResolution
    if (!col %in% colnames(data$obj@meta.data)) return(NULL)
    vals <- data$obj@meta.data[[col]]
    lv <- if (is.factor(vals)) {
      levels(droplevels(vals))
    } else {
      sort(unique(as.character(vals[!is.na(vals)])))
    }
    lv <- lv[nzchar(lv)]
    choices <- c(stats::setNames("__all__", "All clusters"),
                 stats::setNames(lv, lv))
    # selected = "All clusters" on every rebuild: the levels just changed, and
    # a cluster label from the previous resolution means a different group.
    selectInput("ClusterMarkersFor", "For:", choices = choices,
                selected = "__all__")
  })

  # allowed data slots for each assay in each plot/summary functions
  assay_allowed_slots <- list('FeatureAssay' = isolate(data$assay_slots),
                              # use isolate for in case of error:
                              # Can't access reactive value 'assay_slots' outside of reactive consumer.
                              'VlnAssay' = isolate(data$assay_slots),
                              # DotPlot right now can only FetchData from data slot of the assay,
                              # so only assays with data slot can be supplied for the assay options
                              'DotAssay' = 'data',
                              'HeatmapAssay' = c('data', 'scale.data'),
                              'AveragedHeatmapAssay' = 'data',
                              'RidgeplotAssay' = isolate(data$assay_slots),
                              'DEGsAssay' = c('data', 'counts'),
                              'TopGenesAssay' = c('counts'),
                              'FeatureSummaryAssay' = c('data'),
                              'FeatureCorrelationAssay' = c('data'),
                              'FeaturesDataframeAssay'= isolate(data$assay_slots),
                              'GeneclustersAssay' = c('counts', 'data'),
                              'ModuleScoreAssay' = c('counts', 'data'),
                              'PbAssay' = c('counts', 'data'),
                              'SpatialFeatureAssay' = isolate(data$assay_slots))

  filter_assay <- function(assay_info, allowed_slots){
    # assay_info is a list contains all slot names for each assay
    assays_options <- names(assay_info)[unlist(lapply(assay_info,function(x) any(allowed_slots %in% x)))]
    return(assays_options)
  }

  filter_slot <- function(assay_info, assay_selected, allowed_slots){
    # assay_selected can briefly be stale (e.g. the assay chosen for the
    # previous dataset) while the assay selectInput is being re-rendered after
    # loading a new object; return an empty character vector instead of NULL.
    if (is.null(assay_info) || is.null(assay_selected) || length(assay_selected) != 1L ||
        is.na(assay_selected) || !nzchar(assay_selected)) {
      return(character(0))
    }
    slots_existed <- assay_info[[assay_selected]]
    if (is.null(slots_existed)) return(character(0))
    return(slots_existed[slots_existed %in% allowed_slots])
  }

  ## define assays choices UI
  assay_df <- data.frame(Element = paste0(names(assay_allowed_slots), 's.UI'),
                         UIID = names(assay_allowed_slots))

  output_assay <- lapply(1:nrow(assay_df), function(i){
    output[[assay_df$Element[i]]] <- renderUI({
      req(data$assays_slots_options)
      if(verbose){message(paste0("SeuratExplorer: preparing ", assay_df$Element[i], "..."))}
      assays_options <- filter_assay(assay_info = data$assays_slots_options,
                                     allowed_slots = assay_allowed_slots[[assay_df$UIID[i]]])
      # Keep the user's current choice when this selector is rebuilt.
      current <- isolate(input[[assay_df$UIID[i]]])
      selected <- if (!is.null(current) && current %in% assays_options) {
        current
      } else if (data$assay_default %in% assays_options) {
        data$assay_default
      } else {
        assays_options[1]
      }
      selectInput(assay_df$UIID[i],
                  "Assay:",
                  choices = assays_options,
                  selected = selected)
    })
  })


  ## batch addin
  do.call(tagList, c(output_dimension_reduction, output_resolution, output_assay))

  ############################# Dimension Reduction Plot

  # define Split Choice UI
  output$DimSplit.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing DimSplit.UI...")}
    selectInput("DimSplit","Split by:", choices = c("None" = "None", data$split_options))
  })

  # Revise Split selection which will be appropriate for plot
  DimSplit.Revised <- reactive({
    req(input$DimSplit) # only run after split is ready
    if(verbose){message("SeuratExplorer: preparing DimSplit.Revised...")}
    # Revise the Split choice. The selector is rebuilt after a dataset switch,
    # so the browser can briefly report a column from the previous object;
    # fall back to no split until the new value arrives.
    if(input$DimSplit == "None" || !(input$DimSplit %in% data$split_options)) {
      return(NULL)
    }else{
      return(input$DimSplit)
    }
  })

  # define Cluster choice for highlight
  output$DimHighlightedClusters.UI <- renderUI({
    req(input$DimClusterResolution)
    req(input$DimClusterResolution %in% colnames(data$obj@meta.data))

    if(verbose){message("SeuratExplorer: preparing DimHighlightedClusters.UI...")}
    shinyWidgets::pickerInput(inputId = "DimHighlightedClusters", label = "Highlight Clusters:",
                              choices = levels(data$obj@meta.data[,input$DimClusterResolution]),
                              selected = NULL,
                              options = shinyWidgets::pickerOptions(actionsBox = TRUE,
                                                                    size = 10,
                                                                    selectedTextFormat = "count > 3"),
                              multiple = TRUE)
  })

  output$DimManyClustersHint.UI <- renderUI({
    req(input$DimClusterResolution)
    req(input$DimClusterResolution %in% colnames(data$obj@meta.data))
    n <- length(levels(data$obj@meta.data[[input$DimClusterResolution]]))
    if (n <= 20) return(NULL)
    p(paste0("This resolution has ", n,
             " clusters. Use 'Highlight Clusters' above or a coarser resolution for readability."),
      style = "font-size: 11px; color: #92400E; margin: 2px 0 6px 0;")
  })

  # Store the current plot dimensions
  dimplot_dims <- reactiveValues(width = 800, height = 720)

  # Width measured by a ResizeObserver on the plot container. Changes smaller
  # than ~30px (notably a scrollbar appearing) are ignored in JS, so an
  # auto-height change cannot keep feeding back into this reactive through the
  # output width.
  dimplot_width <- shiny::reactive({
    w <- input$dimplot_measured_width
    if (is.null(w) || length(w) != 1L || !is.finite(w) || w <= 0) {
      w <- session$clientData$output_dimplot_width
    }
    if (is.null(w) || length(w) != 1L || !is.finite(w) || w <= 0) 800 else w
  })

  # Custom message handlers to update plot dimensions from JavaScript
  observeEvent(input$dimplot_width, {
    req(input$dimplot_width)
    dimplot_dims$width <- input$dimplot_width
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  observeEvent(input$dimplot_height, {
    req(input$dimplot_height)
    dimplot_dims$height <- input$dimplot_height
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  output$dimplot_resizable_ui <- renderUI({
    if (input$DimPlotMode) {
      withSpinner(plotOutput("dimplot", height = "auto"), hide.ui = FALSE)
    }else{
      create_resizable_plot_ui(plot_id = 'dimplot', initial_width = 800, initial_height = 720)
    }
  })

  output$dimplot_size_ui <- renderUI({
    if (input$DimPlotMode) {
      sliderInput("DimPlotHWRatio", label = "Adjust Height/Width Ratio", min = 0.1, max = 4, value = 0.9)
    }else{
      div(
        class = "se-tip-box",
        p("Tip: drag the right or bottom edge to resize the plot.", class = "se-note-text")
      )
    }
  })

  # Resolve a reduction selector value against the currently loaded object.
  # When a new dataset is loaded, the reduction selector UI is rebuilt in the
  # same flush, so the browser can still report the previous dataset's choice
  # for a moment (e.g. "tsne" from the demo data while the new object only has
  # pca/umap). Fall back to the object's default or first available reduction
  # instead of passing a stale name to Seurat.
  resolve_reduction_choice <- function(value) {
    if (is.null(value) || !(value %in% data$reduction_options)) {
      value <- data$reduction_default
    }
    if (is.null(value) || !(value %in% data$reduction_options)) {
      value <- data$reduction_options[1]
    }
    value
  }

  output$dimplot <- renderPlot({
    req(input$DimSplit,
        input$DimClusterResolution,
        data$obj,
        input$DimPointSize)
    req(input$DimClusterResolution %in% colnames(data$obj@meta.data))

    if (length(data$reduction_options) == 0) {
      return(empty_plot_no_reduction)
    }

    if(verbose){
      message("SeuratExplorer: preparing dimplot...")
    }
    cds <- data$obj # not a memory saving way

    # for highlight cells
    if (any(is.null(input$DimHighlightedClusters))) {
      dim_cells_highlighted <- NULL
    }else{
      dim_cells_highlighted <- colnames(cds)[cds@meta.data[,isolate(input$DimClusterResolution)] %in% input$DimHighlightedClusters]
    }
    # Custom cluster colours, ordered by the levels currently used for plotting
    # so that reordering clusters never changes a group's colour. Skipped while
    # highlighting cells, which uses its own two-colour scheme inside Seurat.
    dim_cols <- NULL
    dim_color_map <- get_cluster_color_map(data, isolate(input$DimClusterResolution))
    if (!is.null(dim_color_map) && is.null(dim_cells_highlighted)) {
      dim_lv <- levels(cds@meta.data[, isolate(input$DimClusterResolution)])
      dim_cols <- unname(complete_cluster_colors(dim_color_map, dim_lv))
    }
    # Plot style: "standard" keeps the Seurat axes, "arrows" uses the minimal
    # theme_void panel with arrow axes (see dimPlotArrowAxes()).
    dim_style <- if (is.null(input$DimPlotStyle)) "standard" else input$DimPlotStyle
    dim_is_arrows <- identical(dim_style, "arrows")
    dim_split <- DimSplit.Revised()

    # Split layout: the standard style keeps the compact near-square grid;
    # the arrow style puts all split panels in a single row, because the arrow
    # axes only read well when the panels are side by side.
    dim_ncol <- NULL
    if (!is.null(dim_split)) {
      plot_numbers <- length(levels(cds@meta.data[, dim_split]))
      dim_ncol <- if (dim_is_arrows) plot_numbers else ceiling(sqrt(plot_numbers))
    }

    # combine = FALSE returns the single ggplot (one group.by column), so the
    # arrow style can add its theme/layers and the legend can be positioned
    # directly on the plot.
    dim_reduction <- resolve_reduction_choice(input$DimDimensionReduction)
    p <- Seurat::DimPlot(cds,
                         reduction = dim_reduction,
                         label = input$DimShowLabel,
                         pt.size = input$DimPointSize,
                         label.size = input$DimLabelSize,
                         alpha = num_or(input$DimPointOpacity, 1),
                         label.box = isTRUE(input$DimLabelBox),
                         repel = isTRUE(input$DimLabelRepel),
                         group.by = isolate(input$DimClusterResolution),
                         split.by = dim_split,
                         ncol = dim_ncol,
                         cols = dim_cols,
                         cells.highlight = dim_cells_highlighted,
                         combine = FALSE)[[1]]

    dim_strip_size <- num_or(input$DimStripTextSize, 14)
    if (dim_is_arrows) {
      dim_axis_labels <- gsub("_", " ", colnames(p$data)[1:2], fixed = TRUE)
      dim_split_levels <- if (is.null(dim_split)) NULL else levels(p$data[[dim_split]])
      dim_arrow_frac <- num_or(input$DimArrowLength, 38.2) / 100
      # Arrow-axis range: floor/ceil of the full data range padded by 5% of
      # its span on each side (Seurat FeaturePlot limits + ggplot2's default
      # 5% expansion used by DimPlot), so the arrows sit slightly outside the
      # cells instead of touching the outermost points. p$data holds every
      # cell, so all split facets share the same range.
      dim_rng <- arrowAxisRange(p$data[[1]], p$data[[2]], pad = 0.05)
      dim_xr <- dim_rng$x
      dim_yr <- dim_rng$y
      dim_pad <- 0.32
      if (diff(dim_xr) > 0 && diff(dim_yr) > 0) {
        # Fixed panel limits covering the padded range plus room for the axis
        # labels below / left of the arrow origin (the default scale expansion
        # alone would clip them once the arrows move outward).
        dim_x_len <- diff(dim_xr) * dim_arrow_frac
        dim_y_len <- diff(dim_yr) * dim_arrow_frac
        p <- suppressMessages(
          p +
            ggplot2::scale_x_continuous(
              limits = c(dim_xr[1] - dim_pad * dim_x_len, dim_xr[2] + 0.02 * diff(dim_xr)),
              expand = c(0, 0)
            ) +
            ggplot2::scale_y_continuous(
              limits = c(dim_yr[1] - dim_pad * dim_y_len, dim_yr[2] + 0.02 * diff(dim_yr)),
              expand = c(0, 0)
            )
        )
      }
      p <- dimPlotArrowAxes(
        p,
        axis_labels = dim_axis_labels,
        split_var = dim_split,
        split_levels = dim_split_levels,
        arrow_frac = dim_arrow_frac,
        line_width = num_or(input$DimArrowLineWidth, 0.6),
        head_size = num_or(input$DimArrowHeadSize, 0.3),
        text_size = num_or(input$DimArrowAxisTextSize, 4),
        show_labels = isTRUE(input$DimArrowShowAxisLabels),
        all_panels = isTRUE(input$DimArrowAllPanels),
        strip_size = dim_strip_size,
        x_range = dim_xr,
        y_range = dim_yr
      )
      # The arrow style drops the automatic group title: in a split plot the
      # panel titles already name the panels.
      p <- p + ggplot2::labs(title = NULL)
    } else if (!is.null(dim_split)) {
      # Panel title size applies to the standard style strip titles as well.
      p <- p + ggplot2::theme(strip.text = ggplot2::element_text(size = dim_strip_size))
    }

    if (!isTRUE(input$DimShowLegend)) {
      p <- p + NoLegend()
    } else {
      dim_legend_pos <- input$DimLegendPos
      if (is.null(dim_legend_pos) || length(dim_legend_pos) != 1L ||
          !dim_legend_pos %in% c("right", "top", "bottom")) {
        dim_legend_pos <- "right"
      }
      p <- p + ggplot2::theme(legend.position = dim_legend_pos)
    }
    if (input$DimPlotMode) {
      plot_w <- num_or(dimplot_width(), 800)
      plot_h <- plot_w * num_or(input$DimPlotHWRatio, 0.9)
    }else{
      plot_w <- dimplot_dims$width
      plot_h <- dimplot_dims$height
    }
    store_plot(plot_cache, "dimplot", p, plot_w, plot_h)
    return(p)
  }, width = function(){
    if (isTRUE(input$DimPlotMode)) {
      # Render at the ResizeObserver-measured container width (>= 30 px
      # hysteresis, see dimplot_width()) instead of Shiny's default
      # clientData width, so a scrollbar appearing / disappearing or a
      # collapsed settings group cannot retrigger this render endlessly.
      num_or(dimplot_width(), 800)
    }else{
      num_or(session$clientData$output_dimplot_width, 800)
    }
  }, height = function(){
    if (isTRUE(input$DimPlotMode)) {
      # Keep the auto height stable: the output width can briefly be NULL / 0
      # while the dashboard lays out, and a zero height makes the browser
      # resize the output again, which would retrigger this render.
      num_or(dimplot_width(), 800) *
        num_or(input$DimPlotHWRatio, 0.9)
    }else{
      if (is.null(dimplot_dims$height)) 720 else dimplot_dims$height
    }
  })
  # box plot: height = width default

  # refer to: https://stackoverflow.com/questions/14810409/how-to-save-plots-that-are-made-in-a-shiny-app
  output$downloaddimplot <- downloadHandler(
    filename = function(){'dimplot.pdf'},
    content = function(file) {
      save_cached_plot(plot_cache, "dimplot", file)
    })

  ################################ Feature Plot
  # define slot Choice UI
  output$FeatureAssaySlots.UI <- renderUI({
    req(input$FeatureAssay)
    if(verbose){message("SeuratExplorer: preparing FeatureAssaySlots.UI...")}
    slot_choices <- filter_slot(assay_info = data$assays_slots_options,
                                assay_selected = input$FeatureAssay,
                                allowed_slots = assay_allowed_slots[['FeatureAssay']])
    if (!length(slot_choices)) return(NULL)
    selectInput("FeatureSlot", "Slot:",
                choices = slot_choices,
                selected = if ('data' %in% slot_choices) 'data' else slot_choices[1]) # default use data slot
  })

  # define Split Choice UI
  output$FeatureSplit.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing FeatureSplit.UI...")}
    selectInput("FeatureSplit","Split by:", choices = c("None" = "None", data$split_options))
  })

  # inform extra qc options for Gene symbol input
  output$Featurehints.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing Featurehints.UI...")}
    if (length(data$extra_qc_options) == 0) {
      NULL
    } else if(length(data$extra_qc_options) > 10){
      div(
        class = "se-note-box",
        p(paste0("Also supports: ", paste0(c(data$extra_qc_options[1:10], '...'), collapse = " ")),
          class = "se-note-text")
      )
    } else{
      div(
        class = "se-note-box",
        p(paste0("Also supports: ", paste0(data$extra_qc_options, collapse = " ")),
          class = "se-note-text")
      )
    }
  })


  # Revise Split selection which will be appropriate for DimPlot, FeaturePlot and Vlnplot functions.
  FeatureSplit.Revised <- reactive({
    req(input$FeatureSplit)
    if(verbose){message("SeuratExplorer: preparing FeatureSplit.Revised...")}
    # Revise the Split choice (see DimSplit.Revised: ignore a stale column
    # left over from the previously loaded object).
    if(is.na(input$FeatureSplit) || input$FeatureSplit == "None" ||
       !(input$FeatureSplit %in% data$split_options)) {
      return(NULL)
    }else{
      return(input$FeatureSplit)
    }
  })

  # refresh the parsed feature cache when the gene input or the loaded data changes
  features_dimplot <- reactiveValues(features_current = NA)

  observe({
    input$FeatureGeneSymbol
    req(data$obj, input$FeatureAssay)
    features_input <- CheckGene(InputGene = input$FeatureGeneSymbol,
                                GeneLibrary =  c(rownames(data$obj@assays[[input$FeatureAssay]]),
                                                 data$extra_qc_options))
    if (!identical(sort(isolate(features_dimplot$features_current)), sort(features_input))) {
      features_dimplot$features_current <- features_input
    }
  })

  # Store the current plot dimensions
  featureplot_dims <- reactiveValues(width = 800, height = 720)

  # Custom message handlers to update plot dimensions from JavaScript
  observeEvent(input$featureplot_width, {
    req(input$featureplot_width)
    featureplot_dims$width <- input$featureplot_width
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  observeEvent(input$featureplot_height, {
    req(input$featureplot_height)
    featureplot_dims$height <- input$featureplot_height
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  output$featureplot_resizable_ui <- renderUI({
    if (input$FeaturePlotMode) {
      withSpinner(plotOutput("featureplot", height = "auto"), hide.ui = FALSE)
    }else{
      create_resizable_plot_ui(plot_id = 'featureplot', initial_width = 800, initial_height = 720)
    }
  })

  output$featureplot_size_ui <- renderUI({
    if (input$FeaturePlotMode) {
      sliderInput("FeaturePlotHWRatio", label = "Adjust Height/Width Ratio", min = 0.1, max = 4, value = 0.9)
    }else{
      div(
        class = "se-tip-box",
        p("Tip: drag the right or bottom edge to resize the plot.", class = "se-note-text")
      )
    }
  })

  output$featureplot <- renderPlot({
    req(input$FeatureSlot)
    if(verbose){message("SeuratExplorer: preparing featureplot...")}
    if (length(data$reduction_options) == 0) {
      return(empty_plot_no_reduction)
    }
    if(input$FeatureMinCutoff == 0){
      expr_min_cutoff <- NA
    }else{
      expr_min_cutoff <- paste0('q', round(input$FeatureMinCutoff))
    }
    if(input$FeatureMaxCutoff == 100){
      expr_max_cutoff <- NA
    }else{
        expr_max_cutoff <- paste0('q', round(input$FeatureMaxCutoff))
    }
    if (any(is.na(features_dimplot$features_current))) { # when NA value
      p <- empty_plot # when all wrong input, show a blank pic.
    }else{
      cds <- data$obj
      feature_cluster <- input$FeatureClusterResolution
      if (is.null(feature_cluster) || !(feature_cluster %in% colnames(cds@meta.data))) {
        feature_cluster <- data$cluster_default
      }
      if (is.null(feature_cluster) || !(feature_cluster %in% colnames(cds@meta.data))) {
        feature_cluster <- data$cluster_options[1]
      }
      Seurat::Idents(cds) <- feature_cluster

      feature_assay <- input$FeatureAssay
      if (is.null(feature_assay) || !(feature_assay %in% Seurat::Assays(cds))) {
        feature_assay <- data$assay_default
      }
      if (is.null(feature_assay) || !(feature_assay %in% Seurat::Assays(cds))) {
        feature_assay <- data$assays_options[1]
      }
      Seurat::DefaultAssay(cds) <- feature_assay

      feature_reduction <- resolve_reduction_choice(input$FeatureDimensionReduction)

      # check gene again, if all the input symbols not exist in the selected assay, specially case: when switch assay!
      if(!any(features_dimplot$features_current %in% c(rownames(cds[[feature_assay]]),data$extra_qc_options))){
        p <- empty_plot
      }else{
        feat_style <- if (is.null(input$FeaturePlotStyle)) "standard" else input$FeaturePlotStyle
        feat_is_arrows <- identical(feat_style, "arrows")
        feat_split <- FeatureSplit.Revised()
        feat_title_size <- num_or(input$FeatureTitleSize, 16)
        
        if (feat_is_arrows) {
          # Minimal arrow-axis style: build the individual panels (combine = FALSE)
          # so each one can get the theme_void + arrow look, then lay them out like
          # the standard FeaturePlot (genes on Seurat's default grid unless a single
          # gene is split, which becomes one row of panels).
          feat_plots <- Seurat::FeaturePlot(cds,
                                   features = features_dimplot$features_current,
                                   pt.size = input$FeaturePointSize,
                                   reduction = feature_reduction,
                                   slot = input$FeatureSlot,
                                   cols = c(input$FeaturePlotLowestExprColor,input$FeaturePlotHighestExprColor),
                                   split.by = feat_split,
                                   label = input$FeatureShowLabel,
                                   label.size = input$FeatureLabelSize,
                                   alpha = input$FeaturePointAlpha,
                                   min.cutoff = expr_min_cutoff,
                                   max.cutoff = expr_max_cutoff,
                                   combine = FALSE)
        
          # Seurat pins every FeaturePlot panel to the floor/ceil range of the
          # full embedding with fixed position scales. The arrows (and the axis
          # name text below / left of the arrow origin) are drawn in data
          # coordinates outside that range, so those limits censor them
          # (coord clip = "off" does not rescue scale oob). Replace the position
          # scales with limits padded by the same global range so the labels fit
          # and every panel shares one consistent view.
          feat_emb <- Seurat::Embeddings(cds, reduction = feature_reduction)[, 1:2, drop = FALSE]
          # Arrow-axis range: Seurat's floor/ceil full-embedding limits padded
          # by 5% of the span on each side, so the arrows sit slightly outside
          # the cells instead of touching the outermost points.
          feat_rng <- arrowAxisRange(feat_emb[, 1], feat_emb[, 2], pad = 0.05)
          feat_xr <- feat_rng$x
          feat_yr <- feat_rng$y
          feat_arrow_frac <- num_or(input$FeatureArrowLength, 38.2) / 100
          feat_pad <- 0.32
          feat_padded_xlim <- function() {
            x_len <- diff(feat_xr) * feat_arrow_frac
            c(feat_xr[1] - feat_pad * x_len, feat_xr[2] + 0.02 * diff(feat_xr))
          }
          feat_padded_ylim <- function() {
            y_len <- diff(feat_yr) * feat_arrow_frac
            c(feat_yr[1] - feat_pad * y_len, feat_yr[2] + 0.02 * diff(feat_yr))
          }
          feat_padded_scales <- function(pp) {
            if (diff(feat_xr) <= 0 || diff(feat_yr) <= 0) return(pp)
            suppressMessages(
              pp +
                ggplot2::scale_x_continuous(limits = feat_padded_xlim(), expand = c(0, 0)) +
                ggplot2::scale_y_continuous(limits = feat_padded_ylim(), expand = c(0, 0))
            )
          }
          feat_arrow_all <- isTRUE(input$FeatureArrowAllPanels)
          feat_arrow_args <- list(
            arrow_frac = feat_arrow_frac,
            line_width = num_or(input$FeatureArrowLineWidth, 0.6),
            head_size = num_or(input$FeatureArrowHeadSize, 0.3),
            text_size = num_or(input$FeatureArrowAxisTextSize, 4),
            show_labels = isTRUE(input$FeatureArrowShowAxisLabels),
            title_size = feat_title_size
          )
          feat_style_panel <- function(pp, idx, first = (idx == 1L)) {
            args <- c(list(
              p = feat_padded_scales(pp),
              axis_labels = gsub("_", " ", colnames(pp$data)[1:2], fixed = TRUE),
              x_range = feat_xr,
              y_range = feat_yr,
              draw_arrows = isTRUE(first) || feat_arrow_all
            ), feat_arrow_args)
            do.call(dimPlotArrowAxes, args)
          }
        
          if (is.null(feat_split)) {
            feat_n <- length(feat_plots)
            feat_ncol <- if (feat_n == 1L) 1L else if (feat_n <= 6L) 2L else if (feat_n <= 9L) 3L else 4L
            feat_plots <- lapply(seq_along(feat_plots), function(i) feat_style_panel(feat_plots[[i]], i))
            p <- patchwork::wrap_plots(feat_plots, ncol = feat_ncol)
          } else {
            feat_levels <- levels(cds@meta.data[[feat_split]])
            feat_ns <- length(feat_levels)
            feat_nf <- max(1L, as.integer(round(length(feat_plots) / feat_ns)))
            feat_genes <- features_dimplot$features_current
            # combine = FALSE lists the panels split-level first, gene second;
            # rebuild Seurat's by.col layout: rows = genes, columns = split levels.
            # Each gene row is its own nested patchwork whose guides are
            # collected inside the row, so a gene's merged colorbar sits beside
            # that gene's row instead of all collected guides being stacked at
            # the vertical centre of the whole grid.
            rows <- vector("list", feat_nf)
            for (j in seq_len(feat_nf)) {
              cells <- vector("list", feat_ns)
              for (i in seq_len(feat_ns)) {
                idx <- (i - 1L) * feat_nf + j
                pp <- feat_plots[[idx]]
                # the first gene row carries the split-level titles; the other
                # rows are titled blank (their gene names sit on the right edge)
                pp <- pp + ggplot2::labs(title = if (j == 1L) feat_levels[i] else NULL)
                # in the by.col split grid every gene row gets its own axes on
                # its first split-level panel (wrapped panels share the rows)
                pp <- feat_style_panel(pp, idx, first = (i == 1L))
                if (feat_nf > 1L && i == feat_ns) {
                  # gene name on the right edge of the last column, on the same
                  # padded y limits as the other panels (theme_void blanks axis
                  # titles, so restore that one explicitly)
                  if (diff(feat_yr) > 0) {
                    pp <- suppressMessages(pp + ggplot2::scale_y_continuous(
                      limits = feat_padded_ylim(),
                      expand = c(0, 0),
                      sec.axis = ggplot2::dup_axis(name = feat_genes[j])
                    ))
                  }
                  pp <- pp + ggplot2::theme(axis.title.y.right = ggplot2::element_text(
                    angle = 90, hjust = 0.5, face = "bold", size = feat_title_size
                  ))
                }
                cells[[i]] <- pp
              }
              # one merged colorbar per gene across its split panels
              rows[[j]] <- patchwork::wrap_plots(cells, nrow = 1, guides = "collect") &
                ggplot2::theme(legend.position = "right")
            }
            p <- if (feat_nf == 1L) rows[[1]] else patchwork::wrap_plots(rows, ncol = 1)
          }
        } else {
          # Standard style: unchanged Seurat call; split panels get one merged
          # colorbar per gene instead of Seurat's NoLegend default.
          if (is.null(feat_split)) { # not split
            p <- Seurat::FeaturePlot(cds,
                                     features = features_dimplot$features_current,
                                     pt.size = input$FeaturePointSize,
                                     reduction = feature_reduction,
                                     slot = input$FeatureSlot,
                                     cols = c(input$FeaturePlotLowestExprColor,input$FeaturePlotHighestExprColor),
                                     label = input$FeatureShowLabel,
                                     label.size = input$FeatureLabelSize,
                                     alpha = input$FeaturePointAlpha,
                                     min.cutoff = expr_min_cutoff,
                                     max.cutoff = expr_max_cutoff)
          } else { # split
            feat_genes_std <- features_dimplot$features_current
            if (length(feat_genes_std) <= 1L) {
              p <- Seurat::FeaturePlot(cds,
                                       features = feat_genes_std,
                                       pt.size = input$FeaturePointSize,
                                       reduction = feature_reduction,
                                       slot = input$FeatureSlot,
                                       cols = c(input$FeaturePlotLowestExprColor,input$FeaturePlotHighestExprColor),
                                       split.by = feat_split,
                                       label = input$FeatureShowLabel,
                                       label.size = input$FeatureLabelSize,
                                       alpha = input$FeaturePointAlpha,
                                       min.cutoff = expr_min_cutoff,
                                       max.cutoff = expr_max_cutoff)
              p <- (p + patchwork::plot_layout(guides = "collect")) &
                ggplot2::theme(legend.position = "right")
            } else {
              # Several genes split: build one Seurat patchwork row per gene
              # (single-gene split layout: split-level titles on top, gene name
              # on the right) and collect that gene's colorbar inside its own
              # row, so each colorbar sits beside its gene row instead of the
              # collected guides stacking at the vertical centre of the grid.
              std_rows <- lapply(seq_along(feat_genes_std), function(jj) {
                pg <- Seurat::FeaturePlot(cds,
                                          features = feat_genes_std[jj],
                                          pt.size = input$FeaturePointSize,
                                          reduction = feature_reduction,
                                          slot = input$FeatureSlot,
                                          cols = c(input$FeaturePlotLowestExprColor,input$FeaturePlotHighestExprColor),
                                          split.by = feat_split,
                                          label = input$FeatureShowLabel,
                                          label.size = input$FeatureLabelSize,
                                          alpha = input$FeaturePointAlpha,
                                          min.cutoff = expr_min_cutoff,
                                          max.cutoff = expr_max_cutoff)
                row <- (pg + patchwork::plot_layout(guides = "collect")) &
                  ggplot2::theme(legend.position = "right")
                # only the top row carries the split-level titles, matching the
                # Seurat multi-gene split layout (lower rows just show the gene
                # name on their right edge)
                if (jj > 1L) row <- row & ggplot2::labs(title = NULL)
                row
              })
              p <- patchwork::wrap_plots(std_rows, ncol = 1)
            }
          }
          # Panel title size applies to both styles (theme_cowplot titles are 16 pt)
          if (inherits(p, "patchwork")) {
            p <- p & ggplot2::theme(plot.title = ggplot2::element_text(size = feat_title_size))
          } else {
            p <- p + ggplot2::theme(plot.title = ggplot2::element_text(size = feat_title_size))
          }
        }
      }
    }
    if (input$FeaturePlotMode) {
      plot_w <- num_or(session$clientData$output_featureplot_width, 800)
      plot_h <- plot_w * num_or(input$FeaturePlotHWRatio, 0.9)
    }else{
      plot_w <- featureplot_dims$width
      plot_h <- featureplot_dims$height
    }
    store_plot(plot_cache, "featureplot", p, plot_w, plot_h)
    return(p)
  }, height = function(){
    if (input$FeaturePlotMode) {
num_or(session$clientData$output_featureplot_width, 800) * num_or(input$FeaturePlotHWRatio, 1)
    }else{
      if (is.null(featureplot_dims$height)) 720 else featureplot_dims$height
    }
  })

  output$downloadfeatureplot <- downloadHandler(
    filename = function(){'featureplot.pdf'},
    content = function(file) {
      save_cached_plot(plot_cache, "featureplot", file)
    })

  ################################ Spatial Plot (BETA): Cluster + Feature pages
  # Every spatial page (SpatialCluster / SpatialFeature / SpatialLinked) owns
  # its own controls and state. Each page has its own input IDs, plot output,
  # cache key and PDF file; no control value is copied between pages, so
  # changing a setting on one page cannot invalidate another page.
  spatial_page_prefixes <- c("SpatialCluster", "SpatialFeature", "SpatialLinked")
  spatial_ids <- function(prefix, suffix) paste0(prefix, suffix)

  # Every spatial page owns an independent set of controls. No value is copied
  # between pages, so changing a control on one page cannot update or invalidate
  # another page (and cannot create a cross-page update loop).
  spatial_new_state <- function() {
    reactiveValues(
      image = NULL,
      cell_filter_column = "__all__",
      cell_filter_groups = character(0),
      boundary = "__default__",
      overlap = TRUE,
      cell_size = 0.5,
      point_size = 1.6,
      stroke = 0,
      point_opacity = 1,
      crop = TRUE,
      image_opacity = 1,
      image_scale = NULL,
      segmentations = FALSE,
      dark_background = TRUE,
      axes = FALSE,
      coord_fixed = TRUE,
      flip_xy = "default",
      border_color = "#FFFFFF",
      border_width = 0.3,
      show_legend = TRUE,
      plot_mode = TRUE,
      hw_ratio = 0.9
    )
  }
  spatial_page_state <- list(
    SpatialCluster = spatial_new_state(),
    SpatialFeature = spatial_new_state(),
    SpatialLinked = spatial_new_state()
  )

  spatial_control_specs <- list(
    list(key = "image", suffix = "Image", type = "select"),
    list(key = "cell_filter_column", suffix = "CellFilterColumn", type = "select"),
    list(key = "cell_filter_groups", suffix = "CellFilterGroups", type = "picker"),
    list(key = "boundary", suffix = "Boundary", type = "picker"),
    list(key = "overlap", suffix = "Overlap", type = "checkbox"),
    list(key = "cell_size", suffix = "CellSize", type = "slider"),
    list(key = "point_size", suffix = "PointSize", type = "slider"),
    list(key = "stroke", suffix = "Stroke", type = "slider"),
    list(key = "point_opacity", suffix = "PointOpacity", type = "slider"),
    list(key = "crop", suffix = "Crop", type = "checkbox"),
    list(key = "image_opacity", suffix = "ImageOpacity", type = "slider"),
    list(key = "image_scale", suffix = "ImageScale", type = "select"),
    list(key = "segmentations", suffix = "Segmentations", type = "checkbox"),
    list(key = "dark_background", suffix = "DarkBackground", type = "checkbox"),
    list(key = "axes", suffix = "Axes", type = "checkbox"),
    list(key = "coord_fixed", suffix = "CoordFixed", type = "checkbox"),
    list(key = "flip_xy", suffix = "FlipXY", type = "select"),
    list(key = "border_color", suffix = "BorderColor", type = "colour"),
    list(key = "border_width", suffix = "BorderWidth", type = "slider"),
    list(key = "show_legend", suffix = "ShowLegend", type = "checkbox"),
    list(key = "plot_mode", suffix = "PlotMode", type = "checkbox"),
    list(key = "hw_ratio", suffix = "PlotHWRatio", type = "slider")
  )

  spatial_normalize_control <- function(key, value) {
    if (identical(key, "cell_filter_groups")) {
      if (is.null(value)) return(character(0))
      return(as.character(value))
    }
    if (identical(key, "boundary")) {
      if (is.null(value) || !length(value)) return("__default__")
      return(as.character(value))
    }
    value
  }

  # One observer per page and control: it writes only that page's state.
  for (spec in spatial_control_specs) {
    for (prefix in spatial_page_prefixes) {
      local({
        s <- spec
        p <- prefix
        id <- paste0(p, s$suffix)
        observeEvent(input[[id]], {
          raw <- input[[id]]
          if (is.null(raw) && !(s$key %in% c("cell_filter_groups", "boundary"))) return()
          value <- spatial_normalize_control(s$key, raw)
          st <- spatial_page_state[[p]]
          if (identical(st[[s$key]], value)) return()
          st[[s$key]] <- value
          if (identical(s$key, "image")) st$image_scale <- NULL
          if (identical(s$key, "cell_filter_column")) st$cell_filter_groups <- character(0)
        }, ignoreNULL = FALSE, ignoreInit = TRUE)
      })
    }
  }

  spatial_page_image <- function(prefix) {
    obj <- data$obj
    if (is.null(obj)) return(NULL)
    imgs <- spatial_images(obj)
    if (!length(imgs)) return(NULL)
    st <- spatial_page_state[[prefix]]
    nm <- st$image
    if (is.null(nm) || length(nm) != 1L || is.na(nm) || !nzchar(nm) || !(nm %in% imgs)) {
      nm <- spatial_default_image(obj)
    }
    if (is.null(nm) || !length(nm) || is.na(nm) || !nzchar(nm)) return(NULL)
    as.character(nm)[1]
  }

  spatial_page_info <- function(prefix) {
    obj <- data$obj
    nm <- spatial_page_image(prefix)
    if (is.null(obj) || is.null(nm)) return(NULL)
    spatial_image_info(obj, nm)
  }

  # Reset per-object selections on every page when the object changes; the
  # appearance settings stay independent per page.
  observeEvent(data$obj, {
    for (p in spatial_page_prefixes) {
      st <- spatial_page_state[[p]]
      st$image <- NULL
      st$image_scale <- NULL
      st$cell_filter_column <- "__all__"
      st$cell_filter_groups <- character(0)
      st$boundary <- "__default__"
    }
  }, ignoreInit = TRUE)

  spatial_available <- reactive({
    object_has_spatial_data(data$obj)
  })
  output$spatial_has_images <- reactive({
    isTRUE(spatial_available())
  })
  output$spatial_image_kind <- reactive({
    info <- spatial_page_info("SpatialCluster")
    if (is.null(info)) "none" else info$kind
  })
  output$spatial_has_segmentations <- reactive({
    info <- spatial_page_info("SpatialCluster")
    isTRUE(info$has_segmentations)
  })
  output$spatial_has_molecules <- reactive({
    info <- spatial_page_info("SpatialCluster")
    isTRUE(info$has_molecules)
  })
  outputOptions(output, "spatial_has_images", suspendWhenHidden = FALSE)
  outputOptions(output, "spatial_image_kind", suspendWhenHidden = FALSE)
  outputOptions(output, "spatial_has_segmentations", suspendWhenHidden = FALSE)
  outputOptions(output, "spatial_has_molecules", suspendWhenHidden = FALSE)

  spatial_image_choices <- reactive({
    obj <- data$obj
    if (is.null(obj)) return(NULL)
    imgs <- spatial_images(obj)
    if (!length(imgs)) return(NULL)
    infos <- lapply(imgs, function(nm) spatial_image_info(obj, nm))
    labels <- vapply(infos, function(x) {
      n <- if (is.null(x) || is.na(x$n_coords)) "?" else format(x$n_coords, big.mark = ",")
      sprintf("%s  [%s, %s coords]", x$name, paste(x$class, collapse = "/"), n)
    }, character(1))
    list(imgs = imgs, choices = stats::setNames(imgs, labels))
  })

  spatial_info_note_ui <- function(info) {
    if (is.null(info)) return(NULL)
    n <- if (is.na(info$n_coords)) "?" else format(info$n_coords, big.mark = ",")
    parts <- c(paste0(paste(info$class, collapse = "/"), " | ", n, " coords"),
               if (!is.na(info$assay) && nzchar(info$assay)) paste0("assay ", info$assay) else NULL,
               if (isTRUE(info$has_molecules)) paste0("molecules: ", length(info$molecule_features), " genes") else NULL)
    slow_img <- length(info$img_dim) == 2L && all(is.finite(info$img_dim)) && max(info$img_dim) > 3000
    warn <- character(0)
    if (slow_img) {
      warn <- c(warn, sprintf("The object stores a high-resolution tissue image (%s x %s px). Each render can take 10-35 s; set 'Tissue image opacity' to 0 for fast rendering (~1 s).",
                              format(info$img_dim[1]), format(info$img_dim[2])))
    } else if (!is.na(info$n_coords) && info$n_coords > 200000) {
      warn <- c(warn, sprintf("Large image (%s spots / cells): each render can take several seconds.", n))
    }
    if (isTRUE(info$has_segmentations) && !is.na(info$n_coords) && info$n_coords > 50000) {
      warn <- c(warn, sprintf("Drawing cell segmentations for %s cells can take ~30 s or more; use a zoomed image for a quick preview.", n))
    }
    if (!is.null(info$spot_issue)) {
      reason_txt <- switch(info$spot_issue,
        equals_scale_factor = "it equals the hires/lowres scale factor",
        too_small = "it is far too small",
        missing = "it is missing or invalid",
        info$spot_issue)
      cur <- if (is.finite(info$spot_current)) format(info$spot_current, digits = 4) else "NA"
      exp <- if (is.finite(info$spot_expected)) format(round(info$spot_expected, 1), nsmall = 1) else "?"
      warn <- c(warn, sprintf("This Visium image stores an invalid scale.factors$spot (%s; %s). Spot sizes would be nearly invisible. The viewer applies a display-only correction using a spot diameter of about %s px derived from the spot spacing; correct scale.factors$spot in the object to fix it permanently.",
                              cur, reason_txt, exp))
    }
    div(class = "se-note-box",
        p(paste(parts, collapse = " | "), class = "se-note-text"),
        if (length(warn)) {
          tags$div(lapply(warn, function(w) {
            p(w, class = "se-note-text", style = "margin-top: 4px; color: #92400E;")
          }))
        })
  }

  # ---- Per-page dynamic UI outputs ----
  for (prefix in spatial_page_prefixes) {
    local({
      p <- prefix
      output[[paste0(p, "ImageKind")]] <- reactive({
        info <- spatial_page_info(p)
        if (is.null(info)) "none" else info$kind
      })
      output[[paste0(p, "HasSegmentations")]] <- reactive({
        info <- spatial_page_info(p)
        isTRUE(info$has_segmentations)
      })
      output[[paste0(p, "HasMolecules")]] <- reactive({
        info <- spatial_page_info(p)
        isTRUE(info$has_molecules)
      })
      outputOptions(output, paste0(p, "ImageKind"), suspendWhenHidden = FALSE)
      outputOptions(output, paste0(p, "HasSegmentations"), suspendWhenHidden = FALSE)
      outputOptions(output, paste0(p, "HasMolecules"), suspendWhenHidden = FALSE)

      output[[paste0(p, "Image.UI")]] <- renderUI({
        ch <- spatial_image_choices()
        if (is.null(ch)) return(NULL)
        if (verbose) { message("SeuratExplorer: preparing ", p, "Image.UI...") }
        st <- spatial_page_state[[p]]
        nm <- isolate(st$image)
        if (is.null(nm) || length(nm) != 1L || is.na(nm) || !(nm %in% ch$imgs)) {
          nm <- spatial_default_image(data$obj)
        }
        selectInput(spatial_ids(p, "Image"), "Image / FOV:", choices = ch$choices, selected = nm)
      })
      output[[paste0(p, "InfoNote.UI")]] <- renderUI(spatial_info_note_ui(spatial_page_info(p)))

      output[[paste0(p, "CellFilterColumn.UI")]] <- renderUI({
        info <- spatial_page_info(p)
        if (is.null(info) || !identical(info$kind, "fov")) return(NULL)
        opts <- data$cluster_options
        if (!length(opts)) {
          return(div(class = "se-note-box",
                     p("No discrete metadata column was found, so cells cannot be filtered by group.",
                       class = "se-note-text")))
        }
        st <- spatial_page_state[[p]]
        col <- isolate(st$cell_filter_column)
        choices <- c(stats::setNames("__all__", "All cells"), opts)
        if (is.null(col) || length(col) != 1L || is.na(col) ||
            !(identical(col, "__all__") || col %in% opts)) col <- "__all__"
        selectInput(spatial_ids(p, "CellFilterColumn"), "Show only cells from column:",
                    choices = choices, selected = col)
      })

      output[[paste0(p, "CellFilterGroups.UI")]] <- renderUI({
        info <- spatial_page_info(p)
        if (is.null(info) || !identical(info$kind, "fov")) return(NULL)
        obj <- data$obj
        if (is.null(obj)) return(NULL)
        st <- spatial_page_state[[p]]
        col <- st$cell_filter_column
        if (is.null(col) || length(col) != 1L || is.na(col) || !nzchar(col) ||
            identical(col, "__all__") || !(col %in% colnames(obj@meta.data))) return(NULL)
        v <- obj@meta.data[[col]]
        lv <- if (is.factor(v)) levels(droplevels(v)) else sort(unique(as.character(v[!is.na(v)])))
        lv <- lv[!is.na(lv) & nzchar(lv)]
        if (!length(lv)) {
          return(div(class = "se-note-box",
                     p("This column has no non-missing values.", class = "se-note-text")))
        }
        cur <- isolate(st$cell_filter_groups)
        sel <- if (!is.null(cur) && length(cur)) intersect(as.character(cur), lv) else character(0)
        shinyWidgets::pickerInput(spatial_ids(p, "CellFilterGroups"),
                                  "Show only these groups (empty = all cells):",
                                  choices = lv,
                                  selected = if (length(sel)) sel else NULL,
                                  multiple = TRUE,
                                  options = shinyWidgets::pickerOptions(actionsBox = TRUE, size = 10,
                                                                         selectedTextFormat = "count > 3",
                                                                         liveSearch = length(lv) > 10))
      })

      output[[paste0(p, "ImageScale.UI")]] <- renderUI({
        info <- spatial_page_info(p)
        if (is.null(info) || !identical(info$kind, "spatial") || !length(info$scales)) return(NULL)
        scales <- info$scales
        st <- spatial_page_state[[p]]
        cur <- isolate(st$image_scale)
        selected <- if (!is.null(cur) && length(cur) == 1L && cur %in% scales) cur else NA_character_
        if (is.na(selected)) {
          selected <- spatial_guess_scale(data$obj, info)
          if (is.na(selected) || !(selected %in% scales)) selected <- scales[1]
        }
        selectInput(spatial_ids(p, "ImageScale"), "Image scale:", choices = scales, selected = selected)
      })

      output[[paste0(p, "Boundary.UI")]] <- renderUI({
        info <- spatial_page_info(p)
        if (is.null(info) || !identical(info$kind, "fov")) return(NULL)
        default_label <- if (!is.na(info$default_boundary)) paste0("Default (", info$default_boundary, ")") else "Default"
        choices <- c(stats::setNames("__default__", default_label))
        if (length(info$boundaries)) {
          choices <- c(choices, stats::setNames(info$boundaries, info$boundaries))
        }
        st <- spatial_page_state[[p]]
        cur <- isolate(st$boundary)
        cur <- if (is.null(cur) || !length(cur)) "__default__" else as.character(cur)
        valid <- intersect(cur, unname(choices))
        selected <- if (length(valid) && !("__default__" %in% valid)) valid else "__default__"
        shinyWidgets::pickerInput(spatial_ids(p, "Boundary"), "Boundary layer(s):",
                                  choices = choices, selected = selected, multiple = TRUE,
                                  options = shinyWidgets::pickerOptions(actionsBox = TRUE, size = 10,
                                                                         selectedTextFormat = "count > 2"))
      })
    })
  }

  # ---- Cluster page ----
  output$SpatialClusterResolution.UI <- renderUI({
    obj <- data$obj
    if (is.null(obj)) return(NULL)
    if (verbose) { message("SeuratExplorer: preparing SpatialClusterResolution.UI...") }
    if (length(data$cluster_options) == 0) {
      return(div(class = "se-note-box",
                 p("No discrete metadata column was found. Clusters are coloured by the object's current identities.",
                   class = "se-note-text")))
    }
    current <- isolate(input$SpatialClusterResolution)
    selected <- if (!is.null(current) && length(current) == 1L && current %in% data$cluster_options) {
      current
    } else if (!is.null(data$cluster_default) && data$cluster_default %in% data$cluster_options) {
      data$cluster_default
    } else {
      data$cluster_options[1]
    }
    selectInput("SpatialClusterResolution", "Cluster Resolution:",
                choices = data$cluster_options, selected = selected)
  })

  # Levels of a cluster column ("ident" or a metadata column), in plotting order.
  spatial_cluster_levels <- function(obj, cluster_col) {
    if (is.null(obj) || is.null(cluster_col) || length(cluster_col) != 1L ||
        is.na(cluster_col) || !nzchar(cluster_col)) return(character(0))
    lv <- if (identical(cluster_col, "ident")) {
      levels(SeuratObject::Idents(obj))
    } else if (cluster_col %in% colnames(obj@meta.data)) {
      v <- obj@meta.data[[cluster_col]]
      if (is.factor(v)) levels(v) else sort(unique(as.character(v[!is.na(v)])))
    } else {
      character(0)
    }
    lv[!is.na(lv) & nzchar(lv)]
  }

  output$SpatialClusterHighlightedClusters.UI <- renderUI({
    obj <- data$obj
    if (is.null(obj)) return(NULL)
    if (verbose) { message("SeuratExplorer: preparing SpatialClusterHighlightedClusters.UI...") }
    col <- input$SpatialClusterResolution
    if (is.null(col) || length(col) != 1L || is.na(col) || !nzchar(col) ||
        !(col %in% colnames(obj@meta.data))) {
      col <- data$cluster_default
    }
    if (is.null(col) || length(col) != 1L || is.na(col) || !nzchar(col) ||
        !(col %in% colnames(obj@meta.data))) {
      col <- data$cluster_options[1]
    }
    lv <- if (!is.null(col) && length(col) == 1L && !is.na(col) && nzchar(col) &&
              col %in% colnames(obj@meta.data)) {
      spatial_cluster_levels(obj, col)
    } else {
      spatial_cluster_levels(obj, "ident")
    }
    if (!length(lv)) return(NULL)
    current <- isolate(input$SpatialClusterHighlightedClusters)
    sel <- if (!is.null(current) && length(current)) intersect(as.character(current), lv) else character(0)
    shinyWidgets::pickerInput("SpatialClusterHighlightedClusters", "Highlight clusters:",
                              choices = lv,
                              selected = if (length(sel)) sel else NULL,
                              multiple = TRUE,
                              options = shinyWidgets::pickerOptions(actionsBox = TRUE, size = 10,
                                                                     selectedTextFormat = "count > 3",
                                                                     liveSearch = length(lv) > 10))
  })

  # Molecule list parsing for FOV overlays on the Cluster page.
  molecules_spatial <- reactiveValues(current = character(0), missing = character(0))
  observe({
    input$SpatialClusterMolecules
    info <- spatial_page_info("SpatialCluster")
    if (is.null(info) || !isTRUE(info$has_molecules)) {
      if (length(isolate(molecules_spatial$current)) || length(isolate(molecules_spatial$missing))) {
        molecules_spatial$current <- character(0)
        molecules_spatial$missing <- character(0)
      }
      return()
    }
    res <- spatial_match_names(input$SpatialClusterMolecules, info$molecule_features)
    if (!identical(sort(isolate(molecules_spatial$current)), sort(res$valid)) ||
        !identical(sort(isolate(molecules_spatial$missing)), sort(res$missing))) {
      molecules_spatial$current <- res$valid
      molecules_spatial$missing <- res$missing
    }
  })

  output$SpatialClusterMolsNote.UI <- renderUI({
    info <- spatial_page_info("SpatialCluster")
    if (is.null(info) || !isTRUE(info$has_molecules)) return(NULL)
    mols <- molecules_spatial$current
    missing <- molecules_spatial$missing
    nm <- suppressWarnings(as.numeric(input$SpatialClusterNmol))
    if (!length(nm) || !is.finite(nm) || nm < 1) nm <- 10000
    msg <- character(0)
    if (length(missing)) {
      msg <- c(msg, paste0("Not found in this image's molecule layer (ignored): ",
                           paste(missing, collapse = ", "), "."))
    }
    if (!length(mols)) {
      if (length(missing)) {
        msg <- c(msg, "No valid molecules entered; the cell plot is shown without molecules.")
      }
    } else {
      total <- length(mols) * nm
      if (total > 50000) {
        msg <- c(msg, sprintf("Up to %s molecule points requested (%d genes x %s); rendering may take longer.",
                              format(total, big.mark = ","), length(mols), format(nm, big.mark = ",")))
      }
      msg <- c(msg, paste0("Available molecule genes: ", length(info$molecule_features), "."))
      if (isTRUE(input$SpatialClusterHideCellColors)) {
        msg <- c(msg, "Cell colours are hidden (group.by = NA).")
      }
      fcol <- spatial_page_state[["SpatialCluster"]]$cell_filter_column
      fgrp <- spatial_page_state[["SpatialCluster"]]$cell_filter_groups
      if (!is.null(fcol) && length(fcol) == 1L && !is.na(fcol) && !identical(fcol, "__all__") &&
          !is.null(fgrp) && length(fgrp) > 0) {
        msg <- c(msg, "Molecule overlay is not restricted by the cell selection (Seurat behaviour).")
      }
    }
    if (!length(msg)) return(NULL)
    div(class = "se-note-box",
        tags$div(lapply(msg, function(x) {
          p(x, class = "se-note-text", style = "color: #92400E; margin-top: 2px;")
        })))
  })

  output$SpatialClusterMolsColors.UI <- renderUI({
    info <- spatial_page_info("SpatialCluster")
    if (is.null(info) || !isTRUE(info$has_molecules)) return(NULL)
    mols <- molecules_spatial$current
    if (!length(mols)) {
      return(p("Enter valid molecules first; colours can be chosen afterwards.",
               style = "font-size: 11px; color: #5C636A; margin: 0;"))
    }
    if (length(mols) > 8) {
      return(p("More than 8 molecules: the automatic Set1 palette is used.",
               style = "font-size: 11px; color: #5C636A; margin: 0;"))
    }
    pal <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#FFFF33", "#A65628", "#F781BF")
    tags$div(lapply(seq_along(mols), function(i) {
      colourpicker::colourInput(paste0("SpatialClusterMolColor_", i),
                                paste0("Color for ", mols[i], ":"),
                                value = pal[i], showColour = "both",
                                palette = "square", width = "100%")
    }))
  })

  # ---- Feature page ----
  output$SpatialFeatureAssays.UI <- renderUI({
    req(data$assays_slots_options)
    if (verbose) { message("SeuratExplorer: preparing SpatialFeatureAssays.UI...") }
    assays_options <- filter_assay(assay_info = data$assays_slots_options,
                                   allowed_slots = assay_allowed_slots[['SpatialFeatureAssay']])
    if (!length(assays_options)) {
      return(div(class = "se-note-box",
                 p("This object has no assay with an expression layer that can be plotted.",
                   class = "se-note-text")))
    }
    info <- spatial_page_info("SpatialFeature")
    img_assay <- if (!is.null(info) && !is.na(info$assay) && nzchar(info$assay)) info$assay else NULL
    # Visium-style images belong to one assay and the two assays may hold
    # different cells (e.g. 8 um bins vs cell polygons), so start at the
    # image's own assay. FOV images carry the raw load assay (e.g. Xenium)
    # while expression is usually analysed in the default assay (e.g. SCT), so
    # keep the object's default assay for FOV. A manual choice stays until the
    # image changes again.
    preferred <- if (!is.null(info) && identical(info$kind, "spatial") && !is.null(img_assay)) img_assay else data$assay_default
    selected <- if (!is.null(preferred) && preferred %in% assays_options) {
      preferred
    } else if (!is.null(img_assay) && img_assay %in% assays_options) {
      img_assay
    } else if (!is.null(data$assay_default) && data$assay_default %in% assays_options) {
      data$assay_default
    } else {
      assays_options[1]
    }
    selectInput("SpatialFeatureAssay", "Assay:", choices = assays_options, selected = selected)
  })

  output$SpatialFeatureAssayNote.UI <- renderUI({
    info <- spatial_page_info("SpatialFeature")
    if (is.null(info) || !identical(info$kind, "spatial")) return(NULL)
    sel <- input$SpatialFeatureAssay
    if (is.null(sel) || length(sel) != 1L || is.na(sel) || is.na(info$assay) ||
        !nzchar(info$assay) || identical(sel, info$assay)) return(NULL)
    div(class = "se-note-box",
        p(sprintf("The image '%s' belongs to assay '%s', and the two assays may not share cells. If the plot reports that no cells were found, switch the assay back to '%s'.",
                  info$name, info$assay, info$assay), class = "se-note-text"))
  })

  output$SpatialFeatureAssaySlots.UI <- renderUI({
    info <- spatial_page_info("SpatialFeature")
    if (!is.null(info) && identical(info$kind, "fov")) {
      return(div(class = "se-note-box",
                 p("FOV feature plots read expression from the selected assay's data layer; counts is used automatically when no data layer is present.",
                   class = "se-note-text")))
    }
    req(input$SpatialFeatureAssay)
    if (verbose) { message("SeuratExplorer: preparing SpatialFeatureAssaySlots.UI...") }
    slot_choices <- filter_slot(assay_info = data$assays_slots_options,
                                assay_selected = input$SpatialFeatureAssay,
                                allowed_slots = assay_allowed_slots[['SpatialFeatureAssay']])
    if (!length(slot_choices)) {
      return(div(class = "se-note-box",
                 p("The selected assay has no usable expression layer.", class = "se-note-text")))
    }
    selectInput("SpatialFeatureSlot", "Slot:", choices = slot_choices,
                selected = if ('data' %in% slot_choices) 'data' else slot_choices[1])
  })

  # inform extra qc options for Gene symbol input
  output$SpatialFeaturehints.UI <- renderUI({
    if (length(data$extra_qc_options) == 0) {
      NULL
    } else if (length(data$extra_qc_options) > 10) {
      div(class = "se-note-box",
          p(paste0("Also supports: ", paste0(c(data$extra_qc_options[1:10], '...'), collapse = " ")),
            class = "se-note-text"))
    } else {
      div(class = "se-note-box",
          p(paste0("Also supports: ", paste0(data$extra_qc_options, collapse = " ")),
            class = "se-note-text"))
    }
  })

  # refresh the parsed feature cache when the gene input or the loaded data changes
  features_spatial <- reactiveValues(features_current = NA)
  observe({
    input$SpatialFeatureGeneSymbol
    req(data$obj, input$SpatialFeatureAssay)
    assay <- input$SpatialFeatureAssay
    if (!(assay %in% SeuratObject::Assays(data$obj))) return()
    features_input <- CheckGene(InputGene = input$SpatialFeatureGeneSymbol,
                                GeneLibrary = c(rownames(data$obj@assays[[assay]]),
                                                data$extra_qc_options))
    if (!identical(sort(isolate(features_spatial$features_current)), sort(features_input))) {
      features_spatial$features_current <- features_input
    }
  })

  # ---- Per-page plot builder ----
  spatial_build_plot <- function(mode = c("cluster", "feature"), plot_id, dims) {
    mode <- match.arg(mode)
    if (verbose) { message("SeuratExplorer: preparing ", plot_id, "...") }
    prefix <- if (identical(mode, "cluster")) "SpatialCluster" else "SpatialFeature"
    st <- spatial_page_state[[prefix]]
    if (isTRUE(st$plot_mode)) {
      plot_w <- num_or(session$clientData[[paste0("output_", plot_id, "_width")]], 800)
      plot_h <- plot_w * num_or(st$hw_ratio, 0.9)
    } else {
      plot_w <- num_or(dims$width, 800)
      plot_h <- num_or(dims$height, 720)
    }
    empty_result <- function() list(p = empty_plot, width = plot_w, height = plot_h)

    obj <- data$obj
    if (is.null(obj)) return(empty_result())
    info <- spatial_page_info(prefix)
    if (is.null(info)) return(empty_result())

    # Boundary selection: "__default__" (or nothing) means the image default;
    # otherwise one or more boundary names, validated against the image.
    boundary_sel <- st$boundary
    boundary_sel <- if (is.null(boundary_sel)) character(0) else as.character(boundary_sel)
    boundary_sel <- boundary_sel[!is.na(boundary_sel) & nzchar(boundary_sel)]
    invalid_boundary <- identical(info$kind, "fov") && length(boundary_sel) &&
      !("__default__" %in% boundary_sel) && length(info$boundaries) &&
      any(!(boundary_sel %in% info$boundaries))
    boundary_opt <- if (!length(boundary_sel) || "__default__" %in% boundary_sel || invalid_boundary) {
      "__default__"
    } else {
      boundary_sel
    }

    opts <- list(
      crop = isTRUE(st$crop),
      alpha = spatial_clamp01(st$point_opacity, 1),
      pt_size = num_or(st$point_size, 1.6),
      size = num_or(st$cell_size, 0.5),
      stroke = num_or(st$stroke, 0),
      image_alpha = spatial_clamp01(st$image_opacity, 1),
      label = identical(mode, "cluster") && isTRUE(input$SpatialClusterShowLabel),
      label_size = num_or(input$SpatialClusterLabelSize, 5),
      repel = identical(mode, "cluster") && isTRUE(input$SpatialClusterLabelRepel),
      plot_segmentations = isTRUE(st$segmentations) && isTRUE(info$has_segmentations),
      dark_background = isTRUE(st$dark_background),
      axes = isTRUE(st$axes),
      coord_fixed = isTRUE(st$coord_fixed),
      flip_xy = st$flip_xy,
      boundary = boundary_opt,
      overlap = isTRUE(st$overlap),
      border_color = st$border_color,
      border_size = max(spatial_num(st$border_width, 0.3), 0)
    )
    img_scale <- st$image_scale
    if (!is.null(img_scale) && length(img_scale) == 1L && !is.na(img_scale) && img_scale %in% info$scales) {
      opts$image_scale <- img_scale
    } else {
      opts$image_scale <- spatial_guess_scale(obj, info)
    }

    # FOV cell filter (per page)
    opts$cells <- NULL
    cell_filter_error <- NULL
    if (identical(info$kind, "fov")) {
      fcol <- st$cell_filter_column
      fgrp <- st$cell_filter_groups
      if (!is.null(fcol) && length(fcol) == 1L && !is.na(fcol) && nzchar(fcol) &&
          !identical(fcol, "__all__") && fcol %in% colnames(obj@meta.data) &&
          !is.null(fgrp) && length(fgrp) > 0) {
        vals <- obj@meta.data[[fcol]]
        keep <- !is.na(vals) & as.character(vals) %in% as.character(fgrp)
        cells <- colnames(obj)[keep]
        if (length(cells)) {
          # Some FOV images only cover part of the object (e.g. a cropped zoom
          # FOV); keep only cells that belong to the selected image.
          img <- tryCatch(obj[[info$name]], error = function(e) NULL)
          coords <- if (!is.null(img)) {
            tryCatch(SeuratObject::GetTissueCoordinates(img, which = "centroids"),
                     error = function(e) NULL)
          } else NULL
          if (!is.null(coords) && "cell" %in% colnames(coords)) {
            cells <- intersect(cells, as.character(coords$cell))
          }
        }
        if (!length(cells)) {
          cell_filter_error <- sprintf("No cells match the selected groups in column '%s' (or none are present in this image). Pick other groups or clear the selection.", fcol)
        } else {
          opts$cells <- cells
        }
      }
    }

    if (!is.null(cell_filter_error)) {
      p <- structure(list(message = cell_filter_error), class = "spatial_plot_error")
    } else if (identical(mode, "cluster")) {
      cluster_col <- input$SpatialClusterResolution
      if (is.null(cluster_col) || length(cluster_col) != 1L || is.na(cluster_col) ||
          !nzchar(cluster_col) || !(cluster_col %in% colnames(obj@meta.data))) {
        cluster_col <- data$cluster_default
      }
      if (is.null(cluster_col) || length(cluster_col) != 1L || is.na(cluster_col) ||
          !(cluster_col %in% colnames(obj@meta.data))) {
        cluster_col <- data$cluster_options[1]
      }
      if (is.null(cluster_col) || length(cluster_col) != 1L || is.na(cluster_col) ||
          !(cluster_col %in% colnames(obj@meta.data))) {
        cluster_col <- "ident"
      }
      opts$group <- cluster_col
      # Custom cluster colours, ordered like the levels used for plotting
      color_map <- get_cluster_color_map(data, cluster_col)
      lv <- spatial_cluster_levels(obj, cluster_col)
      if (length(opts$cells) && length(lv)) {
        # ImageDimPlot only draws the filtered cells; keep colour vectors
        # aligned with the levels that actually remain in the filtered data.
        idx <- match(opts$cells, colnames(obj))
        kept <- if (identical(cluster_col, "ident")) {
          as.character(SeuratObject::Idents(obj)[idx])
        } else {
          as.character(obj@meta.data[[cluster_col]][idx])
        }
        lv <- lv[lv %in% unique(kept)]
      }
      if (!is.null(color_map) && length(lv)) {
        opts$cols <- unname(complete_cluster_colors(color_map, lv))
      }
      # Highlight clusters: selected groups keep their colours, everything
      # else is drawn in light grey (the grouping is rebuilt on a local copy
      # by spatial_plot_dispatch; the stored object is never modified).
      hl_sel <- input$SpatialClusterHighlightedClusters
      if (!is.null(hl_sel) && length(hl_sel)) {
        hl_sel <- as.character(hl_sel)
        hl_sel <- hl_sel[!is.na(hl_sel) & nzchar(hl_sel)]
      } else {
        hl_sel <- character(0)
      }
      if (length(hl_sel) && length(lv)) {
        hl_lv <- lv[lv %in% hl_sel]
        if (length(hl_lv)) {
          pal <- stats::setNames(unname(complete_cluster_colors(color_map, lv)), lv)
          opts$highlight_groups <- hl_lv
          opts$highlight_palette <- pal
        }
      }
      # Molecule overlay (FOV images with a molecules layer)
      if (identical(info$kind, "fov")) {
        mols <- molecules_spatial$current
        if (length(mols)) {
          opts$molecules <- mols
          opts$nmols <- num_or(input$SpatialClusterNmol, 10000)
          opts$mols_size <- num_or(input$SpatialClusterMolsSize, 0.1)
          opts$mols_alpha <- spatial_clamp01(input$SpatialClusterMolsAlpha, 1)
          opts$group_off <- isTRUE(input$SpatialClusterHideCellColors)
          if (isTRUE(input$SpatialClusterCustomMolsCols) && length(mols) <= 8) {
            ids <- paste0("SpatialClusterMolColor_", seq_along(mols))
            ccs <- vapply(ids, function(id) {
              v <- input[[id]]
              if (is.null(v) || !length(v) || is.na(v) || !nzchar(v)) "" else as.character(v)[1]
            }, character(1))
            if (all(nzchar(ccs))) opts$mols_cols <- unname(ccs)
          }
        }
      }
      p <- tryCatch(
        spatial_plot_dispatch(obj, info, mode = "cluster", opts = opts),
        error = function(e) {
          structure(list(message = spatial_error_message(e, info, "cluster")),
                    class = "spatial_plot_error")
        }
      )
    } else {
      genes <- features_spatial$features_current
      if (!length(genes) || any(is.na(genes))) return(empty_result())
      preferred_assay <- if (identical(info$kind, "spatial") && !is.na(info$assay) && nzchar(info$assay)) {
        info$assay
      } else {
        data$assay_default
      }
      assay <- input$SpatialFeatureAssay
      if (is.null(assay) || length(assay) != 1L || is.na(assay) ||
          !(assay %in% SeuratObject::Assays(obj))) {
        assay <- preferred_assay
      }
      if (is.null(assay) || length(assay) != 1L || is.na(assay) ||
          !(assay %in% SeuratObject::Assays(obj))) {
        assay <- if (!is.na(info$assay) && nzchar(info$assay)) info$assay else data$assay_default
      }
      if (is.null(assay) || length(assay) != 1L || is.na(assay) ||
          !(assay %in% SeuratObject::Assays(obj))) {
        assay <- SeuratObject::Assays(obj)[1]
      }
      genes <- genes[genes %in% c(rownames(obj[[assay]]), data$extra_qc_options)]
      if (!length(genes)) return(empty_result())
      opts$features <- genes
      opts$min_cutoff <- if (!is.null(input$SpatialFeatureMinCutoff) && is.numeric(input$SpatialFeatureMinCutoff) &&
                             input$SpatialFeatureMinCutoff > 0) paste0("q", round(input$SpatialFeatureMinCutoff)) else NA
      opts$max_cutoff <- if (!is.null(input$SpatialFeatureMaxCutoff) && is.numeric(input$SpatialFeatureMaxCutoff) &&
                             input$SpatialFeatureMaxCutoff < 100) paste0("q", round(input$SpatialFeatureMaxCutoff)) else NA
      pre_error <- NULL
      if (identical(info$kind, "fov")) {
        if (isTRUE(input$SpatialFeatureBlend)) {
          if (length(genes) != 2L) {
            pre_error <- sprintf("Blending needs exactly two genes; you entered %d. Add or remove genes (or turn off Blend).", length(genes))
          } else {
            opts$blend <- TRUE
            opts$blend_threshold <- spatial_clamp01(input$SpatialFeatureBlendThreshold, 0.5)
            neg <- input$SpatialFeatureBlendNegativeColor
            f1c <- input$SpatialFeatureBlendFeature1Color
            f2c <- input$SpatialFeatureBlendFeature2Color
            if (is.null(neg) || !nzchar(neg)) neg <- "#D3D3D3"
            if (is.null(f1c) || !nzchar(f1c)) f1c <- "#FF0000"
            if (is.null(f2c) || !nzchar(f2c)) f2c <- "#00FF00"
            opts$cols <- c(neg, f1c, f2c)
          }
        } else {
          low <- input$SpatialFeatureLowColor
          high <- input$SpatialFeatureHighColor
          if (is.null(low) || !nzchar(low)) low <- "#E5E5E5"
          if (is.null(high) || !nzchar(high)) high <- "#FF0000"
          opts$cols <- c(low, high)
        }
      } else {
        # SpatialFeaturePlot has no `cols` argument; the slot must exist
        slots <- filter_slot(assay_info = data$assays_slots_options,
                             assay_selected = assay,
                             allowed_slots = assay_allowed_slots[['SpatialFeatureAssay']])
        slot <- input$SpatialFeatureSlot
        if (is.null(slot) || length(slot) != 1L || is.na(slot) || !nzchar(slot) ||
            !(slot %in% slots)) {
          slot <- if ("data" %in% slots) "data" else if (length(slots)) slots[1] else NA_character_
        }
        if (is.na(slot) || !nzchar(slot)) return(empty_result())
        opts$slot <- slot
      }
      if (!is.null(pre_error)) {
        p <- structure(list(message = pre_error), class = "spatial_plot_error")
      } else {
        p <- tryCatch(
          spatial_plot_dispatch(obj, info, mode = "feature", opts = opts, assay = assay),
          error = function(e) {
            structure(list(message = spatial_error_message(e, info, "feature",
                                                           assay = assay,
                                                           slot = if (!is.null(opts$slot)) opts$slot else NA)),
                      class = "spatial_plot_error")
          }
        )
      }
    }

    if (inherits(p, "spatial_plot_error")) {
      p <- spatial_error_plot(p$message)
    } else if (identical(st$show_legend, FALSE) &&
               !(identical(mode, "feature") && identical(info$kind, "fov") && isTRUE(input$SpatialFeatureBlend))) {
      # BlendMap is a separate patchwork panel that theme/guides cannot hide
      # (verified), so the blend branch always keeps its colour key.
      p <- spatial_hide_legend(p)
    }
    list(p = p, width = plot_w, height = plot_h)
  }

  # ---- Per-page plot outputs, resize handlers and downloads ----
  spatial_page_meta <- list(
    spatialclusterplot = list(mode = "cluster", prefix = "SpatialCluster", download = "downloadspatialclusterplot"),
    spatialfeatureplot = list(mode = "feature", prefix = "SpatialFeature", download = "downloadspatialfeatureplot")
  )
  spatial_dims_store <- list(
    spatialclusterplot = reactiveValues(width = 800, height = 720),
    spatialfeatureplot = reactiveValues(width = 800, height = 720)
  )
  for (plot_id in names(spatial_page_meta)) {
    local({
      pid <- plot_id
      meta <- spatial_page_meta[[pid]]
      dims <- spatial_dims_store[[pid]]
      st <- spatial_page_state[[meta$prefix]]
      observeEvent(input[[paste0(pid, "_width")]], {
        req(input[[paste0(pid, "_width")]])
        dims$width <- input[[paste0(pid, "_width")]]
      }, ignoreNULL = TRUE, ignoreInit = TRUE)
      observeEvent(input[[paste0(pid, "_height")]], {
        req(input[[paste0(pid, "_height")]])
        dims$height <- input[[paste0(pid, "_height")]]
      }, ignoreNULL = TRUE, ignoreInit = TRUE)
      output[[paste0(pid, "_resizable_ui")]] <- renderUI({
        obj <- data$obj
        if (is.null(obj)) return(NULL)
        if (!length(spatial_images(obj))) {
          return(div(class = "se-empty-state",
                     div(style = "max-width: 560px;",
                         tags$strong("No spatial images found."),
                         tags$p("This object has no entries in its images slot (typical for dissociated scRNA-seq objects). Load a Visium, Visium HD, Xenium or Slide-seq object to use this page.",
                                style = "margin: 6px 0 0 0; font-size: 12px;"))))
        }
        if (isTRUE(st$plot_mode)) {
          withSpinner(plotOutput(pid, height = "auto"), hide.ui = FALSE)
        } else {
          create_resizable_plot_ui(plot_id = pid, initial_width = 800, initial_height = 720)
        }
      })
      output[[pid]] <- renderPlot({
        res <- spatial_build_plot(meta$mode, plot_id = pid, dims = dims)
        store_plot(plot_cache, pid, res$p, res$width, res$height)
        return(res$p)
      }, height = function() {
        if (isTRUE(st$plot_mode)) {
          num_or(session$clientData[[paste0("output_", pid, "_width")]], 800) *
            num_or(st$hw_ratio, 0.9)
        } else {
          if (is.null(dims$height)) 720 else dims$height
        }
      })
      output[[meta$download]] <- downloadHandler(
        filename = function() paste0(pid, ".pdf"),
        content = function(file) {
          save_cached_plot(plot_cache, pid, file)
        })
    })
  }

  ################################ Linked Spatial Plot (BETA)
  # Native reimplementation of Seurat::LinkedDimPlot() as an embedded page:
  # standard Shiny brush/click/hover events on two ggplot panels (UMAP +
  # spatial). No miniUI / runGadget, no Seurat internal plotting functions.
  spatial_linked_reductions <- function() {
    obj <- data$obj
    if (is.null(obj)) return(character(0))
    reds <- tryCatch(SeuratObject::Reductions(obj), error = function(e) character(0))
    opts <- data$reduction_options
    if (length(opts)) {
      vals <- unname(as.character(opts))
      vals <- vals[vals %in% reds]
      if (length(vals)) return(vals)
    }
    reds
  }

  spatial_linked_ready <- reactive({
    obj <- data$obj
    if (is.null(obj)) return(FALSE)
    length(spatial_images(obj)) > 0 && length(spatial_linked_reductions()) > 0
  })
  output$spatial_linked_ready <- reactive(spatial_linked_ready())
  outputOptions(output, "spatial_linked_ready", suspendWhenHidden = FALSE)

  output$SpatialLinkedReduction.UI <- renderUI({
    reds <- spatial_linked_reductions()
    if (!length(reds)) {
      return(div(class = "se-note-box",
                 p("No dimensionality reduction found in this object. Run UMAP / t-SNE / PCA first or load an object that already has one.",
                   class = "se-note-text")))
    }
    current <- isolate(input$SpatialLinkedReduction)
    selected <- if (!is.null(current) && length(current) == 1L && current %in% reds) {
      current
    } else if (!is.null(data$reduction_default) && data$reduction_default %in% reds) {
      data$reduction_default
    } else {
      reds[1]
    }
    selectInput("SpatialLinkedReduction", "Reduction:", choices = reds, selected = selected)
  })

  output$SpatialLinkedDims.UI <- renderUI({
    obj <- data$obj
    if (is.null(obj)) return(NULL)
    reds <- spatial_linked_reductions()
    if (!length(reds)) return(NULL)
    red <- input$SpatialLinkedReduction
    if (is.null(red) || length(red) != 1L || is.na(red) || !(red %in% reds)) red <- reds[1]
    emb <- tryCatch(SeuratObject::Embeddings(obj[[red]]), error = function(e) NULL)
    if (is.null(emb) || ncol(emb) < 1L) return(NULL)
    n <- ncol(emb)
    # 2-D embeddings (UMAP, t-SNE, ...) always plot Dim 1 vs Dim 2, so the
    # axis selectors are only useful for reductions with more dimensions (PCA).
    if (n <= 2L) return(NULL)
    choices <- stats::setNames(as.character(seq_len(n)), colnames(emb))
    cur1 <- isolate(input$SpatialLinkedDim1)
    cur2 <- isolate(input$SpatialLinkedDim2)
    sel1 <- if (!is.null(cur1) && length(cur1) == 1L && cur1 %in% names(choices)) cur1 else "1"
    sel2 <- if (!is.null(cur2) && length(cur2) == 1L && cur2 %in% names(choices)) cur2 else if (n >= 2L) "2" else "1"
    tagList(
      selectInput("SpatialLinkedDim1", "Dim 1 (x-axis):", choices = choices, selected = sel1),
      selectInput("SpatialLinkedDim2", "Dim 2 (y-axis):", choices = choices, selected = sel2)
    )
  })

  output$SpatialLinkedGroup.UI <- renderUI({
    obj <- data$obj
    if (is.null(obj)) return(NULL)
    opts <- data$cluster_options
    choices <- c("Current identities (ident)" = "ident")
    if (length(opts)) choices <- c(choices, opts)
    current <- isolate(input$SpatialLinkedGroup)
    selected <- if (!is.null(current) && length(current) == 1L && current %in% unname(choices)) {
      current
    } else if (!is.null(data$cluster_default) && data$cluster_default %in% colnames(obj@meta.data)) {
      data$cluster_default
    } else {
      "ident"
    }
    selectInput("SpatialLinkedGroup", "Group (colour):", choices = choices, selected = selected)
  })

  output$SpatialLinkedSpatialSize.UI <- renderUI({
    info <- spatial_page_info("SpatialLinked")
    is_fov <- !is.null(info) && identical(info$kind, "fov")
    if (is_fov) {
      sliderInput("SpatialLinkedSpatialSize", "Cell point size:", min = 0.05, max = 5, value = 0.5, step = 0.05)
    } else {
      sliderInput("SpatialLinkedSpatialSize", "Spot point size:", min = 0.05, max = 30, value = 1.6, step = 0.05)
    }
  })

  # Effective flip_xy for the Linked spatial panel (FOV images only, like the
  # other spatial pages): "true" / "false" override; "default" follows Seurat's
  # orientation rule (FOVs whose coords_x_orientation slot is "vertical").
  spatial_linked_flip_xy <- function(info) {
    val <- input$SpatialLinkedFlipXY
    if (is.null(val) || length(val) != 1L || is.na(val) || !nzchar(val)) val <- "default"
    if (identical(val, "true") || isTRUE(val)) return(TRUE)
    if (identical(val, "false") || identical(val, FALSE)) return(FALSE)
    isTRUE(identical(info$orientation, "vertical"))
  }

  spatial_linked_prep <- reactive({
    obj <- data$obj
    if (is.null(obj)) return(list(error = "No object loaded."))
    info <- spatial_page_info("SpatialLinked")
    if (is.null(info)) return(list(error = "No spatial image is selected."))
    reds <- spatial_linked_reductions()
    if (!length(reds)) return(list(error = "No dimensionality reduction found in this object."))
    red <- input$SpatialLinkedReduction
    if (is.null(red) || length(red) != 1L || is.na(red) || !(red %in% reds)) red <- reds[1]
    emb <- tryCatch(SeuratObject::Embeddings(obj[[red]]), error = function(e) NULL)
    if (is.null(emb) || ncol(emb) < 2L) {
      return(list(error = "The selected reduction needs at least two dimensions."))
    }
    dim1 <- suppressWarnings(as.integer(input$SpatialLinkedDim1))
    dim2 <- suppressWarnings(as.integer(input$SpatialLinkedDim2))
    if (ncol(emb) <= 2L) {
      # No axis selectors are shown for 2-D embeddings; always use Dim 1 vs 2
      # so stale selections from a previously loaded multi-dim reduction
      # cannot leak in.
      dim1 <- 1L
      dim2 <- 2L
    } else {
      if (length(dim1) != 1L || is.na(dim1) || dim1 < 1L || dim1 > ncol(emb)) dim1 <- 1L
      if (length(dim2) != 1L || is.na(dim2) || dim2 < 1L || dim2 > ncol(emb)) dim2 <- 2L
    }

    img <- tryCatch(obj[[info$name]], error = function(e) NULL)
    if (is.null(img)) return(list(error = "The selected image was not found in the object."))
    if (identical(info$kind, "fov")) {
      co <- tryCatch(SeuratObject::GetTissueCoordinates(img, which = "centroids"),
                     error = function(e) NULL)
    } else {
      sc <- spatial_page_state[["SpatialLinked"]]$image_scale
      if (is.null(sc) || length(sc) != 1L || is.na(sc) || !nzchar(sc) || !(sc %in% info$scales)) {
        sc <- spatial_guess_scale(obj, info)
      }
      co <- NULL
      if (!is.na(sc) && nzchar(sc)) {
        co <- tryCatch(SeuratObject::GetTissueCoordinates(img, scale = sc),
                       error = function(e) NULL)
      }
      if (is.null(co)) {
        co <- tryCatch(SeuratObject::GetTissueCoordinates(img), error = function(e) NULL)
      }
    }
    if (is.null(co)) return(list(error = "Could not read tissue coordinates for this image."))
    xy <- spatial_coords_xy(co)
    cell_ids <- if ("cell" %in% colnames(co)) as.character(co$cell) else rownames(co)
    if (is.null(xy) || is.null(cell_ids) || nrow(xy) != length(cell_ids)) {
      return(list(error = "Tissue coordinates are not in the expected format."))
    }
    common <- intersect(cell_ids, rownames(emb))
    if (!length(common)) {
      return(list(error = "The cells of this image and the cells of the reduction do not overlap."))
    }
    idx_co <- match(common, cell_ids)
    sp_x <- as.numeric(xy[idx_co, 1])
    sp_y <- as.numeric(xy[idx_co, 2])
    dp_x <- as.numeric(emb[common, dim1])
    dp_y <- as.numeric(emb[common, dim2])

    group_col <- input$SpatialLinkedGroup
    if (is.null(group_col) || length(group_col) != 1L || is.na(group_col) || !nzchar(group_col) ||
        (!identical(group_col, "ident") && !(group_col %in% colnames(obj@meta.data)))) {
      group_col <- if (!is.null(data$cluster_default) && data$cluster_default %in% colnames(obj@meta.data)) {
        data$cluster_default
      } else {
        "ident"
      }
    }
    if (identical(group_col, "ident")) {
      group <- as.character(SeuratObject::Idents(obj)[common])
      lv <- levels(SeuratObject::Idents(obj))
    } else {
      group <- as.character(obj@meta.data[common, group_col])
      v <- obj@meta.data[[group_col]]
      lv <- if (is.factor(v)) levels(v) else sort(unique(as.character(v[!is.na(v)])))
    }
    group[is.na(group)] <- "NA"
    lv <- lv[!is.na(lv) & nzchar(lv)]
    lv_present <- lv[lv %in% unique(group)]
    if (!length(lv_present)) lv_present <- sort(unique(group))
    color_map <- get_cluster_color_map(data, group_col)
    palette <- stats::setNames(unname(complete_cluster_colors(color_map, lv_present)), lv_present)

    plot_data <- data.frame(cell = common, sp_x = sp_x, sp_y = sp_y,
                            dp_x = dp_x, dp_y = dp_y, group = group,
                            stringsAsFactors = FALSE)
    good <- is.finite(plot_data$sp_x) & is.finite(plot_data$sp_y) &
      is.finite(plot_data$dp_x) & is.finite(plot_data$dp_y)
    plot_data <- plot_data[good, , drop = FALSE]
    if (!nrow(plot_data)) {
      return(list(error = "No cells have both image coordinates and reduction values."))
    }
    list(error = NULL, data = plot_data, info = info, img = img,
         reduction = red, dim1 = dim1, dim2 = dim2,
         dim_names = colnames(emb)[c(dim1, dim2)],
         group_col = group_col, levels = lv_present, palette = palette,
         flip_xy = identical(info$kind, "fov") && spatial_linked_flip_xy(info),
         n_total = nrow(plot_data))
  })

  spatial_linked_selected <- reactiveVal(character(0))
  spatial_linked_reset_state <- function() {
    spatial_linked_selected(character(0))
    try(session$resetBrush("dim_brush"), silent = TRUE)
    try(session$resetBrush("sp_brush"), silent = TRUE)
  }
  # Any change of object / reduction / dims / image / group clears selection.
  observe({
    prep <- spatial_linked_prep()
    spatial_linked_selected(character(0))
    try(session$resetBrush("dim_brush"), silent = TRUE)
    try(session$resetBrush("sp_brush"), silent = TRUE)
  })

  # The spatial panel plots x = sp_x, y = sp_y normally and x = sp_y,
  # y = sp_x when flip_xy is active. Shiny reports interaction coordinates in
  # the data space of the drawn axes, so the variable names simply follow the
  # mapping instead of transforming the coordinates.
  spatial_linked_spatial_vars <- function(prep) {
    if (isTRUE(prep$flip_xy)) c("sp_y", "sp_x") else c("sp_x", "sp_y")
  }
  spatial_linked_group_selection <- function(prep, cell) {
    grp <- prep$data$group[match(cell, prep$data$cell)]
    if (is.na(grp)) return(character(0))
    prep$data$cell[prep$data$group == grp]
  }

  observeEvent(input$dim_brush, {
    b <- input$dim_brush
    if (is.null(b) || is.null(b$xmin) || is.null(b$xmax) || is.null(b$ymin) || is.null(b$ymax)) return()
    prep <- spatial_linked_prep()
    if (!is.null(prep$error)) return()
    sel <- tryCatch(
      shiny::brushedPoints(prep$data, b, allRows = TRUE, xvar = "dp_x", yvar = "dp_y")$selected_,
      error = function(e) logical(0)
    )
    if (!length(sel)) return()
    spatial_linked_selected(prep$data$cell[sel])
    try(session$resetBrush("sp_brush"), silent = TRUE)
  })

  observeEvent(input$sp_brush, {
    b <- input$sp_brush
    if (is.null(b) || is.null(b$xmin) || is.null(b$xmax) || is.null(b$ymin) || is.null(b$ymax)) return()
    prep <- spatial_linked_prep()
    if (!is.null(prep$error)) return()
    sp_vars <- spatial_linked_spatial_vars(prep)
    bx <- sort(c(b$xmin, b$xmax))
    by <- sort(c(b$ymin, b$ymax))
    b$xmin <- bx[1]
    b$xmax <- bx[2]
    b$ymin <- by[1]
    b$ymax <- by[2]
    sel <- tryCatch(
      shiny::brushedPoints(prep$data, b, allRows = TRUE,
                           xvar = sp_vars[1], yvar = sp_vars[2])$selected_,
      error = function(e) logical(0)
    )
    if (!length(sel)) return()
    spatial_linked_selected(prep$data$cell[sel])
    try(session$resetBrush("dim_brush"), silent = TRUE)
  })

  observeEvent(input$dim_click, {
    pt <- input$dim_click
    if (is.null(pt) || is.null(pt$x) || is.null(pt$y)) return()
    prep <- spatial_linked_prep()
    if (!is.null(prep$error)) return()
    hit <- tryCatch(
      shiny::nearPoints(prep$data, pt, threshold = 10, maxpoints = 1, xvar = "dp_x", yvar = "dp_y"),
      error = function(e) NULL
    )
    if (is.null(hit) || !nrow(hit)) return()
    spatial_linked_selected(spatial_linked_group_selection(prep, hit$cell[1]))
    try(session$resetBrush("dim_brush"), silent = TRUE)
    try(session$resetBrush("sp_brush"), silent = TRUE)
  })

  observeEvent(input$sp_click, {
    pt <- input$sp_click
    if (is.null(pt) || is.null(pt$x) || is.null(pt$y)) return()
    prep <- spatial_linked_prep()
    if (!is.null(prep$error)) return()
    sp_vars <- spatial_linked_spatial_vars(prep)
    hit <- tryCatch(
      shiny::nearPoints(prep$data, pt, threshold = 10, maxpoints = 1,
                        xvar = sp_vars[1], yvar = sp_vars[2]),
      error = function(e) NULL
    )
    if (is.null(hit) || !nrow(hit)) return()
    spatial_linked_selected(spatial_linked_group_selection(prep, hit$cell[1]))
    try(session$resetBrush("dim_brush"), silent = TRUE)
    try(session$resetBrush("sp_brush"), silent = TRUE)
  })

  observeEvent(input$SpatialLinkedReset, {
    spatial_linked_reset_state()
  })

  spatial_linked_hover <- reactive({
    prep <- spatial_linked_prep()
    if (!is.null(prep$error)) return(NULL)
    hit <- NULL
    if (!is.null(input$dim_hover) && !is.null(input$dim_hover$x) && !is.null(input$dim_hover$y)) {
      hit <- tryCatch(
        shiny::nearPoints(prep$data, input$dim_hover, threshold = 10, maxpoints = 1, xvar = "dp_x", yvar = "dp_y"),
        error = function(e) NULL
      )
    } else if (!is.null(input$sp_hover) && !is.null(input$sp_hover$x) && !is.null(input$sp_hover$y)) {
      sp_vars <- spatial_linked_spatial_vars(prep)
      hit <- tryCatch(
        shiny::nearPoints(prep$data, input$sp_hover, threshold = 10, maxpoints = 1,
                          xvar = sp_vars[1], yvar = sp_vars[2]),
        error = function(e) NULL
      )
    }
    if (is.null(hit) || !nrow(hit)) return(NULL)
    hit[1, , drop = FALSE]
  })

  output$spatialLinkedInfo <- renderPrint({
    h <- spatial_linked_hover()
    if (is.null(h)) {
      cat("")
    } else {
      cat("Cell: ", as.character(h$cell[1]), " | Group: ", as.character(h$group[1]), sep = "")
    }
  })

  output$spatialLinkedSelectionSummary <- renderText({
    prep <- spatial_linked_prep()
    if (!is.null(prep$error)) return("")
    sel <- prep$data$cell %in% spatial_linked_selected()
    if (!any(sel)) return("none (brush a region or click a point)")
    paste0(sum(sel), " cells / ", length(unique(prep$data$group[sel])), " groups")
  })

  spatial_linked_plots <- reactive({
    prep <- spatial_linked_prep()
    if (!is.null(prep$error)) return(list(error = prep$error))
    df <- prep$data
    sel <- df$cell %in% spatial_linked_selected()
    grey_unsel <- isTRUE(input$SpatialLinkedGreyUnselected)
    unsel_alpha <- spatial_clamp01(input$SpatialLinkedUnselectedAlpha, 0.1)
    any_sel <- any(sel)
    df$alpha_plot <- if (any_sel) ifelse(sel, 1, unsel_alpha) else rep(1, nrow(df))
    df$fill_plot <- if (grey_unsel && any_sel) ifelse(sel, df$group, "__other__") else df$group
    palette <- prep$palette
    fill_values <- c(palette, "__other__" = "grey80")
    lv <- prep$levels
    show_legend <- !identical(input$SpatialLinkedShowLegend, FALSE)
    dim_size <- num_or(input$SpatialLinkedDimPointSize, 1)
    flip_xy <- isTRUE(prep$flip_xy)

    p_dim <- ggplot2::ggplot(df, ggplot2::aes(x = .data$dp_x, y = .data$dp_y)) +
      ggplot2::geom_point(ggplot2::aes(fill = .data$fill_plot, alpha = .data$alpha_plot),
                          shape = 21, size = dim_size, stroke = 0, colour = "white") +
      ggplot2::scale_fill_manual(values = fill_values, limits = lv, drop = FALSE, na.value = "grey80") +
      ggplot2::scale_alpha_identity() +
      ggplot2::coord_fixed() +
      ggplot2::theme_bw() +
      ggplot2::labs(x = prep$dim_names[1], y = prep$dim_names[2], fill = prep$group_col)
    if (isTRUE(input$SpatialLinkedShowLabel)) {
      lab_groups <- unique(df$group)
      lab_groups <- c(intersect(prep$levels, lab_groups), setdiff(lab_groups, prep$levels))
      if (length(lab_groups)) {
        lab_df <- data.frame(
          group = lab_groups,
          dp_x = unname(vapply(lab_groups, function(g) {
            stats::median(df$dp_x[df$group == g], na.rm = TRUE)
          }, numeric(1))),
          dp_y = unname(vapply(lab_groups, function(g) {
            stats::median(df$dp_y[df$group == g], na.rm = TRUE)
          }, numeric(1))),
          stringsAsFactors = FALSE
        )
        lab_df <- lab_df[is.finite(lab_df$dp_x) & is.finite(lab_df$dp_y), , drop = FALSE]
        if (nrow(lab_df)) {
          p_dim <- p_dim + ggplot2::geom_text(
            data = lab_df,
            mapping = ggplot2::aes(x = .data$dp_x, y = .data$dp_y, label = .data$group),
            inherit.aes = FALSE,
            size = num_or(input$SpatialLinkedLabelSize, 4),
            colour = "black",
            show.legend = FALSE
          )
        }
      }
    }
    if (!show_legend) p_dim <- p_dim + ggplot2::theme(legend.position = "none")

    sp_size <- num_or(input$SpatialLinkedSpatialSize,
                      if (identical(prep$info$kind, "fov")) 0.5 else 1.6)
    p_sp <- ggplot2::ggplot(
      df,
      if (flip_xy) ggplot2::aes(x = .data$sp_y, y = .data$sp_x)
      else ggplot2::aes(x = .data$sp_x, y = .data$sp_y)
    )
    if (identical(prep$info$kind, "spatial")) {
      img <- prep$img
      img_arr <- tryCatch(methods::slot(img, "image"), error = function(e) NULL)
      img_h <- if (!is.null(img_arr) && length(dim(img_arr)) >= 2L) dim(img_arr)[1] else NA_integer_
      img_w <- if (!is.null(img_arr) && length(dim(img_arr)) >= 2L) dim(img_arr)[2] else NA_integer_
      if (!is.na(img_w) && !is.na(img_h)) {
        if (!identical(input$SpatialLinkedCrop, FALSE)) {
          xlim <- range(df$sp_x, na.rm = TRUE)
          ylim <- range(df$sp_y, na.rm = TRUE)
          if (diff(xlim) == 0) xlim <- xlim + c(-1, 1)
          if (diff(ylim) == 0) ylim <- ylim + c(-1, 1)
          pad_x <- 0.02 * diff(xlim); pad_y <- 0.02 * diff(ylim)
          xlim <- c(max(0, xlim[1] - pad_x), min(img_w, xlim[2] + pad_x))
          ylim <- c(max(0, ylim[1] - pad_y), min(img_h, ylim[2] + pad_y))
        } else {
          xlim <- c(0, img_w)
          ylim <- c(0, img_h)
        }
        p_sp <- p_sp + ggplot2::annotation_raster(img_arr, xmin = 0, xmax = img_w,
                                                  ymin = 0, ymax = img_h, interpolate = TRUE)
        p_sp <- p_sp +
          ggplot2::geom_point(ggplot2::aes(fill = .data$fill_plot, alpha = .data$alpha_plot),
                              shape = 21, size = sp_size, stroke = 0, colour = "white") +
          ggplot2::scale_fill_manual(values = fill_values, limits = lv, drop = FALSE, na.value = "grey80") +
          ggplot2::scale_alpha_identity() +
          ggplot2::scale_x_continuous(limits = xlim, expand = c(0, 0)) +
          ggplot2::scale_y_reverse(limits = ylim, expand = c(0, 0)) +
          ggplot2::coord_fixed() +
          ggplot2::theme_void() +
          ggplot2::theme(legend.position = "none", plot.margin = ggplot2::margin(4, 4, 4, 4))
      } else {
        p_sp <- p_sp +
          ggplot2::geom_point(ggplot2::aes(fill = .data$fill_plot, alpha = .data$alpha_plot),
                              shape = 21, size = sp_size, stroke = 0, colour = "white") +
          ggplot2::scale_fill_manual(values = fill_values, limits = lv, drop = FALSE, na.value = "grey80") +
          ggplot2::scale_alpha_identity() +
          ggplot2::coord_fixed() +
          ggplot2::theme_void() +
          ggplot2::theme(legend.position = "none")
      }
    } else {
      p_sp <- p_sp +
        ggplot2::geom_point(ggplot2::aes(fill = .data$fill_plot, alpha = .data$alpha_plot),
                            shape = 21, size = sp_size, stroke = 0, colour = "white") +
        ggplot2::scale_fill_manual(values = fill_values, limits = lv, drop = FALSE, na.value = "grey80") +
        ggplot2::scale_alpha_identity()
      if (!flip_xy) p_sp <- p_sp + ggplot2::scale_y_reverse()
      p_sp <- p_sp +
        ggplot2::coord_fixed() +
        ggplot2::theme(legend.position = "none")
      if (isTRUE(input$SpatialLinkedAxes)) {
        p_sp <- p_sp + ggplot2::theme_bw() + ggplot2::theme(legend.position = "none") +
          ggplot2::labs(x = if (flip_xy) "y" else "x", y = if (flip_xy) "x" else "y")
      } else {
        p_sp <- p_sp + ggplot2::theme_void() + ggplot2::theme(legend.position = "none")
      }
      if (isTRUE(input$SpatialLinkedDarkBackground)) {
        p_sp <- p_sp +
          ggplot2::theme(panel.background = ggplot2::element_rect(fill = "black", colour = NA),
                         plot.background = ggplot2::element_rect(fill = "black", colour = NA))
      }
    }
    list(error = NULL, dim = p_dim, spatial = p_sp)
  })

  output$SpatialLinkedContent.UI <- renderUI({
    obj <- data$obj
    if (is.null(obj)) return(NULL)
    if (!length(spatial_images(obj))) {
      return(div(class = "se-empty-state",
                 div(style = "max-width: 560px;",
                     tags$strong("No spatial images found."),
                     tags$p("This object has no entries in its images slot. Load a Visium, Visium HD, Xenium or Slide-seq object to use this page.",
                            style = "margin: 6px 0 0 0; font-size: 12px;"))))
    }
    if (!length(spatial_linked_reductions())) {
      return(div(class = "se-empty-state",
                 div(style = "max-width: 560px;",
                     tags$strong("No dimensionality reduction found."),
                     tags$p("This page links a reduction (UMAP, t-SNE or PCA) with the tissue image. Run a reduction first or load an object that already has one.",
                            style = "margin: 6px 0 0 0; font-size: 12px;"))))
    }
    stacked <- identical(input$SpatialLinkedLayout, "stacked")
    plot_width <- if (stacked) 12 else 6
    plot_height <- if (stacked) "640px" else "520px"
    tagList(
      fluidRow(
        column(plot_width,
               plotOutput("spatialLinkedDimPlot", height = plot_height,
                          brush = shiny::brushOpts(id = "dim_brush", delay = 150, delayType = "debounce", clip = TRUE, resetOnNew = FALSE),
                          click = shiny::clickOpts(id = "dim_click", clip = TRUE),
                          hover = shiny::hoverOpts(id = "dim_hover", delay = 100, delayType = "debounce", clip = TRUE, nullOutside = TRUE))),
        column(plot_width,
               plotOutput("spatialLinkedSpatialPlot", height = plot_height,
                          brush = shiny::brushOpts(id = "sp_brush", delay = 150, delayType = "debounce", clip = TRUE, resetOnNew = FALSE),
                          click = shiny::clickOpts(id = "sp_click", clip = TRUE),
                          hover = shiny::hoverOpts(id = "sp_hover", delay = 100, delayType = "debounce", clip = TRUE, nullOutside = TRUE)))
      ),
      fluidRow(
        column(7,
               div(style = "margin-top: 8px;",
                   tags$strong("Selection: "),
                   textOutput("spatialLinkedSelectionSummary", inline = TRUE),
                   div(style = "margin-top: 6px;", verbatimTextOutput("spatialLinkedInfo")))
        ),
        column(5,
               div(style = "margin-top: 8px; display: flex; gap: 8px; flex-wrap: wrap; justify-content: flex-end;",
                   actionButton("SpatialLinkedReset", "Reset selection", class = "btn-default btn-action"),
                   downloadButton("downloadSpatialLinkedSelection", "Download selected cells CSV", class = "btn-default btn-action"),
                   downloadButton("downloadSpatialLinkedPdf", "Download current view PDF", class = "btn-default btn-action"))
        )
      )
    )
  })

  output$spatialLinkedDimPlot <- renderPlot({
    pl <- spatial_linked_plots()
    if (!is.null(pl$error)) return(spatial_error_plot(pl$error))
    pl$dim
  })
  output$spatialLinkedSpatialPlot <- renderPlot({
    pl <- spatial_linked_plots()
    if (!is.null(pl$error)) return(spatial_error_plot(pl$error))
    pl$spatial
  })

  output$downloadSpatialLinkedSelection <- downloadHandler(
    filename = function() "spatial_linked_selected_cells.csv",
    content = function(file) {
      prep <- spatial_linked_prep()
      if (!is.null(prep$error)) {
        utils::write.csv(data.frame(cell = character(0), group = character(0),
                                    x = numeric(0), y = numeric(0),
                                    dim1 = numeric(0), dim2 = numeric(0)),
                         file, row.names = FALSE)
        return(invisible(NULL))
      }
      sel <- prep$data$cell %in% spatial_linked_selected()
      out <- data.frame(cell = prep$data$cell[sel], group = prep$data$group[sel],
                        x = prep$data$sp_x[sel], y = prep$data$sp_y[sel],
                        dim1 = prep$data$dp_x[sel], dim2 = prep$data$dp_y[sel],
                        stringsAsFactors = FALSE)
      names(out)[5:6] <- prep$dim_names
      utils::write.csv(out, file, row.names = FALSE)
    })

  output$downloadSpatialLinkedPdf <- downloadHandler(
    filename = function() "spatial_linked_plots.pdf",
    content = function(file) {
      pl <- spatial_linked_plots()
      if (!is.null(pl$error)) {
        grDevices::pdf(file)
        grid::grid.newpage()
        grid::grid.text(pl$error)
        grDevices::dev.off()
        return(invisible(NULL))
      }
      stacked <- identical(input$SpatialLinkedLayout, "stacked")
      p <- tryCatch(patchwork::wrap_plots(pl$dim, pl$spatial, ncol = if (stacked) 1 else 2),
                    error = function(e) pl$dim)
      ggplot2::ggsave(file, p,
                      width = if (stacked) 10 else 12,
                      height = if (stacked) 14 else 6,
                      units = "in", dpi = 150, limitsize = FALSE)
    })

  ################################ Crop Spatial Region page ----

  # The Crop Spatial Region page keeps only the cells inside a rectangle drawn on the
  # tissue plot (or typed in as x / y bounds) and shares the cropped object with
  # every other page through data$obj. Only cells are removed (subset_Seurat),
  # which is also how Seurat subsets spatial objects; the stored tissue image is
  # left untouched. The pre-crop object is kept in data$crop_backup so the crop
  # can be undone until a new dataset is loaded.

  crop_page_bounds <- function() {
    v <- suppressWarnings(as.numeric(c(input$CropXmin, input$CropXmax, input$CropYmin, input$CropYmax)))
    if (length(v) != 4L || any(!is.finite(v))) return(NULL)
    if (v[1] == v[2] || v[3] == v[4]) return(NULL)
    list(xmin = min(v[1:2]), xmax = max(v[1:2]), ymin = min(v[3:4]), ymax = max(v[3:4]))
  }

  output$CropImage.UI <- renderUI({
    ch <- spatial_image_choices()
    if (is.null(ch)) return(NULL)
    sel <- isolate(input$CropImage)
    if (is.null(sel) || length(sel) != 1L || is.na(sel) || !nzchar(sel) || !(sel %in% ch$imgs)) {
      sel <- spatial_default_image(data$obj)
    }
    selectInput("CropImage", "Image / FOV:", choices = ch$choices, selected = sel)
  })

  crop_info <- reactive({
    obj <- data$obj
    ch <- spatial_image_choices()
    if (is.null(obj) || is.null(ch)) return(NULL)
    img <- input$CropImage
    if (is.null(img) || length(img) != 1L || is.na(img) || !nzchar(img) || !(img %in% ch$imgs)) {
      img <- spatial_default_image(obj)
    }
    if (is.null(img) || !nzchar(img)) return(NULL)
    spatial_image_info(obj, img)
  })

  output$CropInfoNote.UI <- renderUI({
    info <- crop_info()
    if (is.null(info)) return(NULL)
    spatial_info_note_ui(info)
  })

  # Coordinates of the cells / spots of the selected image, in the same
  # orientation the plot below uses: px / py are the axis values of the plot,
  # so a brush rectangle can be compared against them directly. flip_xy swaps
  # x and y for FOV images, following Seurat's orientation rule (the same one
  # the other spatial pages use by default).
  crop_prep <- reactive({
    obj <- data$obj
    if (is.null(obj)) return(list(error = "Load a Seurat object first."))
    info <- crop_info()
    if (is.null(info)) return(list(error = "The loaded object has no spatial image."))
    img <- tryCatch(obj[[info$name]], error = function(e) NULL)
    if (is.null(img)) return(list(error = sprintf("Image '%s' was not found in the object.", info$name)))
    if (identical(info$kind, "fov")) {
      co <- tryCatch(SeuratObject::GetTissueCoordinates(img, which = "centroids"), error = function(e) NULL)
    } else {
      sc <- spatial_guess_scale(obj, info)
      co <- NULL
      if (!is.null(sc) && length(sc) == 1L && !is.na(sc) && nzchar(sc)) {
        co <- tryCatch(SeuratObject::GetTissueCoordinates(img, scale = sc), error = function(e) NULL)
      }
      if (is.null(co)) {
        co <- tryCatch(SeuratObject::GetTissueCoordinates(img), error = function(e) NULL)
      }
    }
    if (is.null(co) || !nrow(co)) return(list(error = "Could not read tissue coordinates for this image."))
    cell_ids <- if ("cell" %in% colnames(co)) as.character(co$cell) else rownames(co)
    if (all(c("x", "y") %in% colnames(co))) {
      xy <- cbind(as.numeric(co$x), as.numeric(co$y))
    } else if (all(c("imagecol", "imagerow") %in% colnames(co))) {
      xy <- cbind(as.numeric(co$imagecol), as.numeric(co$imagerow))
    } else if (ncol(co) >= 2L) {
      xy <- cbind(as.numeric(co[[1]]), as.numeric(co[[2]]))
    } else {
      return(list(error = "Could not read tissue coordinates for this image."))
    }
    good <- is.finite(xy[, 1]) & is.finite(xy[, 2])
    if (!any(good)) return(list(error = "No plotted cell has usable coordinates."))
    cell_ids <- cell_ids[good]
    x <- xy[good, 1]
    y <- xy[good, 2]
    common <- intersect(cell_ids, colnames(obj))
    if (!length(common)) return(list(error = "None of the plotted cells of this image are in the object."))
    idx <- match(common, cell_ids)
    x <- x[idx]; y <- y[idx]

    group_col <- if (!is.null(data$cluster_default) && length(data$cluster_default) == 1L &&
                     data$cluster_default %in% colnames(obj@meta.data)) {
      data$cluster_default
    } else {
      "ident"
    }
    if (identical(group_col, "ident")) {
      group <- as.character(SeuratObject::Idents(obj)[common])
      lv <- levels(SeuratObject::Idents(obj))
    } else {
      group <- as.character(obj@meta.data[common, group_col])
      v <- obj@meta.data[[group_col]]
      lv <- if (is.factor(v)) levels(v) else sort(unique(as.character(v[!is.na(v)])))
    }
    group[is.na(group)] <- "NA"
    lv <- lv[!is.na(lv) & nzchar(lv)]
    lv_present <- lv[lv %in% unique(group)]
    if (!length(lv_present)) lv_present <- sort(unique(group))
    color_map <- get_cluster_color_map(data, group_col)
    palette <- stats::setNames(unname(complete_cluster_colors(color_map, lv_present)), lv_present)

    flip_xy <- identical(info$kind, "fov") && isTRUE(identical(info$orientation, "vertical"))
    px <- if (flip_xy) y else x
    py <- if (flip_xy) x else y
    df <- data.frame(cell = common, x = x, y = y, px = px, py = py,
                     group = group, stringsAsFactors = FALSE)
    list(error = NULL, data = df, img = img, info = info, flip_xy = flip_xy,
         group_col = group_col, levels = lv_present, palette = palette,
         n_obj = ncol(obj))
  })

  output$CropBounds.UI <- renderUI({
    prep <- crop_prep()
    if (!is.null(prep$error)) return(NULL)
    rx <- range(prep$data$px)
    ry <- range(prep$data$py)
    fmt <- function(v) signif(v, 8)
    tagList(
      div(style = "display: flex; gap: 8px;",
          div(style = "flex: 1 1 0; min-width: 0;",
              numericInput("CropXmin", "x min", value = fmt(rx[1]))),
          div(style = "flex: 1 1 0; min-width: 0;",
              numericInput("CropXmax", "x max", value = fmt(rx[2])))),
      div(style = "display: flex; gap: 8px;",
          div(style = "flex: 1 1 0; min-width: 0;",
              numericInput("CropYmin", "y min", value = fmt(ry[1]))),
          div(style = "flex: 1 1 0; min-width: 0;",
              numericInput("CropYmax", "y max", value = fmt(ry[2]))))
    )
  })

  # Dragging a rectangle on the plot copies its bounds into the numeric inputs,
  # which are the single source of truth of the region (the brush is only an
  # input method, so the numbers can also be typed in directly).
  observeEvent(input$CropRegionBrush, {
    b <- input$CropRegionBrush
    if (is.null(b)) return()
    v <- suppressWarnings(as.numeric(c(b$xmin, b$xmax, b$ymin, b$ymax)))
    if (length(v) != 4L || any(!is.finite(v))) return()
    updateNumericInput(session, "CropXmin", value = signif(min(v[1:2]), 8))
    updateNumericInput(session, "CropXmax", value = signif(max(v[1:2]), 8))
    updateNumericInput(session, "CropYmin", value = signif(min(v[3:4]), 8))
    updateNumericInput(session, "CropYmax", value = signif(max(v[3:4]), 8))
  })

  # TRUE when the x / y bounds already cover every plotted cell, i.e. there is
  # nothing for 'Reset selection' to clear. That is the case right after the
  # page opens and right after 'Crop object to region' (CropBounds.UI re-renders
  # for the cropped object and re-fills the bounds with its extent).
  crop_selection_full <- reactive({
    prep <- crop_prep()
    if (!is.null(prep$error)) return(TRUE)
    b <- crop_page_bounds()
    # Empty / half-typed bounds are not the full extent either: 'Reset
    # selection' is the way back to a usable region, so keep it enabled.
    if (is.null(b)) return(FALSE)
    rx <- range(prep$data$px)
    ry <- range(prep$data$py)
    tol <- 1e-6 * pmax(1, abs(c(rx, ry)))
    b$xmin <= rx[1] + tol[1] && b$xmax >= rx[2] - tol[2] &&
      b$ymin <= ry[1] + tol[3] && b$ymax >= ry[2] - tol[4]
  })

  # Reset selection: put the x / y bounds back to the full extent of the
  # plotted cells and clear the brush, i.e. the state the page starts in
  # (whole tissue, no rectangle). It only resets the region on this page -
  # a crop already applied to the object is undone with 'Restore loaded
  # object', not here. When the whole plot is already selected there is
  # nothing to do, so say so instead of staying silent - that is the state
  # right after 'Crop object to region', which re-fills the bounds from the
  # cropped object.
  observeEvent(input$CropRegionReset, {
    prep <- crop_prep()
    if (!is.null(prep$error)) {
      showNotification(prep$error, type = "warning", duration = 6)
      return()
    }
    if (isTRUE(crop_selection_full())) {
      showNotification("The whole plot is already selected - nothing to reset.",
                       type = "message", duration = 5)
      return()
    }
    rx <- range(prep$data$px)
    ry <- range(prep$data$py)
    fmt <- function(v) signif(v, 8)
    updateNumericInput(session, "CropXmin", value = fmt(rx[1]))
    updateNumericInput(session, "CropXmax", value = fmt(rx[2]))
    updateNumericInput(session, "CropYmin", value = fmt(ry[1]))
    updateNumericInput(session, "CropYmax", value = fmt(ry[2]))
    try(session$resetBrush("CropRegionBrush"), silent = TRUE)
    showNotification("Selection reset: the whole plot is selected.",
                     type = "message", duration = 4)
  })

  # Grey out 'Reset selection' while there is nothing to clear.
  observe({
    prep <- crop_prep()
    shinyjs::toggleState("CropRegionReset",
                         condition = is.null(prep$error) && !isTRUE(crop_selection_full()))
  })

  crop_region <- reactive({
    prep <- crop_prep()
    if (!is.null(prep$error)) return(list(error = prep$error))
    b <- crop_page_bounds()
    if (is.null(b)) {
      return(list(error = "Set x min / x max / y min / y max (or drag a rectangle on the plot)."))
    }
    keep <- prep$data$px >= b$xmin & prep$data$px <= b$xmax &
      prep$data$py >= b$ymin & prep$data$py <= b$ymax
    kept <- spatial_region_cells(prep$data, b$xmin, b$xmax, b$ymin, b$ymax)
    list(error = NULL, prep = prep, bounds = b, keep = keep, kept = kept)
  })

  output$CropRegionPlot <- renderPlot({
    prep <- crop_prep()
    if (!is.null(prep$error)) return(spatial_error_plot(prep$error))
    df <- prep$data
    reg <- crop_region()
    # A region that contains every plotted cell means there is no selection:
    # no rectangle and no dimming, which is what 'Reset selection' restores.
    has_region <- is.null(reg$error) && !all(reg$keep)
    flip_xy <- isTRUE(prep$flip_xy)
    df$in_region <- if (has_region) reg$keep else TRUE
    df$alpha_plot <- if (has_region) ifelse(df$in_region, 1, 0.16) else rep(0.95, nrow(df))
    df$fill_plot <- factor(df$group, levels = prep$levels)
    n_cells <- nrow(df)
    pt_size <- if (identical(prep$info$kind, "fov")) 0.5 else 1.6
    if (n_cells > 200000) pt_size <- min(pt_size, 0.25) else if (n_cells > 20000) pt_size <- min(pt_size, 0.6)

    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$px, y = .data$py))
    img_arr <- NULL
    if (identical(prep$info$kind, "spatial")) {
      img_arr <- tryCatch(methods::slot(prep$img, "image"), error = function(e) NULL)
    }
    raster_ok <- !is.null(img_arr) && length(dim(img_arr)) >= 2L
    if (raster_ok) {
      img_h <- dim(img_arr)[1]
      img_w <- dim(img_arr)[2]
      p <- p + ggplot2::annotation_raster(img_arr, xmin = 0, xmax = img_w,
                                          ymin = 0, ymax = img_h, interpolate = TRUE)
    }
    p <- p +
      ggplot2::geom_point(ggplot2::aes(fill = .data$fill_plot, alpha = .data$alpha_plot),
                          shape = 21, size = pt_size, stroke = 0, colour = "white") +
      ggplot2::scale_fill_manual(values = prep$palette, limits = prep$levels,
                                 drop = FALSE, na.value = "grey80") +
      ggplot2::scale_alpha_identity() +
      ggplot2::guides(fill = ggplot2::guide_legend(override.aes = list(size = 3, alpha = 1))) +
      ggplot2::labs(x = if (flip_xy) "y" else "x",
                    y = if (flip_xy) "x" else "y",
                    fill = prep$group_col) +
      ggplot2::theme_bw(base_size = 11) +
      ggplot2::theme(panel.grid = ggplot2::element_line(colour = "grey92", linewidth = 0.2))
    if (raster_ok) {
      p <- p +
        ggplot2::scale_x_continuous(limits = c(0, img_w), expand = c(0, 0)) +
        ggplot2::scale_y_reverse(limits = c(0, img_h), expand = c(0, 0))
    } else if (!flip_xy) {
      p <- p + ggplot2::scale_y_reverse()
    }
    if (has_region) {
      p <- p + ggplot2::annotate("rect",
                                 xmin = reg$bounds$xmin, xmax = reg$bounds$xmax,
                                 ymin = reg$bounds$ymin, ymax = reg$bounds$ymax,
                                 fill = NA, colour = "#DC2626", linewidth = 0.7,
                                 linetype = "dashed")
    }
    if (isTRUE(input$CropZoom) && has_region) {
      p <- p + ggplot2::coord_fixed(xlim = c(reg$bounds$xmin, reg$bounds$xmax),
                                    ylim = c(reg$bounds$ymin, reg$bounds$ymax))
    } else {
      p <- p + ggplot2::coord_fixed()
    }
    p
  })

  output$CropSummary.UI <- renderUI({
    reg <- crop_region()
    if (!is.null(reg$error)) {
      return(div(class = "se-note-box", p(reg$error, class = "se-note-text")))
    }
    prep <- reg$prep
    n_kept <- length(reg$kept)
    n_obj <- prep$n_obj
    n_plot <- nrow(prep$data)
    pct <- if (n_obj > 0) 100 * n_kept / n_obj else 0
    grp_n <- length(unique(prep$data$group[reg$keep]))
    lines <- sprintf("%s of %s cells are inside the region (%.1f%% of the object, %s groups).",
                     format(n_kept, big.mark = ","), format(n_obj, big.mark = ","), pct, grp_n)
    if (n_kept == 0L) {
      lines <- c(lines, "No cell is inside the region yet - adjust the rectangle or the x / y bounds.")
    }
    if (n_kept > 0L && n_kept < n_obj && n_plot < n_obj) {
      lines <- c(lines, sprintf("%s cells of the object have no coordinates in this image and will be removed as well.",
                                format(n_obj - n_plot, big.mark = ",")))
    }
    div(class = "se-note-box", lapply(lines, function(x) p(x, class = "se-note-text")))
  })

  output$CropState.UI <- renderUI({
    obj <- data$obj
    if (is.null(obj)) return(NULL)
    lines <- sprintf("Current object: %s cells.", format(ncol(obj), big.mark = ","))
    if (!is.null(data$crop_backup)) {
      lines <- c(lines, sprintf("Cropped from %s cells. 'Restore loaded object' goes back to that object.",
                                format(ncol(data$crop_backup), big.mark = ",")))
    } else {
      lines <- c(lines, "The object is still the one that was loaded.")
    }
    div(class = "se-note-box", lapply(lines, function(x) p(x, class = "se-note-text")))
  })

  observeEvent(input$CropApply, {
    reg <- crop_region()
    if (!is.null(reg$error)) {
      showNotification(reg$error, type = "warning", duration = 6)
      return()
    }
    kept <- reg$kept
    n_obj <- ncol(data$obj)
    if (!length(kept)) {
      showNotification("No cell is inside the selected region - nothing to crop.", type = "warning", duration = 6)
      return()
    }
    if (length(kept) >= n_obj) {
      showNotification("The region already covers every cell - nothing to crop.", type = "message", duration = 5)
      return()
    }
    showModal(modalDialog(
      title = "Crop the object to this region?",
      tags$p(sprintf("The object will keep %s of %s cells (%.1f%%); %s cells will be removed from every page.",
                     format(length(kept), big.mark = ","), format(n_obj, big.mark = ","),
                     100 * length(kept) / n_obj, format(n_obj - length(kept), big.mark = ","))),
      tags$p("You can undo this with 'Restore loaded object' on this page until a new dataset is loaded.",
             style = "font-size: 12px; color: #5C636A; margin-bottom: 0;"),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("CropApplyConfirm", "Crop object", class = "btn-warning")
      ),
      easyClose = TRUE
    ))
  })

  observeEvent(input$CropApplyConfirm, {
    removeModal()
    reg <- crop_region()
    if (!is.null(reg$error)) {
      showNotification(reg$error, type = "warning", duration = 6)
      return()
    }
    obj <- data$obj
    kept <- reg$kept
    if (!length(kept) || length(kept) >= ncol(obj)) return()
    cropped <- tryCatch(subset_Seurat(obj, cells = kept), error = function(e) e)
    if (inherits(cropped, "error")) {
      showNotification(paste0("Crop failed: ", conditionMessage(cropped)), type = "error", duration = 10)
      return()
    }
    if (is.null(cropped) || !inherits(cropped, "Seurat")) {
      showNotification("Crop failed: the cropped object is empty.", type = "error", duration = 10)
      return()
    }
    record <- list(
      time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      image = reg$prep$info$name,
      xmin = reg$bounds$xmin, xmax = reg$bounds$xmax,
      ymin = reg$bounds$ymin, ymax = reg$bounds$ymax,
      cells_before = ncol(obj), cells_after = ncol(cropped),
      flip_xy = isTRUE(reg$prep$flip_xy)
    )
    cropped <- tryCatch(seurat_crop_record_add(cropped, record), error = function(e) cropped)
    if (is.null(data$crop_backup)) data$crop_backup <- obj
    data$obj <- cropped
    data$version <- data$version + 1
    try(session$resetBrush("CropRegionBrush"), silent = TRUE)
    showNotification(sprintf("Cropped the object to %s cells inside the selected region.",
                             format(ncol(cropped), big.mark = ",")),
                     type = "message", duration = 6)
  })

  observeEvent(input$CropReset, {
    if (is.null(data$crop_backup)) {
      showNotification("Nothing to restore: the object has not been cropped in this session.",
                       type = "message", duration = 5)
      return()
    }
    showModal(modalDialog(
      title = "Restore the loaded object?",
      tags$p("All changes made since the first crop will be discarded and the object as loaded will come back."),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("CropResetConfirm", "Restore object", class = "btn-warning")
      ),
      easyClose = TRUE
    ))
  })

  observeEvent(input$CropResetConfirm, {
    removeModal()
    if (is.null(data$crop_backup)) return()
    obj <- data$crop_backup
    data$crop_backup <- NULL
    obj <- tryCatch(seurat_crop_record_clear(obj), error = function(e) obj)
    data$obj <- obj
    data$version <- data$version + 1
    try(session$resetBrush("CropRegionBrush"), silent = TRUE)
    showNotification(sprintf("Restored the object as loaded (%s cells).", format(ncol(obj), big.mark = ",")),
                     type = "message", duration = 6)
  })

  ################################ Violin Plot

  # define slot Choice UI
  output$VlnAssaySlots.UI <- renderUI({
    req(input$VlnAssay)
    if(verbose){message("SeuratExplorer: preparing VlnAssaySlots.UI...")}
    slot_choices <- filter_slot(assay_info = data$assays_slots_options,
                                assay_selected = input$VlnAssay,
                                allowed_slots = assay_allowed_slots[['VlnAssay']])
    if (!length(slot_choices)) return(NULL)
    selectInput("VlnSlot", "Slot:",
                choices = slot_choices,
                selected = if ('data' %in% slot_choices) 'data' else slot_choices[1])
  })

  # refresh the parsed feature cache when the gene input or the loaded data changes
  features_vlnplot <- reactiveValues(features_current = NA)

  observe({
    input$VlnGeneSymbol
    req(data$obj, input$VlnAssay)
    features_input <- CheckGene(InputGene = input$VlnGeneSymbol,
                                GeneLibrary =  c(rownames(data$obj@assays[[input$VlnAssay]]),
                                                 data$extra_qc_options))
    if (!identical(sort(isolate(features_vlnplot$features_current)), sort(features_input))) {
      features_vlnplot$features_current <- features_input
    }
  })

  # inform extra qc options for Gene symbol input
  output$Vlnhints.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing Vlnhints.UI...")}
    if (length(data$extra_qc_options) == 0) {
      NULL
    } else if(length(data$extra_qc_options) > 10){
      div(
        class = "se-note-box",
        p(paste0("Also supports: ", paste0(c(data$extra_qc_options[1:10], '...'), collapse = " ")),
          class = "se-note-text")
      )
    } else{
      div(
        class = "se-note-box",
        p(paste0("Also supports: ", paste0(data$extra_qc_options, collapse = " ")),
          class = "se-note-text")
      )
    }
  })

  # define the idents used
  output$VlnIdentsSelected.UI <- renderUI({
    req(input$VlnClusterResolution)
    req(input$VlnClusterResolution %in% colnames(data$obj@meta.data))
    if(verbose){message("SeuratExplorer: preparing VlnIdentsSelected.UI...")}
    shinyWidgets::pickerInput(inputId = "VlnIdentsSelected", label = "Clusters Used:",
                              choices = levels(data$obj@meta.data[,input$VlnClusterResolution]),
                              selected = levels(data$obj@meta.data[,input$VlnClusterResolution]),
                              options = shinyWidgets::pickerOptions(actionsBox = TRUE,
                                                                    size = 10,
                                                                    selectedTextFormat = "count > 3"),
                              multiple = TRUE)
  })

  # define Split Choice UI
  output$VlnSplitBy.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing VlnSplitBy.UI...")}
    selectInput("VlnSplitBy","Split by:", choices = c("None" = "None", data$split_options))
  })

  # Conditional panel: show this panel when split.by is selected and the the level equals to 2
  output$Vlnplot_splitoption_twolevels = reactive({
    req(input$VlnSplitBy)
    req(input$VlnSplitBy == "None" | input$VlnSplitBy %in% colnames(data$obj@meta.data))

    if(verbose){message("SeuratExplorer: preparing Vlnplot_splitoption_twolevels...")}
    if (input$VlnSplitBy == "None"){
      return(FALSE)
    }else if(length(levels(data$obj@meta.data[,input$VlnSplitBy])) == 2) {
      return(TRUE)
    }else{
      return(FALSE)
    }
  })

  # Disable suspend for output$file_loaded,
  # When TRUE (the default), the output object will be suspended (not execute) when it is hidden on the web page.
  # When FALSE, the output object will not suspend when hidden, and if it was already hidden and suspended,
  # then it will resume immediately.
  outputOptions(output, 'Vlnplot_splitoption_twolevels', suspendWhenHidden = FALSE)

  # Conditional panel: show this panel when input multiple gene symbols
  output$Vlnplot_multiple_genes = reactive({
    req(input$VlnGeneSymbol)
    if(verbose){message("SeuratExplorer: preparing Vlnplot_multiple_genes...")}
    if (length(features_vlnplot$features_current) > 1) {
      return(TRUE)
    }else{
      return(FALSE)
    }
  })

  outputOptions(output, 'Vlnplot_multiple_genes', suspendWhenHidden = FALSE)


  # Conditional panel: show this panel when input multiple genes and stack is set to TRUE
  output$Vlnplot_StackPlot = reactive({
    req(input$VlnStackPlot)
    req(input$VlnGeneSymbol)
    if(verbose){message("SeuratExplorer: preparing Vlnplot_StackPlot...")}
    if (length(features_vlnplot$features_current) > 1 & input$VlnStackPlot) {
      return(TRUE)
    }else{
      return(FALSE)
    }
  })

  outputOptions(output, 'Vlnplot_StackPlot', suspendWhenHidden = FALSE)

  # Revise Split selection which will be appropriate for DimPlot, FeaturePlot and Vlnplot functions.
  VlnSplit.Revised <- reactive({
    if(verbose){message("SeuratExplorer: preparing VlnSplit.Revised...")}
    req(input$VlnSplitBy)
    # Revise the Split choice
    if(is.na(input$VlnSplitBy) | input$VlnSplitBy == "None") {
      return(NULL)
    }else{
      return(input$VlnSplitBy)
    }
  })

  # reset VlnSplitPlot value to FALSE when change the split options
  observe({
    req(input$VlnSplitBy)
    if(verbose){message("SeuratExplorer: vlnplot update UI...")}
    updateCheckboxInput(session, "VlnSplitPlot", value = FALSE)
    updateCheckboxInput(session, "VlnStackPlot", value = FALSE)
    updateCheckboxInput(session, "VlnFlipPlot", value = FALSE)
    updateSelectInput(session, "VlnFillBy", selected = "feature")
  })

  # shiny related bug
  # debug in future! 2024.05.15
  # how to make sure renderPlot run after the observe(input$VlnSplitBy)[Warning: Error in SingleExIPlot: Unknown plot type: splitViolin,
  # for the VlnSplitPlot is not updated

  # Seurat can only draw split violins inside stacked multi-feature facets
  # when the axes are flipped (identity on x, expression on y). With
  # flip = FALSE, VlnPlot(cds, features = c("CD4", "CD8A"),
  # split.by = "orig.ident", stack = TRUE, split.plot = TRUE) fails while
  # converting the geom to a grob ("replacement has 0 rows"). The violin
  # renderer below therefore keeps split violins when stacking + flipping,
  # and falls back to side-by-side split violins when stacking without flip.

  # Store the current plot dimensions
  vlnplot_dims <- reactiveValues(width = 800, height = 720)

  # Custom message handlers to update plot dimensions from JavaScript
  observeEvent(input$vlnplot_width, {
    req(input$vlnplot_width)
    vlnplot_dims$width <- input$vlnplot_width
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  observeEvent(input$vlnplot_height, {
    req(input$vlnplot_height)
    vlnplot_dims$height <- input$vlnplot_height
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  output$vlnplot_resizable_ui <- renderUI({
    if (input$VlnPlotMode) {
      withSpinner(plotOutput("vlnplot", height = "auto"), hide.ui = FALSE)
    }else{
      create_resizable_plot_ui(plot_id = 'vlnplot')
    }
  })

  output$vlnplot_size_ui <- renderUI({
    if (input$VlnPlotMode) {
      sliderInput("VlnPlotHWRatio", label = "Adjust Height/Width Ratio", min = 0.1, max = 4, value = 0.9)
    }else{
      div(
        class = "se-tip-box",
        p("Tip: drag the right or bottom edge to resize the plot.", class = "se-note-text")
      )
    }
  })

  output$vlnplot <- renderPlot({
    req(input$VlnSlot, data$obj)
    vln_groups <- resolve_plot_inputs(data,
                                      cluster = input$VlnClusterResolution,
                                      assay = input$VlnAssay,
                                      idents = input$VlnIdentsSelected)

    if(verbose){message("SeuratExplorer: preparing vlnplot...")}
    if (any(is.na(features_vlnplot$features_current))) { # when NA value
      p <- empty_plot # when no symbol or wrong input, show a blank pic.
    }else{
      cds <- data$obj
      SeuratObject::Idents(cds) <- vln_groups$cluster
      cds <- subset_Seurat(cds, idents = vln_groups$idents)
      SeuratObject::Idents(cds) <- factor(SeuratObject::Idents(cds), levels = vln_groups$order)

      # check gene again, if all the input symbols not exist in the selected assay, specially case: when switch assay!
      if((!any(features_vlnplot$features_current %in% c(rownames(cds[[vln_groups$assay]]),data$extra_qc_options))) | is.null(vln_groups$order)){
        p <- empty_plot
      }else{
        # Custom cluster colours. Seurat maps fill to split.by whenever it is
        # set, and the fill also drives the violin dodge, so side-by-side split
        # plots are coloured through Seurat's "interaction" option (which keeps
        # the dodge) and the fill scale is then replaced with one colour per
        # cluster. Split violins use the split variable's colours.
        vln_color_map <- get_cluster_color_map(data, vln_groups$cluster)
        vln_split <- VlnSplit.Revised()
        vln_multi <- length(features_vlnplot$features_current) > 1
        vln_stack <- vln_multi && isTRUE(input$VlnStackPlot)
        vln_flip <- isTRUE(input$VlnFlipPlot)
        # GeomSplitViolin needs the identity on the x axis. In a stacked layout
        # that is only true when axes are flipped; without flip, draw_group
        # fails converting the geom to a grob ("replacement has 0 rows"). Fall
        # back to side-by-side split violins only in that unflipped case.
        vln_split_plot <- isTRUE(input$VlnSplitPlot) && (!vln_stack || vln_flip)
        # "Color By" only applies to stacked plots; every other violin keeps
        # clusters on the fill scale. Seurat >= 5.6 honours fill.by for
        # non-stacked multi-feature plots as well, so passing the default
        # "feature" here would make the cluster colour scale below target a
        # feature scale and ggplot falls back to grey.
        vln_fill_by <- if (vln_stack && identical(input$VlnFillBy, "feature")) "feature" else "ident"
        vln_use_interaction <- !is.null(vln_color_map) && !is.null(vln_split) && !vln_split_plot
        vln_cols_arg <- if (vln_use_interaction) "interaction" else NULL

        # Violin plot options added to the UI (first batch).
        vln_adjust <- suppressWarnings(as.numeric(input$VlnAdjust))
        if (length(vln_adjust) != 1L || is.na(vln_adjust) ||
            !is.finite(vln_adjust) || vln_adjust <= 0) {
          vln_adjust <- 1
        }
        vln_sort <- if (identical(input$VlnSort, "increasing") ||
                        identical(input$VlnSort, "decreasing")) {
          input$VlnSort
        } else {
          FALSE
        }
        vln_log <- isTRUE(input$VlnLog)
        vln_stack_flip_log <- vln_stack && vln_flip && vln_log
        vln_same_y <- isTRUE(input$VlnSameYLimits)
        vln_y_max <- suppressWarnings(as.numeric(input$VlnYMax))
        if (length(vln_y_max) != 1L || is.na(vln_y_max) ||
            !is.finite(vln_y_max) || vln_y_max <= 0) {
          vln_y_max <- NULL
        }
        vln_ncol <- suppressWarnings(as.integer(input$VlnNcol))
        if (length(vln_ncol) != 1L || is.na(vln_ncol) || vln_ncol < 1L) {
          vln_ncol <- NULL
        }
        # Seurat warns and ignores some options in a stacked layout; the UI
        # hides those controls, and stale input values are ignored here too.
        if (vln_stack) {
          vln_sort <- FALSE
          vln_y_max <- NULL
          vln_ncol <- NULL
        }
        if (vln_log) {
          vln_y_max <- NULL
        }
        vln_x_angle <- suppressWarnings(as.numeric(input$VlnXTextAngle))
        if (length(vln_x_angle) != 1L || is.na(vln_x_angle) ||
            !vln_x_angle %in% c(0, 45, 90)) {
          vln_x_angle <- 0
        }
        vln_x_hjust <- if (vln_x_angle == 0) 0.5 else 1
        vln_x_vjust <- if (vln_x_angle == 0) 1 else if (vln_x_angle == 90) 0.5 else 1
        vln_x_size <- input$VlnXlabelSize
        if (is.null(vln_x_size)) vln_x_size <- 14
        vln_y_size <- input$VlnYlabelSize
        if (is.null(vln_y_size)) vln_y_size <- 10

        if(length(features_vlnplot$features_current) == 1) { # only One Gene
          p <- Seurat::VlnPlot(cds,
                               features = features_vlnplot$features_current,
                               assay = vln_groups$assay,
                               layer = input$VlnSlot,
                               split.by = vln_split,
                               split.plot = vln_split_plot,
                               cols = vln_cols_arg,
                               pt.size = input$VlnPointSize,
                               alpha = input$VlnPointAlpha,
                               sort = vln_sort,
                               adjust = vln_adjust,
                               y.max = vln_y_max,
                               same.y.lims = vln_same_y,
                               log = vln_log) &
            ggplot2::theme(axis.text.x = ggplot2::element_text(size = vln_x_size, angle = vln_x_angle, hjust = vln_x_hjust, vjust = vln_x_vjust),
                           axis.text.y = ggplot2::element_text(size = vln_y_size)) & ggplot2::labs(x = NULL)
        }else{ # multiple genes
          p <- Seurat::VlnPlot(cds,
                               features = features_vlnplot$features_current,
                               assay = vln_groups$assay,
                               layer = input$VlnSlot,
                               split.by = vln_split,
                               split.plot = vln_split_plot,
                               stack = vln_stack,
                               flip = vln_flip,
                               fill.by = vln_fill_by,
                               cols = vln_cols_arg,
                               pt.size = input$VlnPointSize,
                               alpha = input$VlnPointAlpha,
                               sort = vln_sort,
                               adjust = vln_adjust,
                               y.max = vln_y_max,
                               same.y.lims = vln_same_y,
                               log = if (vln_stack_flip_log) FALSE else vln_log,
                               ncol = vln_ncol) &
            ggplot2::theme(axis.text.x = ggplot2::element_text(size = vln_x_size, angle = vln_x_angle, hjust = vln_x_hjust, vjust = vln_x_vjust),
                           axis.text.y = ggplot2::element_text(size = vln_y_size)) & ggplot2::labs(x = NULL)
          if (vln_stack_flip_log) {
            # Seurat's MultiExIPlot applies scale_x_log10() even when flip = TRUE,
            # where the expression axis is y (x is the identity factor), which
            # fails with "'log' not meaningful for factors". Build the flipped
            # plot with log = FALSE, add the same +1 pseudo-count Seurat uses,
            # and put the log10 scale on the expression (y) axis ourselves.
            p$data$expression <- p$data$expression + 1
            p <- suppressMessages(p + ggplot2::scale_y_log10())
          }
        }

        # Fill colours: unsplit violins use the cluster-resolution colours;
        # split violins use the colours defined for the Split by variable.
        vln_split_map <- if (!is.null(vln_split)) {
          get_cluster_color_map(data, vln_split)
        } else {
          NULL
        }

        if (is.null(vln_split)) {
          if (!is.null(vln_color_map) && identical(vln_fill_by, "ident")) {
            vln_idents <- levels(SeuratObject::Idents(cds))
            vln_full <- complete_cluster_colors(vln_color_map, vln_idents)
            p <- p & ggplot2::scale_fill_manual(values = vln_full, drop = FALSE)
          }
        } else if (vln_split_plot) {
          # Split violins are filled by the split levels, not by the cluster
          # resolution. Use the Cluster Colors saved for the split column.
          if (!is.null(vln_split_map)) {
            sp_lv <- levels(factor(cds@meta.data[[vln_split]]))
            split_full <- complete_cluster_colors(vln_split_map, sp_lv)
            p <- p & ggplot2::scale_fill_manual(values = split_full, drop = FALSE)
          }
        } else if (!is.null(vln_color_map)) {
          # Side-by-side split: fill is the cluster x split interaction. Keep
          # one cluster colour on both split halves.
          vln_idents <- levels(SeuratObject::Idents(cds))
          vln_full <- complete_cluster_colors(vln_color_map, vln_idents)
          sp_lv <- levels(factor(cds@meta.data[[vln_split]]))
          comb <- levels(interaction(factor(vln_idents, levels = vln_idents),
                                     factor(sp_lv, levels = sp_lv)))
          ident_of <- vapply(comb, function(L) {
            cand <- vln_idents[vapply(vln_idents,
                                      function(id) startsWith(L, paste0(id, ".")),
                                      logical(1))]
            if (length(cand) == 0) NA_character_ else cand[which.max(nchar(cand))]
          }, character(1))
          vals <- vln_full[ident_of]
          if (anyNA(vals)) vals[is.na(vals)] <- scales::hue_pal()(sum(is.na(vals)))
          names(vals) <- comb
          brk <- comb[!duplicated(ident_of)]
          lab <- ident_of[!duplicated(ident_of)]
          p <- suppressMessages(
            p & ggplot2::scale_fill_manual(values = vals, breaks = brk, labels = lab)
          )
        } else if (!is.null(vln_split_map)) {
          # No cluster colours, but split colours are defined: use them for
          # the side-by-side split levels.
          sp_lv <- levels(factor(cds@meta.data[[vln_split]]))
          split_full <- complete_cluster_colors(vln_split_map, sp_lv)
          p <- p & ggplot2::scale_fill_manual(values = split_full, drop = FALSE)
        }

        # Seurat's ExIPlot applies `plots <- plots & NoLegend()` whenever
        # several features are combined (non-stacked VlnPlot). Restore one
        # collected fill legend so multi-gene violins show the cluster colors.
        if (vln_multi && !vln_stack) {
          p <- p + patchwork::plot_layout(guides = "collect")
        }

        show_legend <- if (is.null(input$VlnShowLegend)) TRUE else isTRUE(input$VlnShowLegend)
        if (show_legend) {
          legend_ncol <- suppressWarnings(as.integer(input$VlnLegendNcol))
          if (length(legend_ncol) != 1L || is.na(legend_ncol) || legend_ncol < 1L) {
            legend_ncol <- 1L
          }
          p <- p & ggplot2::theme(legend.position = "right")
          p <- p & ggplot2::guides(
            fill = ggplot2::guide_legend(
              ncol = legend_ncol,
              override.aes = list(alpha = 1, size = 3)
            )
          )
        } else {
          p <- p & ggplot2::theme(legend.position = "none")
        }
      }
    }
    if (input$VlnPlotMode) {
      plot_w <- num_or(session$clientData$output_vlnplot_width, 800)
      plot_h <- plot_w * num_or(input$VlnPlotHWRatio, 0.9)
    }else{
      plot_w <- vlnplot_dims$width
      plot_h <- vlnplot_dims$height
    }
    store_plot(plot_cache, "vlnplot", p, plot_w, plot_h)
    return(p)
  }, height = function(){
    if (input$VlnPlotMode) {
num_or(session$clientData$output_vlnplot_width, 800) * num_or(input$VlnPlotHWRatio, 1)
    }else{
      if (is.null(vlnplot_dims$height)) 720 else vlnplot_dims$height
    }
  })

  output$downloadvlnplot <- downloadHandler(
    filename = function(){'vlnplot.pdf'},
    content = function(file) {
      save_cached_plot(plot_cache, "vlnplot", file)
    })

  output$VlnLegendHint.UI <- renderUI({
    req(input$VlnClusterResolution)
    req(input$VlnClusterResolution %in% colnames(data$obj@meta.data))
    n <- length(levels(data$obj@meta.data[[input$VlnClusterResolution]]))
    if (n <= 20) return(NULL)
    p(paste0("This resolution has ", n,
             " clusters. If the legend is too long, hide it or use 'Highlight Clusters' in the Dim Reduction Plot."),
      style = "font-size: 11px; color: #92400E; margin: 2px 0 0 0;")
  })

  output$VlnSplitColorHint.UI <- renderUI({
    req(input$VlnSplitBy)
    if (identical(input$VlnSplitBy, "None")) return(NULL)
    if (!is.null(get_cluster_color_map(data, input$VlnSplitBy))) return(NULL)
    p(paste0("No colors saved for '", input$VlnSplitBy,
             "' in Cluster Colors; split violins use the default split colors. Set and Submit them in Cluster Colors."),
      style = "font-size: 11px; color: #92400E; margin: 2px 0 0 0;")
  })

  ################################ Dot Plot

  # refresh the parsed feature cache when the gene input or the loaded data changes
  features_dotplot <- reactiveValues(features_current = NA)

  observe({
    input$DotGeneSymbol
    req(data$obj, input$DotAssay)
    features_input <- CheckGene(InputGene = input$DotGeneSymbol,
                                GeneLibrary =  rownames(data$obj@assays[[input$DotAssay]]))
    if (!identical(sort(isolate(features_dotplot$features_current)), sort(features_input))) {
      features_dotplot$features_current <- features_input
    }
  })

  # inform extra qc options for Gene symbol input
  output$Dothints.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing Dothints.UI...")}
    NULL
  })

  # define the idents used
  output$DotIdentsSelected.UI <- renderUI({
    req(input$DotClusterResolution)
    req(input$DotClusterResolution %in% colnames(data$obj@meta.data))

    if(verbose){message("SeuratExplorer: preparing DotIdentsSelected.UI...")}
    shinyWidgets::pickerInput(inputId = "DotIdentsSelected", label = "Clusters Used:",
                              choices = levels(data$obj@meta.data[,input$DotClusterResolution]),
                              selected = levels(data$obj@meta.data[,input$DotClusterResolution]),
                              options = shinyWidgets::pickerOptions(actionsBox = TRUE,
                                                                    size = 10,
                                                                    selectedTextFormat = "count > 3"),
                              multiple = TRUE)
  })

  # define Split Choice UI
  output$DotSplitBy.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing DotSplitBy.UI...")}
    selectInput("DotSplitBy","Split by:", choices = c("None" = "None", data$split_options))
  })

  # Filter Cells UI for Dot Plot
  output$IntraClusterDotplotSubsetCells.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing IntraClusterDotplotSubsetCells.UI...")}
    excluded <- unique(c(input$DotSplitBy, input$DotClusterResolution))
    excluded <- excluded[!is.null(excluded) & excluded != "None"]
    selectInput("IntraClusterDotplotSubsetCells","Filter Cells By:",
                choices = setdiff(data$cluster_options, excluded))
  })

  output$IntraClusterDotplotSubsetCellsSelectedClusters.UI <- renderUI({
    req(input$IntraClusterDotplotSubsetCells)
    if(verbose){message("SeuratExplorer: preparing IntraClusterDotplotSubsetCellsSelectedClusters.UI...")}
    shinyWidgets::pickerInput(
      inputId = "IntraClusterDotplotSubsetCellsSelectedClusters",
      label = "Cells to Keep:",
      choices = levels(data$obj@meta.data[, input$IntraClusterDotplotSubsetCells]),
      selected = levels(data$obj@meta.data[, input$IntraClusterDotplotSubsetCells]),
      options = shinyWidgets::pickerOptions(actionsBox = TRUE, size = 10, selectedTextFormat = "count > 3"),
      multiple = TRUE)
  })


  # Revise Split selection which will be appropriate for DimPlot, FeaturePlot and Vlnplot functions.
  DotSplit.Revised <- reactive({
    req(input$DotSplitBy)
    if(verbose){message("SeuratExplorer: preparing DotSplit.Revised...")}
    # Revise the Split choice
    if(is.na(input$DotSplitBy) | input$DotSplitBy == "None") {
      return(NULL)
    }else{
      return(input$DotSplitBy)
    }
  })

  # Conditional panel: when split is NULL, You can set the corresponding color for highest and lowest value,
  # when split is not NULL, ggplot2 will generate colors for point.
  output$DotPlot_Split_isNone <- reactive({
    req(input$DotSplitBy)
    if(verbose){message("SeuratExplorer: preparing DotPlot_Split_isNone...")}
    if(is.na(input$DotSplitBy) | input$DotSplitBy == "None") {
      return(TRUE)
    }else{
      return(FALSE)
    }
  })

  outputOptions(output, 'DotPlot_Split_isNone', suspendWhenHidden = FALSE)

  # Store the current plot dimensions
  dotplot_dims <- reactiveValues(width = 800, height = 720)

  # Custom message handlers to update plot dimensions from JavaScript
  observeEvent(input$dotplot_width, {
    req(input$dotplot_width)
    dotplot_dims$width <- input$dotplot_width
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  observeEvent(input$dotplot_height, {
    req(input$dotplot_height)
    dotplot_dims$height <- input$dotplot_height
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  output$dotplot_resizable_ui <- renderUI({
    if (input$DotPlotMode) {
      withSpinner(plotOutput("dotplot", height = "auto"), hide.ui = FALSE)
    }else{
      create_resizable_plot_ui(plot_id = 'dotplot', initial_width = 800, initial_height = 720)
    }
  })

  output$dotplot_size_ui <- renderUI({
    if (input$DotPlotMode) {
      sliderInput("DotPlotHWRatio", label = "Adjust Height/Width Ratio", min = 0.1, max = 4, value = 0.9)
    }else{
      div(
        class = "se-tip-box",
        p("Tip: drag the right or bottom edge to resize the plot.", class = "se-note-text")
      )
    }
  })

  output$dotplot <- renderPlot({
    req(data$obj)
    dot_groups <- resolve_plot_inputs(data,
                                      cluster = input$DotClusterResolution,
                                      assay = input$DotAssay,
                                      idents = input$DotIdentsSelected)

    if(verbose){message("SeuratExplorer: preparing dotplot...")}
    if (any(is.na(features_dotplot$features_current)) | is.null(dot_groups$order)) { # NA
      p <- empty_plot # when no symbol or wrong input, show a blank pic.
    }else{
      cds <- data$obj
      # Apply cell filter if configured
      if (!is.null(input$IntraClusterDotplotSubsetCells) &&
          !is.null(input$IntraClusterDotplotSubsetCellsSelectedClusters) &&
          input$IntraClusterDotplotSubsetCells %in% colnames(cds@meta.data)) {
        col <- input$IntraClusterDotplotSubsetCells
        vals <- input$IntraClusterDotplotSubsetCellsSelectedClusters
        keep_cells <- colnames(cds)[cds@meta.data[, col] %in% vals]
        if (length(keep_cells) > 0) cds <- subset_Seurat(cds, cells = keep_cells)
      }
      DefaultAssay(cds) <- dot_groups$assay
      Idents(cds) <- dot_groups$cluster
      cds <- subset_Seurat(cds, idents = dot_groups$order)
      Idents(cds) <- factor(Idents(cds), levels = dot_groups$order)
      if(!any(features_dotplot$features_current %in% rownames(cds[[dot_groups$assay]]))){
        p <- empty_plot
      }else{
        # DotPlot options added to the UI.
        dot_scale_expr <- if (is.null(input$DotScaleExpression)) TRUE else isTRUE(input$DotScaleExpression)
        dot_col_min <- suppressWarnings(as.numeric(input$DotColMin))
        if (length(dot_col_min) != 1L || is.na(dot_col_min) || !is.finite(dot_col_min)) {
          dot_col_min <- -2.5
        }
        dot_col_max <- suppressWarnings(as.numeric(input$DotColMax))
        if (length(dot_col_max) != 1L || is.na(dot_col_max) || !is.finite(dot_col_max)) {
          dot_col_max <- 2.5
        }
        if (dot_col_min >= dot_col_max) {
          dot_col_min <- -2.5
          dot_col_max <- 2.5
        }
        dot_dot_min <- suppressWarnings(as.numeric(input$DotDotMin))
        if (length(dot_dot_min) != 1L || is.na(dot_dot_min) ||
            !is.finite(dot_dot_min) || dot_dot_min < 0) {
          dot_dot_min <- 0
        }
        dot_dot_min <- min(dot_dot_min, 100) / 100
        dot_scale_by <- if (identical(input$DotScaleBy, "size")) "size" else "radius"
        dot_scale_min <- suppressWarnings(as.numeric(input$DotScaleMin))
        if (length(dot_scale_min) != 1L || is.na(dot_scale_min) ||
            !is.finite(dot_scale_min) || dot_scale_min < 0 || dot_scale_min > 100) {
          dot_scale_min <- NA_real_
        }
        dot_scale_max <- suppressWarnings(as.numeric(input$DotScaleMax))
        if (length(dot_scale_max) != 1L || is.na(dot_scale_max) ||
            !is.finite(dot_scale_max) || dot_scale_max < 0 || dot_scale_max > 100) {
          dot_scale_max <- NA_real_
        }
        if (!is.na(dot_scale_min) && !is.na(dot_scale_max) &&
            dot_scale_max < dot_scale_min) {
          dot_scale_min <- NA_real_
          dot_scale_max <- NA_real_
        }
        dot_x_angle <- suppressWarnings(as.numeric(input$DotXTextAngle))
        if (length(dot_x_angle) != 1L || is.na(dot_x_angle) ||
            !dot_x_angle %in% c(0, 45, 90)) {
          dot_x_angle <- if (isTRUE(input$DotRotateAxis)) 45 else 0
        }
        dot_x_hjust <- if (dot_x_angle == 0) 0.5 else 1
        dot_x_vjust <- if (dot_x_angle == 0) 1 else if (dot_x_angle == 90) 0.5 else 1
        dot_x_size <- input$DotXlabelSize
        if (is.null(dot_x_size)) dot_x_size <- 14
        dot_y_size <- input$DotYlabelSize
        if (is.null(dot_y_size)) dot_y_size <- 10

        if (is.null(DotSplit.Revised())) {
          p <- Seurat::DotPlot(cds,
                               features = features_dotplot$features_current,
                               idents = dot_groups$idents,
                               split.by = DotSplit.Revised(),
                               cluster.idents = input$DotClusterIdents,
                               dot.scale = input$DotDotScale,
                               cols = c(input$DotPlotLowestExprColor, input$DotPlotHighestExprColor),
                               col.min = dot_col_min,
                               col.max = dot_col_max,
                               dot.min = dot_dot_min,
                               scale = dot_scale_expr,
                               scale.by = dot_scale_by,
                               scale.min = dot_scale_min,
                               scale.max = dot_scale_max)
        }else{
          split.levels.length <- length(levels(cds@meta.data[,DotSplit.Revised()]))
          p <- Seurat::DotPlot(cds,
                               features = features_dotplot$features_current,
                               group.by = dot_groups$cluster,
                               idents = dot_groups$idents,
                               split.by = DotSplit.Revised(),
                               cluster.idents = input$DotClusterIdents,
                               dot.scale = input$DotDotScale,
                               cols = scales::hue_pal()(split.levels.length),
                               col.min = dot_col_min,
                               col.max = dot_col_max,
                               dot.min = dot_dot_min,
                               scale = dot_scale_expr,
                               scale.by = dot_scale_by,
                               scale.min = dot_scale_min,
                               scale.max = dot_scale_max)
        }
        p <- p & ggplot2::theme(axis.text.x = ggplot2::element_text(size = dot_x_size, angle = dot_x_angle, hjust = dot_x_hjust, vjust = dot_x_vjust),
                                axis.text.y = ggplot2::element_text(size = dot_y_size))
        if (isTRUE(input$DotFlipCoordinate)) { p <- p + ggplot2::coord_flip() }

        # DotPlot legend controls added to the UI.
        dot_show_legend <- if (is.null(input$DotShowLegend)) TRUE else isTRUE(input$DotShowLegend)
        dot_legend_pos <- input$DotLegendPos
        if (is.null(dot_legend_pos) || length(dot_legend_pos) != 1L ||
            !dot_legend_pos %in% c("right", "top", "bottom")) {
          dot_legend_pos <- "right"
        }
        if (!dot_show_legend) {
          p <- p + ggplot2::theme(legend.position = "none")
        } else if (identical(dot_legend_pos, "right")) {
          p <- p + ggplot2::theme(
            legend.position = "right",
            legend.box = "vertical",
            legend.box.just = "top",
            legend.direction = "vertical",
            legend.title.position = "top",
            legend.title = ggplot2::element_text(hjust = 0.5),
            legend.spacing.y = grid::unit(0.4, "cm")
          )
        } else {
          p <- p + ggplot2::theme(
            legend.position = dot_legend_pos,
            legend.box = "horizontal",
            legend.box.just = "center",
            legend.justification = "center",
            legend.direction = "horizontal",
            legend.title.position = "top",
            legend.title = ggplot2::element_text(hjust = 0.5),
            legend.spacing.x = grid::unit(0.4, "cm"),
            legend.box.spacing = grid::unit(0.25, "cm")
          )
          if (is.null(DotSplit.Revised())) {
            p <- p + ggplot2::guides(
              color = ggplot2::guide_colourbar(
                title = "Average Expression",
                direction = "horizontal",
                barwidth = grid::unit(6, "cm"),
                barheight = grid::unit(0.35, "cm")
              ),
              size = ggplot2::guide_legend(
                title = "Percent Expressed",
                nrow = 1, byrow = TRUE
              )
            )
          } else {
            p <- p + ggplot2::guides(
              size = ggplot2::guide_legend(
                title = "Percent Expressed",
                nrow = 1, byrow = TRUE
              )
            )
          }
        }
      }
    }
    if (input$DotPlotMode) {
      plot_w <- num_or(session$clientData$output_dotplot_width, 800)
      plot_h <- plot_w * num_or(input$DotPlotHWRatio, 0.9)
    }else{
      plot_w <- dotplot_dims$width
      plot_h <- dotplot_dims$height
    }
    store_plot(plot_cache, "dotplot", p, plot_w, plot_h)

    return(p)
  }, height = function(){
    if (input$DotPlotMode) {
num_or(session$clientData$output_dotplot_width, 800) * num_or(input$DotPlotHWRatio, 1)
    }else{
      if (is.null(dotplot_dims$height)) 720 else dotplot_dims$height
    }
  }
  )

  output$downloaddotplot <- downloadHandler(
    filename = function(){'dotplot.pdf'},
    content = function(file) {
      save_cached_plot(plot_cache, "dotplot", file)
    })

  ################################ Heatmap Cell Level

  # inform extra qc options for Gene symbol input
  output$Heatmaphints.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing Heatmaphints.UI...")}
    NULL
  })

  # define slot Choice UI
  output$HeatmapAssaySlots.UI <- renderUI({
    req(input$HeatmapAssay)
    if(verbose){message("SeuratExplorer: preparing HeatmapAssaySlots.UI...")}
    slot_choices <- filter_slot(assay_info = data$assays_slots_options,
                                assay_selected = input$HeatmapAssay,
                                allowed_slots = assay_allowed_slots[['HeatmapAssay']])
    if (!length(slot_choices)) return(NULL)
    selectInput("HeatmapSlot", "Slot:",
                choices = slot_choices,
                selected = if ('scale.data' %in% slot_choices) 'scale.data' else slot_choices[1])
  })


  # refresh the parsed feature cache when the gene input or the loaded data changes
  features_heatmap <- reactiveValues(features_current = NA)

  observe({
    input$HeatmapGeneSymbol
    req(data$obj, input$HeatmapAssay)
    features_input <- CheckGene(InputGene = input$HeatmapGeneSymbol,
                                GeneLibrary =  rownames(data$obj@assays[[input$HeatmapAssay]]))
    if (!identical(sort(isolate(features_heatmap$features_current)), sort(features_input))) {
      features_heatmap$features_current <- features_input
    }
  })

    # define the idents used
  output$HeatmapIdentsSelected.UI <- renderUI({
    req(input$HeatmapClusterResolution)
    req(input$HeatmapClusterResolution %in% colnames(data$obj@meta.data))

    if(verbose){message("SeuratExplorer: preparing HeatmapIdentsSelected.UI...")}
    shinyWidgets::pickerInput(inputId = "HeatmapIdentsSelected", label = "Clusters Used:",
                              choices = levels(data$obj@meta.data[,input$HeatmapClusterResolution]),
                              selected = levels(data$obj@meta.data[,input$HeatmapClusterResolution]),
                              options = shinyWidgets::pickerOptions(actionsBox = TRUE,
                                                                    size = 10,
                                                                    selectedTextFormat = "count > 3"),
                              multiple = TRUE)
  })

  # Store the current plot dimensions
  heatmap_dims <- reactiveValues(width = 800, height = 720)

  # Custom message handlers to update plot dimensions from JavaScript
  observeEvent(input$heatmap_width, {
    req(input$heatmap_width)
    heatmap_dims$width <- input$heatmap_width
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  observeEvent(input$heatmap_height, {
    req(input$heatmap_height)
    heatmap_dims$height <- input$heatmap_height
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  output$heatmap_resizable_ui <- renderUI({
    if (input$HeatmapPlotMode) {
      withSpinner(plotOutput("heatmap", height = "auto"), hide.ui = FALSE)
    }else{
      create_resizable_plot_ui(plot_id = 'heatmap', initial_width = 800, initial_height = 720)
    }
  })

  output$heatmap_size_ui <- renderUI({
    if (input$HeatmapPlotMode) {
      sliderInput("HeatmapPlotHWRatio", label = "Adjust Height/Width Ratio:", min = 0.1, max = 4, value = 0.9, step = 0.1)
    }else{
      div(
        class = "se-tip-box",
        p("Tip: drag the right or bottom edge to resize the plot.", class = "se-note-text")
      )
    }
  })

  output$heatmap <- renderPlot({
    req(input$HeatmapSlot, data$obj)
    heatmap_groups <- resolve_plot_inputs(data,
                                          cluster = input$HeatmapClusterResolution,
                                          assay = input$HeatmapAssay,
                                          idents = input$HeatmapIdentsSelected)

    if(verbose){message("SeuratExplorer: preparing heatmap...")}
    if (any(is.na(features_heatmap$features_current)) | is.null(heatmap_groups$order)) { # NA
      p <- empty_plot # when no symbol or wrong input, show a blank pic.
    }else{
      cds <- data$obj
      Idents(cds) <- heatmap_groups$cluster
      cds <- subset_Seurat(cds, idents = heatmap_groups$order)
      Idents(cds) <- factor(Idents(cds), levels = heatmap_groups$order)
      # check gene again, if all the input symbols not exist in the selected assay, specially case: when switch assay!
      if(!any(features_heatmap$features_current %in% rownames(cds[[heatmap_groups$assay]]))){
        p <- empty_plot
      }else{
        if (!all(features_heatmap$features_current %in% Seurat::VariableFeatures(cds)) &
            input$HeatmapSlot == 'scale.data') {
          cds <- Seurat::ScaleData(object = cds,
                                   # use only one gene to scaledata() will throw an error
                                   features = unique(c(Seurat::VariableFeatures(cds),
                                                       features_heatmap$features_current)))
        }
        # DoHeatmap() draws the group bar with annotation_raster() using the
        # literal colours from `group.colors` (named by cluster level), so the
        # custom palette applies without touching the expression gradient.
        hm_map <- get_cluster_color_map(data, heatmap_groups$cluster)
        hm_group_colors <- if (is.null(hm_map)) NULL else
          complete_cluster_colors(hm_map, levels(Seurat::Idents(cds)))
        # Heatmap display options added to the UI.
        heatmap_disp_min <- suppressWarnings(as.numeric(input$HeatmapDispMin))
        if (length(heatmap_disp_min) != 1L || is.na(heatmap_disp_min) ||
            !is.finite(heatmap_disp_min)) {
          heatmap_disp_min <- -2.5
        }
        heatmap_disp_max <- suppressWarnings(as.numeric(input$HeatmapDispMax))
        if (length(heatmap_disp_max) != 1L || is.na(heatmap_disp_max) ||
            !is.finite(heatmap_disp_max) || heatmap_disp_max <= heatmap_disp_min) {
          heatmap_disp_max <- NULL
        }
        heatmap_show_group_bar <- if (is.null(input$HeatmapShowGroupBar)) {
          TRUE
        } else {
          isTRUE(input$HeatmapShowGroupBar)
        }
        heatmap_show_cluster_label <- if (is.null(input$HeatmapShowClusterLabel)) {
          TRUE
        } else {
          isTRUE(input$HeatmapShowClusterLabel)
        }
        heatmap_draw_lines <- if (is.null(input$HeatmapDrawLines)) {
          TRUE
        } else {
          isTRUE(input$HeatmapDrawLines)
        }
        heatmap_lines_width <- suppressWarnings(as.integer(input$HeatmapLineWidth))
        if (length(heatmap_lines_width) != 1L || is.na(heatmap_lines_width) ||
            heatmap_lines_width < 1L) {
          heatmap_lines_width <- 1L
        }
        heatmap_raster <- if (is.null(input$HeatmapRaster)) TRUE else isTRUE(input$HeatmapRaster)

        p <- Seurat::DoHeatmap(object = cds,
                               features = features_heatmap$features_current,
                               assay = heatmap_groups$assay,
                               slot = input$HeatmapSlot,
                               disp.min = heatmap_disp_min,
                               disp.max = heatmap_disp_max,
                               label = heatmap_show_group_bar && heatmap_show_cluster_label,
                               group.bar = heatmap_show_group_bar,
                               size = input$HeatmapTextSize,
                               hjust = input$HeatmapTextHjust,
                               vjust = input$HeatmapTextVjust,
                               angle = input$HeatmapTextRatateAngle,
                               raster = heatmap_raster,
                               draw.lines = heatmap_draw_lines,
                               group.colors = hm_group_colors,
                               group.bar.height = input$HeatmapGroupBarHeight,
                               lines.width = heatmap_lines_width) &
          ggplot2::theme(axis.text.y = ggplot2::element_text(size = input$HeatmapFeatureTextSize))

        # Heatmap legend controls added to the UI.
        heatmap_show_legend <- if (is.null(input$HeatmapShowLegend)) TRUE else isTRUE(input$HeatmapShowLegend)
        heatmap_legend_pos <- input$HeatmapLegendPos
        if (is.null(heatmap_legend_pos) || length(heatmap_legend_pos) != 1L ||
            !heatmap_legend_pos %in% c("right", "top", "bottom")) {
          heatmap_legend_pos <- "right"
        }
        if (!heatmap_show_legend) {
          p <- p & ggplot2::theme(legend.position = "none")
        } else if (identical(heatmap_legend_pos, "right")) {
          p <- p & ggplot2::theme(
            legend.position = "right",
            legend.box = "vertical",
            legend.box.just = "top",
            legend.direction = "vertical",
            legend.title.position = "top",
            legend.title = ggplot2::element_text(hjust = 0.5),
            legend.spacing.y = grid::unit(0.4, "cm")
          )
        } else {
          p <- p & ggplot2::theme(
            legend.position = heatmap_legend_pos,
            legend.box = "horizontal",
            legend.box.just = "center",
            legend.justification = "center",
            legend.direction = "horizontal",
            legend.title.position = "top",
            legend.title = ggplot2::element_text(hjust = 0.5),
            legend.spacing.x = grid::unit(0.4, "cm"),
            legend.box.spacing = grid::unit(0.25, "cm")
          ) & ggplot2::guides(
            color = ggplot2::guide_legend(
              title = "Identity",
              nrow = 1, byrow = TRUE,
              override.aes = list(alpha = 1)
            ),
            fill = ggplot2::guide_colourbar(
              title = "Expression",
              direction = "horizontal",
              barwidth = grid::unit(6, "cm"),
              barheight = grid::unit(0.35, "cm")
            )
          )
        }
      }
    }
    if (input$HeatmapPlotMode) {
      plot_w <- num_or(session$clientData$output_heatmap_width, 800)
      plot_h <- plot_w * num_or(input$HeatmapPlotHWRatio, 0.9)
    }else{
      plot_w <- heatmap_dims$width
      plot_h <- heatmap_dims$height
    }
    store_plot(plot_cache, "heatmap", p, plot_w, plot_h)

    return(p)
  }, height = function(){
    if (input$HeatmapPlotMode) {
num_or(session$clientData$output_heatmap_width, 800) * num_or(input$HeatmapPlotHWRatio, 1)
    }else{
      if (is.null(heatmap_dims$height)) 720 else heatmap_dims$height
    }
  })
  # box plot: height = width default


  output$downloadheatmap <- downloadHandler(
    filename = function(){'heatmap.pdf'},
    content = function(file) {
      save_cached_plot(plot_cache, "heatmap", file)
    })

  ################################ Group Averaged Heatmap

  output$AveragedHeatmaphints.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing AveragedHeatmaphints.UI...")}
    NULL
  })

  # refresh the parsed feature cache when the gene input or the loaded data changes
  features_heatmap_averaged <- reactiveValues(features_current = NA)

  observe({
    input$AveragedHeatmapGeneSymbol
    req(data$obj, input$AveragedHeatmapAssay)
    features_input <- CheckGene(InputGene = input$AveragedHeatmapGeneSymbol,
                                GeneLibrary = rownames(data$obj@assays[[input$AveragedHeatmapAssay]]))
    if (!identical(sort(isolate(features_heatmap_averaged$features_current)), sort(features_input))) {
      features_heatmap_averaged$features_current <- features_input
    }
  })

  # define the idents used
  output$AveragedHeatmapIdentsSelected.UI <- renderUI({
    req(input$AveragedHeatmapClusterResolution)
    req(input$AveragedHeatmapClusterResolution %in% colnames(data$obj@meta.data))

    if(verbose){message("SeuratExplorer: preparing AveragedHeatmapIdentsSelected.UI...")}
    shinyWidgets::pickerInput(inputId = "AveragedHeatmapIdentsSelected", label = "Clusters Used:",
                              choices = levels(data$obj@meta.data[,input$AveragedHeatmapClusterResolution]),
                              selected = levels(data$obj@meta.data[,input$AveragedHeatmapClusterResolution]),
                              options = shinyWidgets::pickerOptions(actionsBox = TRUE,
                                                                    size = 10,
                                                                    selectedTextFormat = "count > 3"),
                              multiple = TRUE)
  })

  # Store the current plot dimensions
  averagedheatmap_dims <- reactiveValues(width = 800, height = 720)

  # Custom message handlers to update plot dimensions from JavaScript
  observeEvent(input$averagedheatmap_width, {
    req(input$averagedheatmap_width)
    averagedheatmap_dims$width <- input$averagedheatmap_width
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  observeEvent(input$averagedheatmap_height, {
    req(input$averagedheatmap_height)
    averagedheatmap_dims$height <- input$averagedheatmap_height
  }, ignoreNULL = TRUE, ignoreInit = TRUE)


  output$averagedheatmap_resizable_ui <- renderUI({
    if (input$AveragedHeatmapPlotMode) {
      withSpinner(plotOutput("averagedheatmap", height = "auto"), hide.ui = FALSE)
    }else{
      create_resizable_plot_ui(plot_id = 'averagedheatmap', initial_width = 800, initial_height = 720)
    }
  })

  output$averagedheatmap_size_ui <- renderUI({
    if (input$AveragedHeatmapPlotMode) {
      sliderInput("AveragedHeatmapPlotHWRatio", label = "Adjust Height/Width Ratio:", min = 0.1, max = 4, value = 0.9, step = 0.1)
    }else{
      div(
        class = "se-tip-box",
        p("Tip: drag the right or bottom edge to resize the plot.", class = "se-note-text")
      )
    }
  })

  output$averagedheatmap <- renderPlot({
    req(data$obj)
    averaged_groups <- resolve_plot_inputs(data,
                                           cluster = input$AveragedHeatmapClusterResolution,
                                           assay = input$AveragedHeatmapAssay,
                                           idents = input$AveragedHeatmapIdentsSelected)

    if(verbose){message("SeuratExplorer: preparing averagedheatmap...")}
    if (any(is.na(features_heatmap_averaged$features_current)) | is.null(averaged_groups$order)) { # NA
      p <- empty_plot # when no symbol or wrong input, show a blank pic.
    }else{
      cds <- data$obj
      Seurat::DefaultAssay(cds) <- averaged_groups$assay
      Idents(cds) <- averaged_groups$cluster
      cds <- subset_Seurat(cds, idents = averaged_groups$order)
      Idents(cds) <- factor(Idents(cds), levels = averaged_groups$order)
      # check gene again, if all the input symbols not exist in the selected assay, specially case: when switch assay!
      if(!any(features_heatmap_averaged$features_current %in% rownames(cds[[averaged_groups$assay]]))){
        p <- empty_plot
      }else{
        # Custom cluster colours can be applied to the column annotation bar.
        ah_map <- get_cluster_color_map(data, averaged_groups$cluster)
        ah_anno <- if (is.null(ah_map)) {
          list(annoCol = FALSE, myanCol = NULL)
        } else {
          list(annoCol = TRUE,
               myanCol = complete_cluster_colors(ah_map, levels(Seurat::Idents(cds))))
        }
        # Averaged heatmap display options added to the UI.
        avg_range_min <- suppressWarnings(as.numeric(input$AveragedHeatmapRangeMin))
        if (length(avg_range_min) != 1L || is.na(avg_range_min) ||
            !is.finite(avg_range_min) || avg_range_min >= 0) {
          avg_range_min <- -2
        }
        avg_range_max <- suppressWarnings(as.numeric(input$AveragedHeatmapRangeMax))
        if (length(avg_range_max) != 1L || is.na(avg_range_max) ||
            !is.finite(avg_range_max) || avg_range_max <= 0) {
          avg_range_max <- 2
        }
        if (avg_range_min >= avg_range_max) {
          avg_range_min <- -2
          avg_range_max <- 2
        }
        avg_show_row_names <- if (is.null(input$AveragedHeatmapShowRowNames)) {
          TRUE
        } else {
          isTRUE(input$AveragedHeatmapShowRowNames)
        }
        avg_border <- if (is.null(input$AveragedHeatmapBorder)) {
          FALSE
        } else {
          isTRUE(input$AveragedHeatmapBorder)
        }

        p <- suppressMessages(AverageHeatmap(object = cds,
                                             markerGene = features_heatmap_averaged$features_current,
                                             group.by = averaged_groups$cluster,
                                             feature.fontsize = input$AveragedHeatmapFeatureTextSize,
                                             cluster.fontsize = input$AveragedHeatmapClusterTextSize,
                                             assays = averaged_groups$assay,
                                             htRange = c(avg_range_min, 0, avg_range_max),
                                             column_names_rot = input$AveragedHeatmapClusterTextRatateAngle,
                                             cluster_columns = input$AveragedHeatmapClusterClusters,
                                             cluster_rows = input$AveragedHeatmapClusterFeatures,
                                             showRowNames = avg_show_row_names,
                                             border = avg_border,
                                             annoCol = ah_anno$annoCol,
                                             myanCol = ah_anno$myanCol))
      }
    }
    # ComplexHeatmap objects are not ggplots: the PDF is written by the
    # download handler with pdf()/print(), so only the size is captured here.
    if (input$AveragedHeatmapPlotMode) {
      plot_w <- num_or(session$clientData$output_averagedheatmap_width, 800)
      plot_h <- plot_w * num_or(input$AveragedHeatmapPlotHWRatio, 0.9)
    }else{
      plot_w <- averagedheatmap_dims$width
      plot_h <- averagedheatmap_dims$height
    }
    store_plot(plot_cache, "averagedheatmap", p, plot_w, plot_h)
    return(p)
  }, height = function(){
    if (input$AveragedHeatmapPlotMode) {
num_or(session$clientData$output_averagedheatmap_width, 800) * num_or(input$AveragedHeatmapPlotHWRatio, 1)
    }else{
      if (is.null(averagedheatmap_dims$height)) 720 else averagedheatmap_dims$height
    }
  })

  output$downloadaveragedheatmap <- downloadHandler(
    filename = function(){'AveragedHeatmap.pdf'},
    content = function(file) {
      cached <- plot_cache$averagedheatmap
      if (is.null(cached) || is.null(cached$plot)) return(invisible(NULL))
      # Same dpi convention as the ggplot exports (see save_cached_plot()).
      pdf_dpi <- getOption("SeuratExplorerPdfDpi", 72)
      pdf(file = file,
          width = num_or(cached$width, 800) / pdf_dpi,
          height = num_or(cached$height, 720) / pdf_dpi)
      # Close our own device even if print() fails, without touching other devices.
      dev_id <- grDevices::dev.cur()
      on.exit(try(grDevices::dev.off(which = dev_id), silent = TRUE), add = TRUE)
      print(cached$plot)
      grDevices::dev.off(which = dev_id)
    })

  # AveragedHeatmap Related bugs
  # when switch from a multiple level cluster, and only select one:
  # input should be dgCMatrix. eg: x <- as(x, "CsparseMatrix")
  # this error not show in UI

  ################################ Ridge Plot

  output$Ridgeplothints.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing Ridgeplothints.UI...")}
    if (length(data$extra_qc_options) == 0) {
      NULL
    } else if(length(data$extra_qc_options) > 10){
      div(
        class = "se-note-box",
        p(paste0("Also supports: ", paste0(c(data$extra_qc_options[1:10], '...'), collapse = " ")),
          class = "se-note-text")
      )
    } else{
      div(
        class = "se-note-box",
        p(paste0("Also supports: ", paste0(data$extra_qc_options, collapse = " ")),
          class = "se-note-text")
      )
    }
  })

  # define slot Choice UI
  output$RidgeplotAssaySlots.UI <- renderUI({
    req(input$RidgeplotAssay)
    if(verbose){message("SeuratExplorer: preparing RidgeplotAssaySlots.UI...")}
    slot_choices <- filter_slot(assay_info = data$assays_slots_options,
                                assay_selected = input$RidgeplotAssay,
                                allowed_slots = assay_allowed_slots[['RidgeplotAssay']])
    if (!length(slot_choices)) return(NULL)
    selectInput("RidgeplotSlot", "Slot:",
                choices = slot_choices,
                selected = if ('data' %in% slot_choices) 'data' else slot_choices[1]) # default use data slot
  })

  # refresh the parsed feature cache when the gene input or the loaded data changes
  features_ridgeplot <- reactiveValues(features_current = NA)

  observe({
    input$RidgeplotGeneSymbol
    req(data$obj, input$RidgeplotAssay)
    features_input <- CheckGene(InputGene = input$RidgeplotGeneSymbol,
                                GeneLibrary = c(rownames(data$obj@assays[[input$RidgeplotAssay]]),
                                                data$extra_qc_options))
    if (!identical(sort(isolate(features_ridgeplot$features_current)), sort(features_input))) {
      features_ridgeplot$features_current <- features_input
    }
  })

  # define the idents used
  output$RidgeplotIdentsSelected.UI <- renderUI({
    req(input$RidgeplotClusterResolution)
    req(input$RidgeplotClusterResolution %in% colnames(data$obj@meta.data))

    if(verbose){message("SeuratExplorer: preparing RidgeplotIdentsSelected.UI...")}
    shinyWidgets::pickerInput(inputId = "RidgeplotIdentsSelected", label = "Clusters Used:",
                              choices = levels(data$obj@meta.data[,input$RidgeplotClusterResolution]),
                              selected = levels(data$obj@meta.data[,input$RidgeplotClusterResolution]),
                              options = shinyWidgets::pickerOptions(actionsBox = TRUE,
                                                                    size = 10,
                                                                    selectedTextFormat = "count > 3"),
                              multiple = TRUE)
  })

  # Conditional panel: show this panel when input multiple genes and stack is set to TRUE
  output$Ridgeplot_stack_show = reactive({
    req(input$RidgeplotGeneSymbol)
    if(verbose){message("SeuratExplorer: preparing Ridgeplot_stack_show...")}
    if (length(features_ridgeplot$features_current) > 1) {
      return(TRUE)
    }else{
      return(FALSE)
    }
  })

  outputOptions(output, 'Ridgeplot_stack_show', suspendWhenHidden = FALSE)

  # Conditional panel: show this panel when input multiple genes and stack is set to TRUE
  output$Ridgeplot_stack_NotSelected = reactive({
    if(verbose){message("SeuratExplorer: preparing Ridgeplot_stack_NotSelected...")}
    !isTRUE(input$RidgeplotStackPlot)
  })

  outputOptions(output, 'Ridgeplot_stack_NotSelected', suspendWhenHidden = FALSE)

  # reset VlnSplitPlot value to FALSE when change the input gene symbols
  observe({
    req(input$RidgeplotGeneSymbol)
    if(verbose){message("SeuratExplorer: update RidgeplotStackPlot...")}
    updateCheckboxInput(session, "RidgeplotStackPlot", value = FALSE)
  })

  # Store the current plot dimensions
  ridgeplot_dims <- reactiveValues(width = 800, height = 720)

  # Custom message handlers to update plot dimensions from JavaScript
  observeEvent(input$ridgeplot_width, {
    req(input$ridgeplot_width)
    ridgeplot_dims$width <- input$ridgeplot_width
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  observeEvent(input$ridgeplot_height, {
    req(input$ridgeplot_height)
    ridgeplot_dims$height <- input$ridgeplot_height
  }, ignoreNULL = TRUE, ignoreInit = TRUE)


  output$ridgeplot_resizable_ui <- renderUI({
    if (input$RidgeplotPlotMode) {
      withSpinner(plotOutput("ridgeplot", height = "auto"), hide.ui = FALSE)
    }else{
      create_resizable_plot_ui(plot_id = 'ridgeplot', initial_width = 800, initial_height = 720)
    }
  })

  output$ridgeplot_size_ui <- renderUI({
    if (input$RidgeplotPlotMode) {
      sliderInput("RidgeplotHWRatio", label = "Adjust Height/Width Ratio:", min = 0.1, max = 4, value = 0.9, step = 0.1)
    }else{
      div(
        class = "se-tip-box",
        p("Tip: drag the right or bottom edge to resize the plot.", class = "se-note-text")
      )
    }
  })

  output$ridgeplot <- renderPlot({
    req(data$obj)
    ridge_groups <- resolve_plot_inputs(data,
                                        cluster = input$RidgeplotClusterResolution,
                                        assay = input$RidgeplotAssay,
                                        idents = input$RidgeplotIdentsSelected)

    if(verbose){message("SeuratExplorer: preparing ridgeplot...")}
    if (any(is.na(features_ridgeplot$features_current))) { # NA
      p <- empty_plot # when no symbol or wrong input, show a blank pic.
    }else{
      cds <- data$obj
      Seurat::DefaultAssay(cds) <- ridge_groups$assay
      Seurat::Idents(cds) <- ridge_groups$cluster
      cds <- subset_Seurat(cds, idents = ridge_groups$order)
      Seurat::Idents(cds) <- factor(Seurat::Idents(cds), levels = ridge_groups$order)
      # check gene again, if all the input symbols not exist in the selected assay, specially case: when switch assay!
      if((!any(features_ridgeplot$features_current %in% c(rownames(cds[[ridge_groups$assay]]), data$extra_qc_options))) | is.null(ridge_groups$order) ){
        p <- empty_plot
      }else{
        ridge_stack <- length(features_ridgeplot$features_current) > 1 && isTRUE(input$RidgeplotStackPlot)
        # "Color By" is only shown for stacked plots; every other ridge plot
        # fills by cluster. Seurat >= 5.6 honours fill.by for non-stacked plots
        # too, and the hidden selector defaults to "feature", which would give
        # every cluster the same ridge colour.
        ridge_fill_by <- if (ridge_stack && identical(input$RidgeplotFillBy, "feature")) "feature" else "ident"

        # Ridge plot options added to the UI.
        ridge_sort <- if (identical(input$RidgeplotSort, "increasing") ||
                          identical(input$RidgeplotSort, "decreasing")) {
          input$RidgeplotSort
        } else {
          FALSE
        }
        ridge_log <- isTRUE(input$RidgeplotLog)
        ridge_same_x <- isTRUE(input$RidgeplotSameXLims)
        ridge_x_max <- suppressWarnings(as.numeric(input$RidgeplotXMax))
        if (length(ridge_x_max) != 1L || is.na(ridge_x_max) ||
            !is.finite(ridge_x_max) || ridge_x_max <= 0) {
          ridge_x_max <- NULL
        }
        ridge_ncol <- suppressWarnings(as.integer(input$RidgeplotNumberOfColumns))
        if (length(ridge_ncol) != 1L || is.na(ridge_ncol) || ridge_ncol < 1L) {
          ridge_ncol <- 1L
        }
        # Seurat ignores sort, y.max and ncol in a stacked ridge layout; the UI
        # hides/ignores stale values for those controls.
        if (ridge_stack) {
          ridge_sort <- FALSE
          ridge_x_max <- NULL
          ridge_ncol <- NULL
        }
        if (ridge_log) {
          ridge_x_max <- NULL
        }
        ridge_title_size <- suppressWarnings(as.numeric(input$RidgeplotTitleSize))
        if (length(ridge_title_size) != 1L || is.na(ridge_title_size) ||
            !is.finite(ridge_title_size) || ridge_title_size < 0) {
          ridge_title_size <- 14
        }
        ridge_x_size <- input$RidgeplotXlabelSize
        if (is.null(ridge_x_size)) ridge_x_size <- 14
        ridge_y_size <- input$RidgeplotYlabelSize
        if (is.null(ridge_y_size)) ridge_y_size <- 10

        p <- Seurat::RidgePlot(object = cds,
                               features = features_ridgeplot$features_current,
                               assay = ridge_groups$assay,
                               layer = input$RidgeplotSlot,
                               ncol = ridge_ncol,
                               stack = ridge_stack,
                               fill.by = ridge_fill_by,
                               sort = ridge_sort,
                               y.max = ridge_x_max,
                               same.y.lims = ridge_same_x,
                               log = ridge_log
                               # not use group.by, use Idents(cds) <- input$RidgeplotClusterResolution
                               # because if only one level in existed in the Idents, will throw an error!
                               # group.by = input$RidgeplotClusterResolution
                               # idents = input$RidgeplotIdentsSelected
                               ) &
          ggplot2::theme(axis.text.x = ggplot2::element_text(size = ridge_x_size),
                         axis.text.y = ggplot2::element_text(size = ridge_y_size),
                         plot.title = ggplot2::element_text(size = ridge_title_size, hjust = 0.5),
                         strip.text.x = ggplot2::element_text(size = ridge_title_size, angle = -90))
        # Custom cluster colours apply whenever ridges are filled by cluster,
        # including single and non-stacked multi-feature plots.
        if (identical(ridge_fill_by, "ident")) {
          ridge_map <- get_cluster_color_map(data, ridge_groups$cluster)
          if (!is.null(ridge_map)) {
            p <- suppressMessages(p & ggplot2::scale_fill_manual(
              values = complete_cluster_colors(ridge_map, levels(Seurat::Idents(cds)))))
          }
        }
      }
    }
    if (input$RidgeplotPlotMode) {
      plot_w <- num_or(session$clientData$output_ridgeplot_width, 800)
      plot_h <- plot_w * num_or(input$RidgeplotHWRatio, 0.9)
    }else{
      plot_w <- ridgeplot_dims$width
      plot_h <- ridgeplot_dims$height
    }
    store_plot(plot_cache, "ridgeplot", p, plot_w, plot_h)
    return(p)
  }, height = function(){
    if (input$RidgeplotPlotMode) {
num_or(session$clientData$output_ridgeplot_width, 800) * num_or(input$RidgeplotHWRatio, 1)
    }else{
      if (is.null(ridgeplot_dims$height)) 720 else ridgeplot_dims$height
    }
  })
  # box plot: height = width default

  output$downloadridgeplot <- downloadHandler(
    filename = function(){'ridgeplot.pdf'},
    content = function(file) {
      save_cached_plot(plot_cache, "ridgeplot", file)
    })

  ################################ Cell ratio Plot

  # define Fill choices
  output$CellratioFillChoice.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing CellratioFillChoice.UI...")}
    selectInput("CellratioFillChoice","Fill by:",
                choices = data$cluster_options,
                selected = data$cluster_default)
  })

  # define X choices
  output$CellratioXChoice.UI <- renderUI({
    req(input$CellratioFillChoice)
    if(verbose){message("SeuratExplorer: preparing CellratioXChoice.UI...")}
    selectInput("CellratioXChoice",
                "X axis (sample):",
                choices = data$cluster_options[!data$cluster_options %in% input$CellratioFillChoice])
  })

  # define Facet choices
  output$CellratioFacetChoice.UI <- renderUI({
    req(input$CellratioXChoice)
    if(verbose){message("SeuratExplorer: preparing CellratioFacetChoice.UI...")}
    selectInput("CellratioFacetChoice","Facet by:",
                choices = c("None" = "None",
                            data$cluster_options[!data$cluster_options %in%
                                                   c(input$CellratioFillChoice, input$CellratioXChoice)]),
                selected = "None")
  })

  # Level of the fill column drawn by the grouped-bar style ("Level to show")
  output$CellratioGroupLevel.UI <- renderUI({
    req(input$CellratioFillChoice)
    req(input$CellratioFillChoice %in% colnames(data$obj@meta.data))
    col <- data$obj@meta.data[[input$CellratioFillChoice]]
    lv <- levels(col)
    if (is.null(lv)) lv <- sort(unique(as.character(col)))
    lv <- lv[!is.na(lv)]
    if (length(lv) == 0) return(NULL)
    selectInput("CellratioGroupLevelChoice", "Level to show:",
                choices = lv, selected = lv[1])
  })

  # Options whose default depends on the plot style: switching the style resets
  # them to the default of that style.
  #   * Show percentages: off for flow (labels inside the segments), on for the
  #     grouped style (its reference look prints the labels above the bars)
  #   * Legend position: right for flow, top for the grouped style
  #   * Axis text / title size: 13.2 / 16.5 pt for flow (rel(1.2)/rel(1.5) of
  #     the 11pt theme), 12.5 / 14.5 pt for the grouped style
  observeEvent(input$CellratioPlotStyle, {
    style <- input$CellratioPlotStyle
    if (is.null(style) || length(style) != 1L || is.na(style) ||
        !style %in% c("flow", "grouped")) return()
    grouped <- identical(style, "grouped")
    shiny::updateCheckboxInput(session, "CellratioShowPercent", value = grouped)
    shiny::updateSelectInput(session, "CellratioLegendPos",
                             selected = if (grouped) "top" else "right")
    shiny::updateSliderInput(session, "CellratioAxisTextSize",
                             value = if (grouped) 12.5 else 13.2)
    shiny::updateSliderInput(session, "CellratioAxisTitleSize",
                             value = if (grouped) 14.5 else 16.5)
  }, ignoreInit = TRUE)

  # Subset Cells: one or more filter rows on cluster/metadata columns. Within a
  # row the levels are combined with `%in%`, across rows the conditions are
  # combined as an intersection - the same behaviour as "Step 1: Filter Cells"
  # in the DEGs tab. A row whose selection is untouched (every level) or
  # cleared (no level) is inactive, so the default configuration keeps all cells
  # and the plot behaves exactly as before this feature existed.
  cellratioFilterState <- reactiveValues(count = 1L)

  # Row 1 keeps the original input ids so existing references (tests,
  # bookmarks, helpers) keep working; rows 2-10 add a numeric suffix.
  cellratio_filter_ids <- function(i) {
    if (i == 1L) {
      list(col = "CellratioSubsetCells",
           vals = "CellratioSubsetCellsSelectedClusters")
    } else {
      list(col = paste0("CellratioSubsetCells_", i),
           vals = paste0("CellratioSubsetCellsValues_", i))
    }
  }

  # Never let the row counter run outside 1..length(data$cluster_options).
  cellratio_row_count <- function() {
    n <- cellratioFilterState$count
    if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1L) return(1L)
    as.integer(n)
  }

  cellratio_max_filters <- function() {
    max(1L, length(data$cluster_options))
  }

  observeEvent(input$CellratioSubsetCellsAddFilter, {
    if (cellratio_row_count() < cellratio_max_filters()) {
      cellratioFilterState$count <- cellratio_row_count() + 1L
    }
  }, ignoreInit = TRUE)

  output$CellratioSubsetCellsAddFilter.UI <- renderUI({
    if (cellratio_row_count() >= cellratio_max_filters()) return(NULL)
    div(style = paste0("margin: 0 0 2px 10px; display: flex; ",
                       "align-items: center; gap: 4px;"),
        actionLink("CellratioSubsetCellsAddFilter", label = NULL,
                   icon = icon("plus-circle"),
                   style = "color: #6D28D9; font-size: 15px;"),
        tags$span("Add filter condition",
                  style = "color: #5C636A; font-size: 13px;"))
  })

  # Remove buttons are pre-created for rows 2-10, like the DEGs filter rows.
  lapply(2:10, function(ii) {
    observeEvent(input[[paste0("CellratioSubsetCellsRemove_", ii)]], {
      if (ii <= cellratio_row_count()) {
        cellratioFilterState$count <- max(1L, cellratio_row_count() - 1L)
      }
    }, ignoreInit = TRUE)
  })

  # Changing the column of a row resets that row's level picker to "all levels".
  lapply(1:10, function(ii) {
    observeEvent(input[[cellratio_filter_ids(ii)$col]], {
      col <- input[[cellratio_filter_ids(ii)$col]]
      if (is.null(data$obj) || is.null(col) || length(col) != 1L ||
          !col %in% colnames(data$obj@meta.data)) {
        return(invisible(NULL))
      }
      level_choices <- levels(data$obj@meta.data[[col]])
      shinyWidgets::updatePickerInput(session,
                                      inputId = cellratio_filter_ids(ii)$vals,
                                      choices = level_choices,
                                      selected = level_choices)
      invisible(NULL)
    }, ignoreInit = FALSE, ignoreNULL = TRUE)
  })

  # When "Fill by" changes the first filter row follows it - but only while that
  # row has not been narrowed, so an explicit filter is never silently dropped.
  observeEvent(input$CellratioFillChoice, {
    if (is.null(data$obj)) return(invisible(NULL))
    fill_col <- input$CellratioFillChoice
    if (is.null(fill_col) || length(fill_col) != 1L ||
        !fill_col %in% colnames(data$obj@meta.data)) {
      return(invisible(NULL))
    }
    cur_col <- input$CellratioSubsetCells
    if (!is.null(cur_col) && length(cur_col) == 1L &&
        identical(as.character(cur_col), as.character(fill_col))) {
      return(invisible(NULL))
    }
    cur_levels <- if (!is.null(cur_col) && length(cur_col) == 1L &&
                      cur_col %in% colnames(data$obj@meta.data)) {
      levels(data$obj@meta.data[[cur_col]])
    } else {
      character(0)
    }
    vals <- input$CellratioSubsetCellsSelectedClusters
    row_is_untouched <- is.null(vals) || length(vals) == 0 ||
      (length(cur_levels) > 0 && all(cur_levels %in% vals))
    if (!row_is_untouched) return(invisible(NULL))
    new_levels <- levels(data$obj@meta.data[[fill_col]])
    shiny::updateSelectInput(session, inputId = "CellratioSubsetCells",
                                    choices = data$cluster_options,
                                    selected = fill_col)
    shinyWidgets::updatePickerInput(session,
                                    inputId = "CellratioSubsetCellsSelectedClusters",
                                    choices = new_levels,
                                    selected = new_levels)
    invisible(NULL)
  }, ignoreInit = TRUE)

  # renderUI only depends on the row count and the data; current selections are
  # preserved with isolate() so adding or removing a row does not reset them.
  output$CellratioSubsetCells.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing CellratioSubsetCells.UI...")}
    req(data$obj)
    choices <- data$cluster_options
    if (length(choices) == 0) return(NULL)
    # Default filter column: follow "Fill by" so that the filter and the bars
    # refer to the same annotation, exactly as "Clusters Used" used to.
    default_col <- isolate(input$CellratioFillChoice)
    if (is.null(default_col) || length(default_col) != 1L ||
        !default_col %in% choices) {
      default_col <- data$cluster_default
    }
    if (is.null(default_col) || !default_col %in% choices) default_col <- choices[1]

    n_rows <- cellratio_row_count()
    lapply(seq_len(n_rows), function(i) {
      ids <- cellratio_filter_ids(i)
      cur_col <- isolate(input[[ids$col]])
      cur_vals <- isolate(input[[ids$vals]])
      if (is.null(cur_col) || length(cur_col) != 1L || !cur_col %in% choices) {
        cur_col <- default_col
      }
      level_choices <- levels(data$obj@meta.data[[cur_col]])
      cur_vals <- if (!is.null(cur_vals) && any(cur_vals %in% level_choices)) {
        intersect(cur_vals, level_choices)
      } else {
        level_choices
      }

      # One condition per card. The column selector and the level picker are
      # stacked on two lines: side by side they were too cramped in the 3/12
      # sidebar, and the remove button stole width from the picker. Input ids
      # are unchanged, so the filtering logic is untouched.
      div(
        style = paste0("padding: 8px 10px 2px 10px; margin-bottom: 8px; ",
                       "background: #ffffff; border: 1px solid #ede9fe; ",
                       "border-radius: 6px;"),
        if (n_rows > 1L) {
          div(style = paste0("display: flex; align-items: center; ",
                             "justify-content: space-between; margin-bottom: 4px;"),
              tags$span(paste0("Condition ", i),
                        style = "font-size: 11px; font-weight: 600; color: #6D28D9;"),
              if (i > 1L) actionLink(paste0("CellratioSubsetCellsRemove_", i),
                                     label = NULL, icon = icon("times-circle"),
                                     style = "color: #B42318; font-size: 14px;"))
        },
        div(style = "margin-bottom: 6px;",
            selectInput(ids$col, label = "Filter Cells By:",
                        choices = choices, selected = cur_col,
                        width = "100%")),
        shinyWidgets::pickerInput(inputId = ids$vals,
                                  label = "Keep:",
                                  choices = level_choices,
                                  selected = cur_vals,
                                  multiple = TRUE,
                                  width = "100%",
                                  options = shinyWidgets::pickerOptions(
                                    actionsBox = TRUE, size = 10,
                                    selectedTextFormat = "count > 3"))
      )
    })
  })

  # Active conditions as a named list `column -> levels to keep`, e.g.
  # list(celltype = c("T cell", "B cell"), sample = "S1"). Several rows on the
  # same column are narrowed by intersecting their level vectors. NULL means
  # "no condition is active" and is what keeps the default behaviour intact.
  cellratio_subset_filters <- reactive({
    if (is.null(data$obj)) return(NULL)
    filters <- list()
    for (i in seq_len(cellratio_row_count())) {
      ids <- cellratio_filter_ids(i)
      col <- input[[ids$col]]
      vals <- input[[ids$vals]]
      if (is.null(col) || length(col) != 1L ||
          !col %in% colnames(data$obj@meta.data)) next
      # A cleared row keeps the previous behaviour of "no filter" instead of
      # drawing an empty plot.
      if (is.null(vals) || length(vals) == 0) next
      level_choices <- levels(data$obj@meta.data[[col]])
      # Every level selected is the same as no filter; skip that row.
      if (length(level_choices) == 0 || all(level_choices %in% vals)) next
      filters[[col]] <- if (is.null(filters[[col]])) {
        as.character(vals)
      } else {
        intersect(filters[[col]], as.character(vals))
      }
    }
    if (length(filters) == 0) return(NULL)
    filters
  })

  # Cells kept by all active conditions (intersection). NULL means "no filter is
  # active", in which case the plot and the table keep every cell, so the
  # default configuration reproduces the previous behaviour exactly.
  cellratio_subset_cells <- reactive({
    if (is.null(data$obj)) return(NULL)
    filters <- cellratio_subset_filters()
    if (is.null(filters)) return(NULL)
    subset_cells_by_filters(data$obj@meta.data, filters)
  })

  # One-line feedback so the active subset is visible next to the controls.
  output$CellratioSubsetCellsHint.UI <- renderUI({
    req(data$obj)
    filters <- cellratio_subset_filters()
    keep <- cellratio_subset_cells()
    total <- ncol(data$obj)
    if (is.null(keep)) {
      return(p(paste0("No subset: all ", format(total, big.mark = ","),
                      " cells are used."),
               style = paste0("font-size: 11px; color: #5C636A;",
                              "margin: 6px 0 0 0; padding-top: 6px;",
                              "border-top: 1px solid #ede9fe;")))
    }
    n_cond <- length(filters)
    p(paste0("Subset active (", n_cond, if (n_cond > 1L) " conditions" else " condition",
             "): ", format(length(keep), big.mark = ","), " of ",
             format(total, big.mark = ","), " cells kept."),
      style = paste0("font-size: 11px; color: #6D28D9;",
                     "margin: 6px 0 0 0; padding-top: 6px;",
                     "border-top: 1px solid #ede9fe;"))
  })

  # Revise FacetChoice which will be appropriate for plot
  FacetChoice.Revised <- reactive({
    req(input$CellratioFacetChoice)
    if(verbose){message("SeuratExplorer: FacetChoice.Revised...")}
    # Revise the Split choice
    if(is.na(input$CellratioFacetChoice) | input$CellratioFacetChoice == "None") {
      return(NULL)
    }else{
      return(input$CellratioFacetChoice)
    }
  })

  # Store the current plot dimensions
  cellratioplot_dims <- reactiveValues(width = 800, height = 720)

  # Width measured by a ResizeObserver on the plot container (same idea as
  # dimplot_width): changes smaller than ~30px - a scrollbar appearing, or the
  # layout settling after a sidebar group collapses - are ignored in JS, and a
  # transient NULL / 0 width falls back to 800 instead of producing a zero
  # height, which would make the browser resize the output and retrigger the
  # render in an endless loop.
  cellratioplot_width <- shiny::reactive({
    w <- input$cellratioplot_measured_width
    if (is.null(w) || length(w) != 1L || !is.finite(w) || w <= 0) {
      w <- session$clientData$output_cellratioplot_width
    }
    if (is.null(w) || length(w) != 1L || !is.finite(w) || w <= 0) 800 else w
  })

  # Custom message handlers to update plot dimensions from JavaScript
  observeEvent(input$cellratioplot_width, {
    req(input$cellratioplot_width)
    cellratioplot_dims$width <- input$cellratioplot_width
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  observeEvent(input$cellratioplot_height, {
    req(input$cellratioplot_height)
    cellratioplot_dims$height <- input$cellratioplot_height
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  output$cellratioplot_resizable_ui <- renderUI({
    if (input$CellratioMode) {
      withSpinner(plotOutput("cellratioplot", height = "auto"), hide.ui = FALSE)
    }else{
      create_resizable_plot_ui(plot_id = 'cellratioplot', initial_width = 800, initial_height = 720)
    }
  })

  output$cellratioplot_size_ui <- renderUI({
    if (input$CellratioMode) {
      sliderInput("CellratioPlotHWRatio", label = "Adjust Height/Width Ratio", min = 0.1, max = 4, value = 0.9)
    }else{
      div(
        class = "se-tip-box",
        p("Tip: drag the right or bottom edge to resize the plot.", class = "se-note-text")
      )
    }
  })

  # plot
  output$cellratioplot <- renderPlot({
    req(input$CellratioFillChoice, input$CellratioXChoice)
    req(input$CellratioFillChoice %in% colnames(data$obj@meta.data))
    req(input$CellratioXChoice %in% colnames(data$obj@meta.data))
    req(input$CellratioFillChoice != input$CellratioXChoice)

    fill_levels <- levels(data$obj@meta.data[[input$CellratioFillChoice]])
    # "Clusters Used" was removed: every level of the fill column is drawn and
    # the cell subset is narrowed with the "Subset Cells" filters instead.
    cr_fill_order <- fill_levels
    cr_sample_levels <- levels(data$obj@meta.data[[input$CellratioXChoice]])
    cr_facet_levels <- if (is.null(FacetChoice.Revised())) NULL else
      levels(data$obj@meta.data[[FacetChoice.Revised()]])

    if(verbose){message("SeuratExplorer: preparing cellratioplot...")}
      cds <- data$obj
    # Cells removed by the "Subset Cells" filter (NULL = no filter is active).
    cr_cells <- cellratio_subset_cells()
    # Contradictory filter conditions can keep no cell at all; show a blank
    # plot instead of an error (the hint below the controls reports 0 kept).
    if (!is.null(cr_cells) && length(cr_cells) == 0) return(empty_plot)
    # Custom cluster colours take precedence over the palette selector.
    cr_map <- get_cluster_color_map(data, isolate(input$CellratioFillChoice))
    cr_fill <- if (is.null(cr_map)) NULL else
      complete_cluster_colors(cr_map, cr_fill_order)
    # Optional percentage labels (see cellRatioPlot())
    show_pct <- isTRUE(input$CellratioShowPercent)
    pct_cutoff <- if (is.null(input$CellratioPercentCutoff)) 2.5 else input$CellratioPercentCutoff
    pct_size <- num_or(input$CellratioPercentSize, 4)
    # selectInput() values arrive as strings ("0"/"1"/"2"); cellRatioPlot()
    # converts them with as.integer(), so pass them through unchanged.
    pct_digits <- input$CellratioPercentDigits
    if (is.null(pct_digits)) pct_digits <- 1
    pct_text_col <- input$CellratioPercentColor
    if (is.null(pct_text_col)) pct_text_col <- "auto"
    pct_list_rare <- isTRUE(input$CellratioPercentListRare)
    show_sample_n <- isTRUE(input$CellratioShowSampleSize)
    # Plot style: "flow" = existing stacked bars with alluvial flows;
    # "grouped" = reference-style dodged bars (colour group = Facet by column,
    # one level of the Fill by column shown, percentages above the bars).
    cr_style <- input$CellratioPlotStyle
    if (is.null(cr_style) || length(cr_style) != 1L || is.na(cr_style) ||
        !cr_style %in% c("flow", "grouped")) cr_style <- "flow"

    # Legend position is shared by both styles ("right" is the flow default,
    # "top" the grouped default; switching the style resets it).
    legend_pos <- input$CellratioLegendPos
    if (is.null(legend_pos) || length(legend_pos) != 1L || is.na(legend_pos) ||
        !legend_pos %in% c("top", "right", "bottom", "none")) {
      legend_pos <- if (identical(cr_style, "grouped")) "top" else "right"
    }

    if (identical(cr_style, "grouped")) {
      cr_facet_col <- FacetChoice.Revised()
      # Custom cluster colours saved for the group column, when there are any;
      # otherwise cellRatioPlot() falls back to the reference palette.
      cr_group_values <- NULL
      if (!is.null(cr_facet_col)) {
        grp_map <- get_cluster_color_map(data, cr_facet_col)
        if (!is.null(grp_map)) {
          grp_levels <- levels(data$obj@meta.data[[cr_facet_col]])
          if (is.null(grp_levels)) {
            grp_levels <- unique(as.character(data$obj@meta.data[[cr_facet_col]]))
          }
          cr_group_values <- complete_cluster_colors(grp_map, grp_levels)
        }
      }
      # Y-axis upper limit: "auto" (NULL), "100" (= 100%) or a custom percentage
      cr_ymax <- NULL
      cr_ymax_sel <- input$CellratioYMax
      if (length(cr_ymax_sel) == 1L && !is.na(cr_ymax_sel)) {
        if (identical(cr_ymax_sel, "100")) {
          cr_ymax <- 1
        } else if (identical(cr_ymax_sel, "custom")) {
          cr_ymax_val <- suppressWarnings(as.numeric(input$CellratioYMaxCustom))
          if (length(cr_ymax_val) == 1L && is.finite(cr_ymax_val) &&
              cr_ymax_val > 0) {
            cr_ymax <- min(100, cr_ymax_val) / 100
          }
        }
      }
      p <- cellRatioPlot(object = cds,
                         idents = cr_fill_order,
                         sample.name = isolate(input$CellratioXChoice),
                         sample.order = cr_sample_levels,
                         celltype.name = isolate(input$CellratioFillChoice),
                         celltype.order = cr_fill_order,
                         facet.name = cr_facet_col,
                         facet.order = cr_facet_levels,
                         fill.values = NULL,
                         show_percent = isTRUE(input$CellratioShowPercent),
                         percent_digits = pct_digits,
                         percent_size = pct_size,
                         style = "grouped",
                         group.level = input$CellratioGroupLevelChoice,
                         group.values = cr_group_values,
                         bar.width = input$CellratioBarWidth,
                         bar.gap = input$CellratioBarGap,
                         y.max = cr_ymax,
                         y.step = input$CellratioYStep,
                         axis.text.size = input$CellratioAxisTextSize,
                         axis.title.size = input$CellratioAxisTitleSize,
                         legend.pos = legend_pos,
                         cells = cr_cells)
    } else if (is.null(FacetChoice.Revised())) { # not facet
      p <- cellRatioPlot(object = cds,
                         idents = cr_fill_order,
                         sample.name = isolate(input$CellratioXChoice),
                         sample.order = cr_sample_levels,
                         celltype.name = isolate(input$CellratioFillChoice),
                         celltype.order = cr_fill_order,
                         facet.name = NULL,
                         facet.order = NULL,
                         col.width = input$CellratioColumnWidth,
                         flow.alpha = input$CellratioFlowAlpha,
                         flow.curve = input$CellratioFlowCurve,
                         fill.values = cr_fill,
                         show_percent = show_pct,
                         percent_cutoff = pct_cutoff,
                         percent_size = pct_size,
                         percent_digits = pct_digits,
                         percent_text_color = pct_text_col,
                         list_rare = pct_list_rare,
                         show_sample_size = show_sample_n,
                         axis.text.size = input$CellratioAxisTextSize,
                         axis.title.size = input$CellratioAxisTitleSize,
                         legend.pos = legend_pos,
                         cells = cr_cells)
    }else{
      p <- cellRatioPlot(object = cds,
                         idents = cr_fill_order,
                         sample.name = isolate(input$CellratioXChoice),
                         sample.order = cr_sample_levels,
                         celltype.name = isolate(input$CellratioFillChoice),
                         celltype.order = cr_fill_order,
                         facet.name = FacetChoice.Revised(),
                         facet.order = cr_facet_levels,
                         col.width = input$CellratioColumnWidth,
                         flow.alpha = input$CellratioFlowAlpha,
                         flow.curve = input$CellratioFlowCurve,
                         fill.values = cr_fill,
                         show_percent = show_pct,
                         percent_cutoff = pct_cutoff,
                         percent_size = pct_size,
                         percent_digits = pct_digits,
                         percent_text_color = pct_text_col,
                         list_rare = pct_list_rare,
                         show_sample_size = FALSE,
                         axis.text.size = input$CellratioAxisTextSize,
                         axis.title.size = input$CellratioAxisTitleSize,
                         legend.pos = legend_pos,
                         cells = cr_cells)
    }
    if (input$CellratioRotateAxis) {
      p <- p & ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45,
                                                                  vjust = 1,
                                                                  hjust=1))
    }

    show_legend <- if (is.null(input$CellratioShowLegend)) TRUE else isTRUE(input$CellratioShowLegend)
    if (!show_legend || identical(legend_pos, "none")) {
      p <- p & ggplot2::theme(legend.position = "none")
    } else if (!identical(cr_style, "grouped") && identical(legend_pos, "right")) {
      # Legend placement and direction already come from cellRatioPlot(). The
      # flow style lays its vertical (right-hand) legend out in columns; the
      # horizontal top/bottom legends keep the default guide, because
      # guide_legend(ncol = 1) would stack the keys into a single column.
      legend_ncol <- suppressWarnings(as.integer(input$CellratioLegendNcol))
      if (length(legend_ncol) != 1L || is.na(legend_ncol) || legend_ncol < 1L) {
        legend_ncol <- 1L
      }
      p <- p & ggplot2::guides(
        fill = ggplot2::guide_legend(
          ncol = legend_ncol,
          override.aes = list(alpha = 1)
        )
      )
    }

    if (input$CellratioMode) {
      plot_w <- num_or(cellratioplot_width(), 800)
      plot_h <- plot_w * num_or(input$CellratioPlotHWRatio, 0.9)
    }else{
      plot_w <- cellratioplot_dims$width
      plot_h <- cellratioplot_dims$height
    }
    store_plot(plot_cache, "cellratioplot", p, plot_w, plot_h)
    return(p)
  }, width = function(){
    if (isTRUE(input$CellratioMode)) {
      # Render at the ResizeObserver-measured container width (>= 30 px
      # hysteresis, see cellratioplot_width()) instead of Shiny's default
      # clientData width: a scrollbar appearing / disappearing shifts the
      # width by ~17 px and would otherwise retrigger this render endlessly.
      num_or(cellratioplot_width(), 800)
    }else{
      num_or(session$clientData$output_cellratioplot_width, 800)
    }
  }, height = function(){
    if (isTRUE(input$CellratioMode)) {
      # Keep the auto height stable: the output width can briefly be NULL / 0
      # while the dashboard lays out, and a zero height makes the browser
      # resize the output again, which would retrigger this render.
      num_or(cellratioplot_width(), 800) *
        num_or(input$CellratioPlotHWRatio, 0.9)
    }else{
      if (is.null(cellratioplot_dims$height)) 720 else cellratioplot_dims$height
    }
  })

  # download
  output$downloadcellratioplot <- downloadHandler(
    filename = function(){'cellratioplot.pdf'},
    content = function(file) {
      save_cached_plot(plot_cache, "cellratioplot", file)
    })

  output$CellratioManyClustersHint.UI <- renderUI({
    req(input$CellratioFillChoice)
    req(input$CellratioFillChoice %in% colnames(data$obj@meta.data))
    n <- length(levels(data$obj@meta.data[[input$CellratioFillChoice]]))
    if (n <= 20) return(NULL)
    p(paste0("This resolution has ", n,
             " clusters. If the legend is too long, hide it or use 'Highlight Clusters' in the Dim Reduction Plot."),
      style = "font-size: 11px; color: #92400E; margin: 2px 0 0 0;")
  })

  output$cellratiodata <-  DT::renderDT(server=FALSE,{
    req(input$CellratioFillChoice)
    req(input$CellratioFillChoice %in% colnames(data$obj@meta.data))
    req(input$CellratioXChoice %in% colnames(data$obj@meta.data))

    meta <- data$obj@meta.data
    # keep only the cells that pass the "Subset Cells" filter, if any
    cr_cells <- cellratio_subset_cells()
    if (!is.null(cr_cells)) {
      meta <- meta[rownames(meta) %in% cr_cells, , drop = FALSE]
    }
    # filters that keep no cell produce an empty table instead of an error
    if (nrow(meta) == 0) return(DT::datatable(data.frame()))
    # "Clusters Used" was removed: the cells kept by "Subset Cells" already
    # decide which fill levels exist, and as.character() below means table()
    # only reports the levels that are actually present.
    meta[,input$CellratioFillChoice] <- as.character(meta[,input$CellratioFillChoice])
    if (is.null(FacetChoice.Revised())) {
      df <- reshape2::melt(table(meta[,input$CellratioFillChoice], meta[,input$CellratioXChoice]))
      colnames(df) <- c(input$CellratioFillChoice, input$CellratioXChoice, 'cell_counts')
    }else{
      df <- reshape2::melt(table(meta[,input$CellratioFacetChoice], meta[, input$CellratioFillChoice], meta[, input$CellratioXChoice]))
      colnames(df) <- c(input$CellratioFacetChoice, input$CellratioFillChoice, input$CellratioXChoice, 'cell_counts')
    }
    # Percentages within the same group used by cellRatioPlot(): per x-axis
    # sample, or per sample x facet when faceting. They therefore match the
    # labels drawn inside the bars. The decimal places follow the plot setting.
    grp <- if (is.null(FacetChoice.Revised())) {
      df[[input$CellratioXChoice]]
    } else {
      interaction(df[[input$CellratioFacetChoice]], df[[input$CellratioXChoice]],
                  drop = TRUE)
    }
    denom <- ave(df$cell_counts, grp, FUN = sum)
    df$percent <- ifelse(denom > 0, df$cell_counts / denom, NA_real_)
    pct_digits_tbl <- input$CellratioPercentDigits
    if (is.null(pct_digits_tbl)) pct_digits_tbl <- 1
    pct_digits_tbl <- suppressWarnings(as.integer(pct_digits_tbl))
    if (length(pct_digits_tbl) != 1L || is.na(pct_digits_tbl) ||
        pct_digits_tbl < 0 || pct_digits_tbl > 2) pct_digits_tbl <- 1L
    return(DT::formatPercentage(
      DT::datatable(df,
                    extensions = 'Buttons',
                    options = list(scrollX=TRUE,
                                     paging = TRUE,
                                     searching = TRUE,
                                     fixedColumns = TRUE,
                                     autoWidth = TRUE,
                                     ordering = TRUE,
                                     dom = 'Bfrtip',
                                     buttons = list('copy',
                                                    list(extend = 'csv', title = "CellPercentage"),
                                                    list(extend = 'excel', title = "CellPercentage")))),
      'percent', pct_digits_tbl))
  })
  # bugs
  # fill in choice will trigger Cluster used and X axis choice and facet choice
  # so change fill in choice will trigger render plot update twice at least! no good solutions for now.



  ################################ DEGs analysis
  DEGs <- reactiveValues(degs = NULL, degs_ready = FALSE, run_info = NULL,
                         warnings = character(0))
  # Two-group DEGs and sample-level DE keep their own results, so the three
  # result cards can never overwrite each other.
  DEGsTwo <- reactiveValues(degs = NULL, degs_ready = FALSE, run_info = NULL,
                            warnings = character(0), covariates = character(0))
  PbRes   <- reactiveValues(degs = NULL, degs_ready = FALSE, run_info = NULL,
                            warnings = character(0))

  # Long computations are executed in chunks (one cluster / one batch of cells
  # per event-loop tick) so pending input is processed in between. A Cancel
  # click therefore stops the run at the next chunk boundary.
  # NOTE: later() callbacks are NOT reactive contexts, so neither the cancel
  # flag nor the run token may be reactiveVal()/input$ - they live in a plain
  # environment, which is readable from any context.
  long_task_state <- new.env(parent = emptyenv())
  long_task_state$cancelled <- FALSE
  # Run token: a scheduled step belonging to an older run exits immediately, so
  # two overlapping runs can never write into each other's results.
  long_task_state$seq <- 0L
  observeEvent(input$ClustermarkersCancel, { long_task_state$cancelled <- TRUE }, ignoreInit = TRUE)
  observeEvent(input$TopGenesCancel,       { long_task_state$cancelled <- TRUE }, ignoreInit = TRUE)
  observeEvent(input$TopCorrelationCancel, { long_task_state$cancelled <- TRUE }, ignoreInit = TRUE)
  observeEvent(input$PbCancel,             { long_task_state$cancelled <- TRUE }, ignoreInit = TRUE)

  # Dynamic filter counter for multi-filter in Step 1 (DEGs for two groups)
  degFilterState <- reactiveValues(count = 1)

  output$DEGs_ready <- reactive({
    return(DEGs$degs_ready)
  })

  outputOptions(output, 'DEGs_ready', suspendWhenHidden=FALSE)

  # Part-1: Cluster Markers

  observeEvent(input$DEGsClusterMarkersAnalysis, {
    if(verbose){message("SeuratExplorer: preparing DEGsClusterMarkersAnalysis...")}
    cds <- data$obj
    all_clusters <- levels(cds@meta.data[,input$ClusterMarkersClusterResolution])
    n_groups <- length(all_clusters)
    # "For:" narrows the run to one cluster: FindMarkers() then contrasts that
    # cluster with the rest of the cells, so the run has a single step. The
    # resolution itself still has to define two groups to compare against.
    cm_for <- input$ClusterMarkersFor
    single_cluster <- !is.null(cm_for) && length(cm_for) == 1 && nzchar(cm_for) &&
      !identical(cm_for, "__all__")
    total_clusters <- if (single_cluster) 1L else n_groups
    if (n_groups < 2) {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Nothing to compare"),
        tags$div(
          tags$p("This cluster resolution has only one group."),
          tags$small(style = "color: #5C636A;", "Marker genes need at least two groups; choose a resolution with more clusters.")
        ),
        easyClose = TRUE,
        footer = modalButton("OK"),
        size = "m"
      ))
    }else{
      wait_modal("Calculating Cluster Markers",
                 detail = "Please wait a moment!",
                 extra = tagList(presto_missing_ui(),
                                 div(id = 'clustermarkers_log_output')),
                 note = "Cancel stops the run once the cluster currently being tested has finished.",
                 progress_id = "clustermarkers_progress",
                 cancel_id = "ClustermarkersCancel",
                 total = total_clusters)
      prefix_ok <- tryCatch({
        if (is.null(input$DEGsAssay)) {
          if (DefaultAssay(cds) == 'SCT') {
            cds <- check_SCT_assay(cds)
          }
        } else if (input$DEGsAssay == "SCT") {
          cds <- check_SCT_assay(cds)
        }

        cluster_res <- input$ClusterMarkersClusterResolution
        if (!is.null(cluster_res) && !identical(cluster_res, "ident")) {
          Idents(cds) <- cluster_res
        }
        idents_all <- sort(unique(Idents(cds)))
        TRUE
      }, error = function(e) {
        removeModal()
        show_error("Cluster markers failed", conditionMessage(e))
        FALSE
      })
      if (!isTRUE(prefix_ok)) return()
      # A single-cluster run uses that cluster as ident.1 and every other cell as
      # ident.2 (FindMarkers' default), so the loop below makes one step.
      if (single_cluster) {
        if (!cm_for %in% as.character(idents_all)) {
          removeModal()
          show_error("Cluster markers failed",
                     paste0("Cluster '", cm_for, "' is not part of resolution '",
                            cluster_res, "'."),
                     subtitle = paste0("Choose another cluster in 'For:', or set it ",
                                       "back to \"All clusters\"."))
          return()
        }
        idents_all <- cm_for
      }
      total_clusters <- length(idents_all)

      long_task_state$cancelled <- FALSE
      my_seq <- long_task_state$seq + 1L
      long_task_state$seq <- my_seq
      deg_testuse <- input$testuse
      deg_logfc   <- input$logfcthreshold
      deg_minpct  <- input$minpct
      deg_mindiff <- if (input$mindiffpct == 0) -Inf else input$mindiffpct
      deg_assay   <- input$DEGsAssay
      parts <- vector("list", length(idents_all))
      current <- 0L

      assemble <- function() {
        res <- finalize_find_all_markers(parts)
        removeModal()
        if (nrow(res) == 0) {
          showModal(modalDialog(
            title = tagList(icon("exclamation-triangle"), "Warning"),
            tags$div(
              tags$p("No marker genes found."),
              tags$small(style = "color: #5C636A;",
                         "Try relaxing the logFC / min.pct thresholds, or check the selected assay.")
            ),
            easyClose = TRUE, footer = modalButton("OK"), size = "m"
          ))
          return(invisible(NULL))
        }
        DEGs$warnings <- character(0)
        DEGs$degs <- res
        DEGs$degs_ready <- TRUE
        DEGs$run_info <- run_info_line(
          paste(nrow(res), "markers"),
          if (single_cluster) paste("for: cluster", cm_for) else
            paste(length(unique(res$cluster)), "clusters"),
          paste("test:", deg_testuse),
          paste("logFC >=", deg_logfc),
          paste("min.pct:", deg_minpct),
          paste("assay:", assay_label(deg_assay, cds)),
          obj = cds)
        updateTabsetPanel(session, "DegsResultTabs", selected = "degs_markers")
        showNotification(  ui = tagList(
          icon("check-circle", style = "color: #047857; margin-right: 5px;"),
          "Cluster markers ready."
        ),  type = "message", duration = 5)
        invisible(NULL)
      }

      # One cluster per tick: identical results to Seurat::FindAllMarkers,
      # but the event loop stays free between clusters.
      step_body <- function() {
        if (!identical(long_task_state$seq, my_seq)) return(invisible(NULL))
        if (long_task_state$cancelled) {
          removeModal()
          showNotification(ui = tagList(icon("ban", style = "margin-right: 5px;"),
                                        "Cluster markers cancelled."),
                           type = "warning", duration = 5)
          return(invisible(NULL))
        }
        current <<- current + 1L
        if (current > length(idents_all)) {
          assemble()
          return(invisible(NULL))
        }
        cl <- idents_all[current]
        shinyjs::html(id = "clustermarkers_progress_text",
                      html = paste0("Processing cluster: ", cl, " (",
                                    round((current - 1L) / total_clusters * 100, 1), "%)"))
        updateProgressBar(session, id = "clustermarkers_progress",
                          value = current - 1L, total = total_clusters)

        out <- tryCatch(
          find_markers_one_cluster(object = cds, cluster = cl,
                                   cluster_col = cluster_res,
                                   assay = deg_assay,
                                   test.use = deg_testuse,
                                   logfc.threshold = deg_logfc,
                                   min.pct = deg_minpct,
                                   min.diff.pct = deg_mindiff,
                                   only.pos = TRUE),
          error = function(e) e
        )

        if (inherits(out, "error")) {
          removeModal()
          showModal(modalDialog(
            title = tagList(icon("exclamation-triangle"), "Error"),
            tags$div(
              tags$p("Marker calculation failed:"),
              tags$pre(style = "color: #B42318; white-space: pre-wrap;", out$message)
            ),
            easyClose = TRUE,
            footer = modalButton("OK"),
            size = "l"
          ))
          return(invisible(NULL))
        }

        parts[[current]] <<- out
        updateProgressBar(session, id = "clustermarkers_progress",
                          value = current, total = total_clusters)
        shinyjs::html(id = "clustermarkers_progress_text",
                      html = paste0("Processed cluster: ", cl, " (",
                                    round(current / total_clusters * 100, 1), "%)"))
        later::later(step, 0)
      }
      step <- function() shiny::withReactiveDomain(session, step_body())

      later::later(step, 0)
    }
  })

  # Part-2: Two-group DEGs
  # "+" button to add more filter rows (hidden when max reached)
  observeEvent(input$IntraClusterDEGsAddFilter, {
    degFilterState$count <- degFilterState$count + 1
  }, ignoreInit = TRUE)

  output$IntraClusterDEGsAddFilter.UI <- renderUI({
    max_filters <- min(length(data$cluster_options) - 1L, 50L)
    if (degFilterState$count < max_filters) {
      div(style = "margin-top: 8px;",
        actionLink("IntraClusterDEGsAddFilter", label = NULL, icon = icon("plus-circle"),
          style = "color: #1D4ED8; font-size: 16px;"),
        tags$span("Add filter condition", style = "color: #5C636A; font-size: 13px; margin-left: 4px;")
      )
    }
  })

  # Pre-create remove button observers for rows 2-10
  lapply(2:50, function(ii) {
    observeEvent(input[[paste0("IntraClusterDEGsRemoveFilter_", ii)]], {
      if (ii <= degFilterState$count) {
        degFilterState$count <- degFilterState$count - 1
      }
    }, ignoreInit = TRUE)
  })

  # Pre-create column-change observers for rows 1-10 (updates value picker choices)
  lapply(1:10, function(ii) {
    observeEvent(input[[paste0("IntraClusterDEGsSubsetCells_", ii)]], {
      col <- input[[paste0("IntraClusterDEGsSubsetCells_", ii)]]
      if (!is.null(col) && col %in% colnames(data$obj@meta.data)) {
        shinyWidgets::updatePickerInput(session,
          inputId = paste0("IntraClusterDEGsSubsetCellsValues_", ii),
          choices = levels(data$obj@meta.data[, col]),
          selected = levels(data$obj@meta.data[, col]))
      }
    }, ignoreInit = FALSE, ignoreNULL = TRUE)
  })

  # renderUI only depends on count - preserve existing selections via isolate()
  output$IntraClusterDEGsFilterRows.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing IntraClusterDEGsFilterRows.UI...")}
    n <- degFilterState$count
    if (!is.numeric(n) || length(n) != 1 || n < 0) n <- 1
    lapply(seq_len(n), function(i) {
      # Preserve current selections when count changes (add/remove rows)
      cur_col <- isolate(input[[paste0("IntraClusterDEGsSubsetCells_", i)]])
      cur_vals <- isolate(input[[paste0("IntraClusterDEGsSubsetCellsValues_", i)]])
      # Determine choices for picker based on current (or default) column
      eff_col <- if (!is.null(cur_col) && cur_col %in% colnames(data$obj@meta.data)) cur_col else data$cluster_options[1]
      picker_choices <- levels(data$obj@meta.data[, eff_col])
      picker_selected <- if (!is.null(cur_vals)) cur_vals else picker_choices

      fluidRow(
        column(5, selectInput(
          paste0("IntraClusterDEGsSubsetCells_", i),
          label = if (i == 1) "Filter Cells By:" else paste0("Filter ", i, " By:"),
          choices = data$cluster_options,
          selected = cur_col
        )),
        column(5, shinyWidgets::pickerInput(
          inputId = paste0("IntraClusterDEGsSubsetCellsValues_", i),
          label = "Keep:",
          choices = picker_choices,
          selected = picker_selected,
          multiple = TRUE,
          options = shinyWidgets::pickerOptions(actionsBox = TRUE, size = 10, selectedTextFormat = "count > 3")
        )),
        column(2, if (i > 1) actionLink(
          paste0("IntraClusterDEGsRemoveFilter_", i),
          label = NULL, icon = icon("times-circle"),
          style = "color: #B42318; font-size: 16px; margin-top: 25px;"
        ))
      )
    })
  })


  # define Cluster Annotation choice
  output$IntraClusterDEGsCustomizedGroups.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing IntraClusterDEGsCustomizedGroups.UI...")}
    n <- degFilterState$count
    if (!is.numeric(n) || length(n) != 1 || n < 0) n <- 1
    filter_cols <- unique(unlist(lapply(seq_len(n), function(i) {
      input[[paste0("IntraClusterDEGsSubsetCells_", i)]]
    })))
    filter_cols <- filter_cols[!is.null(filter_cols)]
    selectInput("IntraClusterDEGsCustomizedGroups","Group Cells By:",
                choices = setdiff(data$cluster_options, filter_cols))
  })

  # define the idents used
  output$IntraClusterDEGsCustomizedGroupsCase.UI <- renderUI({
    req(input$IntraClusterDEGsCustomizedGroups)
    if(verbose){message("SeuratExplorer: preparing IntraClusterDEGsCustomizedGroupsCase.UI...")}
    selectizeInput("IntraClusterDEGsCustomizedGroupsCase","Choose Case groups:",
                choices = levels(factor(data$obj@meta.data[,input$IntraClusterDEGsCustomizedGroups])),
                multiple = TRUE,
                options = list(placeholder = "Select one or more groups"))
  })

  # define the idents used
  output$IntraClusterDEGsCustomizedGroupsControl.UI <- renderUI({
    req(input$IntraClusterDEGsCustomizedGroups)
    req(input$IntraClusterDEGsCustomizedGroupsCase)
    if(verbose){message("SeuratExplorer: preparing IntraClusterDEGsCustomizedGroupsControl.UI...")}
    selectizeInput("IntraClusterDEGsCustomizedGroupsControl","Choose control groups:", multiple = TRUE,
                choices = setdiff(levels(factor(data$obj@meta.data[,input$IntraClusterDEGsCustomizedGroups])),
                                  input$IntraClusterDEGsCustomizedGroupsCase),
                options = list(placeholder = "Select one or more groups"))
  })



  # ---- Test guide and covariate adjustment (Two-group DEGs) ----------------
  # Seurat passes latent.vars only to negbinom, poisson, MAST and LR
  # (Seurat:::PerformDE). MAST is left out here on purpose: its zlm fit costs
  # about 0.25 s per gene in this environment, so a 30,000-gene run would take
  # hours, and every extra covariate refits the model. Saying so is better than
  # offering a control that looks like it works.
  deg_covariate_tests <- c("LR", "negbinom", "poisson")

  output$testuse_summary.UI <- renderUI({
    cat_df <- deg_test_catalog()
    row <- cat_df[cat_df$test == as.character(input$testuse)[1], , drop = FALSE]
    if (nrow(row) == 0) return(NULL)
    div(
      class = "se-tip-box",
      style = "margin: 10px 0 0 0;",
      p(tags$b(row$model), class = "se-note-text", style = "margin: 0 0 6px 0;"),
      tags$ul(
        style = "margin: 0 0 0 18px; padding: 0; font-size: 12.5px; line-height: 1.55; color: #374151;",
        tags$li(tags$b("Use when: "), row$when),
        tags$li(tags$b("Strength: "), row$pros),
        tags$li(tags$b("Limit: "), row$cons),
        tags$li(tags$b("Speed: "), row$speed,
                if (identical(row$covariates, "Yes")) " \u00b7 covariates: yes"
                else if (identical(row$covariates, "No")) " \u00b7 covariates: no"
                else " \u00b7 covariates: not in this app")
      )
    )
  })

  # The comparison table, with the current test highlighted, so switching costs
  # one glance instead of one run per method.
  output$testuse_table.UI <- renderUI({
    cat_df <- deg_test_catalog()
    active <- as.character(input$testuse)[1]
    speed_style <- function(s) switch(
      s,
      fast      = "color: #047857; font-weight: 600;",
      slow      = "color: #B45309; font-weight: 600;",
      "very slow" = "color: #B42318; font-weight: 600;",
      "")
    head <- tags$tr(
      lapply(c("Test", "Model", "Use when", "Strength", "Limit", "Covariates", "Speed"), tags$th)
    )
    body <- lapply(seq_len(nrow(cat_df)), function(i) {
      r <- cat_df[i, ]
      tags$tr(
        style = if (identical(r$test, active)) "background: #FEF3C7;" else NULL,
        tags$td(tags$b(r$test)),
        tags$td(r$model), tags$td(r$when), tags$td(r$pros), tags$td(r$cons),
        tags$td(r$covariates),
        tags$td(style = speed_style(r$speed), r$speed)
      )
    })
    div(
      style = "overflow-x: auto;",
      tags$table(
        class = "table table-sm",
        style = "font-size: 12px; margin-bottom: 8px;",
        tags$thead(head),
        tags$tbody(body)
      ),
      p(class = "se-note-text", style = "margin: 0;",
        paste0("Covariates are fitted by LR, negbinom and poisson only. MAST can take ",
               "them in Seurat, but at about 0.25 s per gene a 30,000-gene run needs ",
               "hours, so this app does not offer that combination; wilcox, t and ",
               "wilcox_limma do not model covariates at all, and DESeq2 here is fixed ",
               "to ~group."),
        tags$br(),
        paste0("Covariate adjustment changes the p-values only: avg_log2FC stays the ",
               "marginal difference between the two groups. To adjust for sample-level ",
               "effects, use Sample-level (pseudobulk) instead."))
    )
  })

  # Only shown for the tests that can use them, so the control cannot promise
  # something the selected test silently ignores.
  output$IntraClusterDEGsCovariates.UI <- renderUI({
    req(data$obj)
    test <- as.character(input$testuse)[1]
    if (!test %in% deg_covariate_tests) {
      why <- if (identical(test, "MAST")) {
        paste0("MAST with covariates is not supported in this app: Seurat can pass them to ",
               "MAST::zlm, but every gene refit costs about 0.25 s, so a 30,000-gene run ",
               "would need hours. Use LR, negbinom or poisson when you need adjustment.")
      } else {
        paste0("Seurat does not fit covariates for ", test,
               " (its design is fixed to the two groups), so the option is disabled. ",
               "Switch to LR, negbinom or poisson to adjust for covariates.")
      }
      return(div(class = "se-tip-box",
                 p(icon("circle-info"), " ", why, class = "se-note-text",
                   style = "margin: 0;")))
    }
    meta <- data$obj@meta.data
    grp <- isolate(input$IntraClusterDEGsCustomizedGroups)
    usable <- vapply(meta, function(x) {
      v <- x[!is.na(x)]
      if (length(v) == 0) return(FALSE)
      if (is.numeric(x) || is.logical(x)) {
        # A continuous covariate legitimately has one value per cell.
        return(length(unique(v)) >= 2)
      }
      if (!(is.character(x) || is.factor(x))) return(FALSE)
      k <- length(unique(as.character(v)))
      # A column with one distinct label per cell is an id, not a covariate.
      k >= 2 && k <= 50 && k < length(v)
    }, logical(1))
    cols <- setdiff(names(meta)[usable], grp)
    current <- isolate(input$IntraClusterDEGsCovariates)
    current <- if (is.null(current)) character(0) else intersect(as.character(current), cols)
    tagList(
      pickerInput("IntraClusterDEGsCovariates", "Adjust for covariates (optional):",
                  choices = cols, selected = current, multiple = TRUE,
                  options = list(`actions-box` = TRUE, `live-search` = TRUE,
                                 `selected-text-format` = "count > 2",
                                 `none-selected-text` = "None",
                                 `count-selected-text` = "{0} selected")),
      p("Fitted as extra terms in the model; only LR, negbinom and poisson support this.",
        class = "se-note-text", style = "margin: -8px 0 0 0;")
    )
  })

  # Shown above the Two-group results table, because the columns cannot say it.
  output$TwoGroupCovariateNote.UI <- renderUI({
    covs <- DEGsTwo$covariates
    if (length(covs) == 0) return(NULL)
    div(class = "se-tip-box",
        p(icon("circle-info"), " Adjusted for: ", tags$b(paste(covs, collapse = ", ")),
          paste0(". p-values come from the adjusted model; avg_log2FC is still the ",
                 "marginal difference between the two groups."),
          class = "se-note-text", style = "margin: 0;"))
  })

  # compare two groups, support subset clusters before comparison
  observeEvent(input$IntraClusterDEGssAnalysis, {
    if(verbose){message("SeuratExplorer: calculate DEGs...")}
    # Check filter readiness
    n <- degFilterState$count
    if (!is.numeric(n) || length(n) != 1 || n < 0) n <- 1
    filter_ready <- TRUE
    for (i in seq_len(n)) {
      if (is.null(input[[paste0("IntraClusterDEGsSubsetCellsValues_", i)]])) {
        filter_ready <- FALSE; break
      }
    }
    if (any(is.null(input$IntraClusterDEGsCustomizedGroupsCase),
            is.null(input$IntraClusterDEGsCustomizedGroupsControl),
            !filter_ready)) {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Missing groups"),
        tags$div(
          tags$p("Choose the case group, the control group, and the cells to compare."),
          tags$small(style = "color: #5C636A;", "Every field on this tab is required before the comparison can run.")
        ),
        easyClose = TRUE,
        footer = modalButton("OK"),
        size = "m"
      ))
    }else{
      # Covariates are only fitted by the tests Seurat passes latent.vars to.
      deg_covs <- as.character(input$IntraClusterDEGsCovariates)
      deg_covs <- deg_covs[!is.na(deg_covs) & nzchar(deg_covs)]
      if (length(deg_covs) > 0 && !input$testuse %in% deg_covariate_tests) {
        showModal(modalDialog(
          title = tagList(icon("exclamation-triangle"), "Covariates not supported by this test"),
          tags$div(
            tags$p(paste0("Seurat does not fit covariates for ", input$testuse,
                          ", so they would be silently ignored.")),
            tags$small(style = "color: #5C636A;",
                       "Switch Test use to LR, negbinom or poisson, or clear the covariates.")
          ),
          easyClose = TRUE, footer = modalButton("OK"), size = "m"
        ))
        return()
      }
      deg_cov_check <- deg_covariate_check(data$obj@meta.data, deg_covs,
                                           input$IntraClusterDEGsCustomizedGroups)
      if (!isTRUE(deg_cov_check$ok)) {
        showModal(modalDialog(
          title = tagList(icon("exclamation-triangle"), "Covariates cannot be used"),
          tags$div(
            tags$p("The model cannot be fitted with these covariates:"),
            tags$ul(lapply(deg_cov_check$blockers, tags$li)),
            tags$small(style = "color: #5C636A;",
                       "Fix the covariates, or clear them to compare the two groups directly.")
          ),
          easyClose = TRUE, footer = modalButton("OK"), size = "m"
        ))
        return()
      }
      wait_modal("Calculating DEGs",
                 detail = "Please wait, this comparison usually takes a few minutes.",
                 extra = presto_missing_ui(),
                 note = "This comparison cannot be cancelled once it has started.")
      cds <- data$obj
      # Apply all filter conditions as intersection
      for (i in seq_len(n)) {
        col <- input[[paste0("IntraClusterDEGsSubsetCells_", i)]]
        vals <- input[[paste0("IntraClusterDEGsSubsetCellsValues_", i)]]
        if (!is.null(col) && !is.null(vals) && col %in% colnames(cds@meta.data)) {
          keep_cells <- colnames(cds)[cds@meta.data[, col] %in% vals]
          cds <- subset_Seurat(cds, cells = keep_cells)
        }
      }
      if (is.null(input$DEGsAssay)){
        if (DefaultAssay(cds) == 'SCT') {
          cds <- check_SCT_assay(cds)
        }
      } else if(input$DEGsAssay == "SCT") {
        cds <- check_SCT_assay(cds)
      }
      # Filtering can empty a covariate level or break the model, so the check is
      # repeated on the cells that are actually compared.
      if (length(deg_covs) > 0) {
        deg_cov_check <- deg_covariate_check(cds@meta.data, deg_covs,
                                             input$IntraClusterDEGsCustomizedGroups)
        if (!isTRUE(deg_cov_check$ok)) {
          removeModal()
          showModal(modalDialog(
            title = tagList(icon("exclamation-triangle"), "Covariates cannot be used"),
            tags$div(
              tags$p("After filtering the cells, these covariates no longer fit:"),
              tags$ul(lapply(deg_cov_check$blockers, tags$li)),
              tags$small(style = "color: #5C636A;",
                         "Relax the cell filters, or clear the covariates.")
            ),
            easyClose = TRUE, footer = modalButton("OK"), size = "m"
          ))
          return()
        }
      }
      result <- tryCatch({
        withCallingHandlers(
          Seurat::FindMarkers(cds,
                             ident.1 = input$IntraClusterDEGsCustomizedGroupsCase,
                             ident.2 = input$IntraClusterDEGsCustomizedGroupsControl,
                             assay = input$DEGsAssay,
                             group.by = input$IntraClusterDEGsCustomizedGroups,
                             test.use = input$testuse,
                             latent.vars = if (length(deg_covs) > 0) deg_covs else NULL,
                             logfc.threshold = input$logfcthreshold,
                             min.pct = input$minpct,
                             min.diff.pct = if (input$mindiffpct == 0) -Inf else input$mindiffpct),
          message = function(m) {
            # Already shown statically by presto_missing_ui().
            if (grepl("presto", m$message, ignore.case = TRUE) ||
                grepl("faster implementation of the Wilcoxon", m$message, ignore.case = TRUE)) {
              invokeRestart("muffleMessage")
            }
          })
      },
      error = function(e) {
        return(e)
      })
      removeModal()
      if (inherits(result, "error")) {
        showModal(modalDialog(
          title = tagList(icon("exclamation-triangle"), "Error"),
          tags$div(
            tags$p("DEG calculation failed:"),
            tags$pre(style = "color: #B42318; white-space: pre-wrap;", result$message)
          ),
          easyClose = TRUE,
          footer = modalButton("OK"),
          size = "l"
        ))
      } else {
        DEGsTwo$warnings <- character(0)
        DEGsTwo$degs <- result
        DEGsTwo$degs_ready <- TRUE
        DEGsTwo$run_info <- run_info_line(
          paste(nrow(result), "genes"),
          paste("case:", paste(input$IntraClusterDEGsCustomizedGroupsCase, collapse = "/")),
          paste("control:", paste(input$IntraClusterDEGsCustomizedGroupsControl, collapse = "/")),
          paste("group by:", input$IntraClusterDEGsCustomizedGroups),
          paste("test:", input$testuse),
          if (length(deg_covs) > 0) paste("adjusted for:", paste(deg_covs, collapse = ", ")),
          paste("assay:", assay_label(input$DEGsAssay, cds)),
          obj = cds)
        DEGsTwo$covariates <- deg_covs
        updateTabsetPanel(session, "DegsResultTabs", selected = "degs_twogroup")
        showNotification(  ui = tagList(
          icon("check-circle", style = "color: #047857; margin-right: 5px;"),
          "Two-group DEGs ready."
        ), type = "message", duration = 5)
      }
    }
  })

  # part-4: reset parameters
  observeEvent(input$SetDefault, {
    if(verbose){message("SeuratExplorer: reset DEGs parameters...")}
    updateSelectInput(session = session, inputId = "DEGsAssay", selected = data$assay_default)
    updateSelectInput(session = session, inputId = "testuse", selected = "wilcox")
    updateSliderInput(session, "logfcthreshold", value = 0.1 )
    updateSliderInput(session, "minpct", value = 0.01 )
    updateSliderInput(session, "mindiffpct", value = 0 )
  })

  ################################ Sample-level (pseudobulk) DE
  # Cells are summed per biological sample before any test, so the sample - not
  # the cell - is the unit of analysis. The design is described to the user
  # (PbPlan.UI) before anything runs, and each comparison is computed in its own
  # later() step so the UI stays responsive and the run can be cancelled.

  # Metadata columns usable as a sample / condition / cell-group column:
  # character or factor, 2-100 levels, and not a per-cell identifier.
  pb_meta_cols <- reactive({
    req(data$obj)
    meta <- data$obj@meta.data
    keep <- vapply(meta, function(x) {
      v <- x[!is.na(x)]
      if (length(v) == 0) return(FALSE)
      if (!(is.character(x) || is.factor(x) || is.logical(x))) return(FALSE)
      n <- length(unique(as.character(v)))
      n >= 2 && n <= 100 && n < length(v)
    }, logical(1))
    names(meta)[keep]
  })

  output$PbSampleCol.UI <- renderUI({
    cols <- pb_meta_cols()
    if (length(cols) == 0) {
      return(p("No character or factor metadata column can act as a sample column. Add a sample column to the object first.",
               style = "color: #92400E; font-size: 12px; margin: 0;"))
    }
    current <- isolate(input$PbSampleCol)
    selected <- if (!is.null(current) && current %in% cols) current else cols[1]
    selectInput("PbSampleCol", "Biological sample column:", choices = cols,
                selected = selected)
  })

  output$PbGroupCol.UI <- renderUI({
    cols <- setdiff(pb_meta_cols(), isolate(input$PbSampleCol))
    if (length(cols) == 0) return(NULL)
    current <- isolate(input$PbGroupCol)
    selected <- if (!is.null(current) && current %in% cols) current else cols[1]
    selectInput("PbGroupCol", "Condition column:", choices = cols,
                selected = selected)
  })

  output$PbClusterCol.UI <- renderUI({
    pool <- setdiff(pb_meta_cols(), c(isolate(input$PbSampleCol), isolate(input$PbGroupCol)))
    # selectize drops options whose value is empty, so "None" needs an explicit
    # sentinel that the server maps back to "no cell-group column".
    choices <- c(stats::setNames("__none__", "None (all cells together)"),
                 stats::setNames(pool, pool))
    current <- isolate(input$PbClusterCol)
    selected <- if (!is.null(current) && current %in% c("__none__", pool)) current else "__none__"
    selectInput("PbClusterCol", "Cell group column (optional):", choices = choices,
                selected = selected)
  })

  # Which cell group the sample-level test covers. The selector is rendered
  # only when a cell group column is chosen (the parameter means nothing
  # without one), and it is rebuilt - back to "All cell groups" - whenever
  # that column changes, because the levels then describe different groups.
  output$PbFor.UI <- renderUI({
    col <- pb_cluster_col(input$PbClusterCol)
    if (is.null(col)) return(NULL)
    req(data$obj)
    if (!col %in% names(data$obj@meta.data)) return(NULL)
    vals <- data$obj@meta.data[[col]]
    lv <- if (is.factor(vals)) {
      levels(droplevels(vals))
    } else {
      sort(unique(as.character(vals[!is.na(vals)])))
    }
    lv <- lv[nzchar(lv)]
    # One level would make "all cell groups" and that level the same test.
    if (length(lv) < 2) return(NULL)
    choices <- c(stats::setNames("__all__", "All cell groups"),
                 stats::setNames(lv, lv))
    selectInput("PbFor", "For:", choices = choices, selected = "__all__")
  })

  output$PbReference.UI <- renderUI({
    req(input$PbGroupCol, data$obj)
    if (!input$PbGroupCol %in% names(data$obj@meta.data)) return(NULL)
    gp <- data$obj@meta.data[[input$PbGroupCol]]
    lv <- if (is.factor(gp)) levels(droplevels(gp)) else sort(unique(as.character(gp[!is.na(gp)])))
    if (length(lv) < 2) return(NULL)
    current <- isolate(input$PbReference)
    selected <- if (!is.null(current) && current %in% c(lv, "__all__")) current else lv[1]
    selectInput("PbReference", "Compare against:",
                choices = c(stats::setNames(lv, paste0("reference: ", lv)),
                            stats::setNames("__all__", "all pairwise")),
                selected = selected)
  })

  # Everything the run needs, resolved once so the status card and the run
  # itself can never disagree about the settings.
  pb_effective <- reactive({
    req(data$obj, input$PbSampleCol, input$PbGroupCol)
    # The assay is chosen once, on the Custom Parameters tab, and shared by all
    # three DEG analyses (the panel echoes it back).
    assay <- tryCatch(as.character(input$DEGsAssay)[1], error = function(e) NA_character_)
    if (is.na(assay) || !nzchar(assay)) {
      assay <- tryCatch(SeuratObject::DefaultAssay(data$obj), error = function(e) NULL)
    }
    test <- input$PbTest
    if (is.null(test) || !nzchar(test)) test <- "DESeq2"
    as_int <- function(x, default) {
      x <- suppressWarnings(as.integer(x))
      if (length(x) != 1 || is.na(x)) default else x
    }
    num <- function(x, default) {
      if (is.null(x) || length(x) != 1 || !is.finite(x)) default else as.numeric(x)
    }
    covariate <- pb_cluster_col(input$PbCovariate)
    if (!is.null(covariate)) test <- "DESeq2"   # a covariate needs the GLM path
    list(assay = assay, test = test,
         covariate = covariate,
         has_counts = assay_has_counts(data$obj, assay),
         min_cells = as_int(input$PbMinCells, 10L),
         # Thresholds are shared with the cell-level analyses and set on the
         # Custom Parameters tab, so every table on this page uses one cut-off.
         logfc = num(input$logfcthreshold, 0.1),
         min_pct = num(input$minpct, 0.01),
         min_diff_pct = num(input$mindiffpct, 0))
  })

  # "__none__" is the selectInput sentinel used by the optional selectors.
  pb_cluster_col <- function(x) {
    if (is.null(x) || length(x) == 0) return(NULL)
    if (!is.atomic(x) && !is.factor(x)) return(NULL)   # a list is never a column choice
    x <- tryCatch(as.character(x)[1], error = function(e) NA_character_)
    if (is.na(x) || !nzchar(x) || identical(x, "__none__")) NULL else x
  }

  # "__all__" is the "no restriction" sentinel of the For: selectors.
  pb_for_value <- function(x) {
    if (is.null(x) || length(x) == 0) return(NULL)
    if (!is.atomic(x) && !is.factor(x)) return(NULL)
    x <- tryCatch(as.character(x)[1], error = function(e) NA_character_)
    if (is.na(x) || !nzchar(x) || identical(x, "__all__")) NULL else x
  }

  # Optional covariate: only sample-level variables make sense here.
  output$PbCovariate.UI <- renderUI({
    pool <- setdiff(pb_meta_cols(), c(isolate(input$PbSampleCol), isolate(input$PbGroupCol),
                                      isolate(input$PbClusterCol)))
    choices <- c(stats::setNames("__none__", "None"),
                 stats::setNames(pool, paste0("covariate: ", pool)))
    current <- isolate(input$PbCovariate)
    selected <- if (!is.null(current) && current %in% c("__none__", pool)) current else "__none__"
    selectInput("PbCovariate", "Covariate (optional):", choices = choices,
                selected = selected)
  })

  # Test selector for the sample-level tab. With a covariate the design is
  # ~ covariate + condition, which only DESeq2 fits here (pseudobulk_test_covariate
  # drives DESeq2 directly), so wilcox and t stay visible but disabled, with the
  # reason underneath. pb_effective() still forces DESeq2 server-side, so a stale
  # value can never reach the model.
  output$PbTest.UI <- renderUI({
    cov <- pb_cluster_col(input$PbCovariate)
    has_cov <- !is.null(cov)
    current <- isolate(input$PbTest)
    selected <- if (has_cov) {
      "DESeq2"
    } else if (is.null(current) || !current %in% c("DESeq2", "wilcox", "t")) {
      "DESeq2"
    } else {
      current
    }
    off <- if (has_cov) "color:#9CA3AF;" else ""
    tagList(
      pickerInput(
        "PbTest", "Test (sample level):",
        choices = c("DESeq2 (needs counts)" = "DESeq2", "wilcox" = "wilcox", "t" = "t"),
        selected = selected, width = "100%",
        choicesOpt = list(disabled = c(FALSE, has_cov, has_cov),
                          style = c("", off, off))
      ),
      if (has_cov) {
        p(paste0("A covariate needs a GLM design (~ ", cov,
                 " + condition), which only DESeq2 fits here; wilcox and t are ",
                 "disabled until the covariate is cleared."),
          class = "se-note-text", style = "margin: -12px 0 0 0;")
      }
    )
  })

  # Comparison filter above the sample-level table.
  output$PbComparison.UI <- renderUI({
    df <- PbRes$degs
    if (is.null(df) || !"comparison" %in% names(df)) return(NULL)
    comps <- unique(as.character(df$comparison))
    if (length(comps) < 2) return(NULL)
    current <- isolate(input$PbComparisonFilter)
    # Only reuse a stored comparison when the new result still contains it:
    # labels change as soon as a cell-group column is used.
    selected <- if (!is.null(current) && length(current) == 1 &&
                    as.character(current) %in% c("__all__", comps)) as.character(current) else "__all__"
    selectInput("PbComparisonFilter", "Show comparison:",
                choices = c("All comparisons" = "__all__", stats::setNames(comps, comps)),
                selected = selected,
                width = "360px")
  })

  pb_design <- reactive({
    eff <- pb_effective()
    cluster_col  <- pb_cluster_col(input$PbClusterCol)
    cluster_only <- if (is.null(cluster_col)) NULL else pb_for_value(input$PbFor)
    p <- pseudobulk_plan(meta = data$obj@meta.data,
                         sample_col = input$PbSampleCol,
                         group_col = input$PbGroupCol,
                         cluster_col = cluster_col,
                         cluster_only = cluster_only,
                         min_cells = eff$min_cells, test = eff$test,
                         has_counts = eff$has_counts, reference = input$PbReference)
    if (!is.null(cluster_only)) {
      p$notes <- c(paste0("Cell group filter: only '", cluster_only,
                          "' is profiled and tested; all other groups are excluded."),
                   p$notes)
    }
    if (!is.null(eff$covariate)) {
      chk <- pseudobulk_covariate_check(data$obj@meta.data, input$PbSampleCol, eff$covariate)
      if (!isTRUE(chk$ok)) {
        p$blockers <- c(p$blockers, chk$msg)
        p$ok <- FALSE
      } else {
        # Name the condition column the user actually chose: "~ organ +
        # Genotype" can be checked against the two dropdowns, "~ organ +
        # condition" cannot.
        cond_lb <- as.character(input$PbGroupCol)[1]
        if (is.na(cond_lb) || !nzchar(cond_lb)) cond_lb <- "condition"
        p$notes <- c(paste0("Covariate in the model: ~ ", eff$covariate, " + ", cond_lb, "."), p$notes)
      }
    }
    p
  })

  # Describe the design before anything runs.
  output$PbPlan.UI <- renderUI({
    d <- pb_design()
    box <- function(bg, border, colour, title, lines) {
      div(style = paste0("background: ", bg, "; border: 1px solid ", border,
                         "; border-radius: 6px; padding: 10px 12px; margin-top: 12px;"),
        p(strong(title), style = paste0("margin: 0 0 6px 0; font-size: 12px; color: ", colour, ";")),
        tags$ul(style = paste0("margin: 0; padding-left: 18px; font-size: 12px; color: ", colour, ";"),
                lapply(lines, function(x) tags$li(x))))
    }
    if (!isTRUE(d$ok)) {
      return(box("#FEF2F2", "#FCA5A5", "#991B1B", "This design cannot be tested yet",
                 d$blockers))
    }
    spg <- paste(paste0(d$samples_per_group$group, " = ", d$samples_per_group$n_samples,
                        " samples"), collapse = ", ")
    out <- list(box("#ECFDF5", "#A7F3D0", "#065F46", "Ready to run",
                    c(paste0("Profiles (sample x condition",
                             if (!is.null(pb_cluster_col(input$PbClusterCol))) " x cell group" else "",
                             "): ", nrow(d$profiles), " of ",
                             nrow(d$profiles) + if (is.null(d$dropped)) 0L else nrow(d$dropped),
                             " meet the minimum cell count"),
                      paste0("Samples per group: ", spg),
                      paste0("Comparisons: ", nrow(d$comparisons)))))
    if (length(d$notes) > 0) {
      out <- c(out, list(box("#FFFBEB", "#FCD34D", "#92400E", "Notes", d$notes)))
    }
    tagList(out)
  })

  observeEvent(input$PbRun, {
    d <- pb_design()
    if (!isTRUE(d$ok)) {
      show_error("Cannot run sample-level DE",
                 if (length(d$blockers) > 0) d$blockers[1] else "The design is not usable yet.",
                 subtitle = if (length(d$blockers) > 1) paste(d$blockers[-1], collapse = " ") else NULL)
      return()
    }

    # Everything below crosses into later() callbacks, which are NOT reactive
    # contexts: capture the object, labels and parameters here.
    eff         <- pb_effective()
    obj         <- data$obj
    ds          <- dataset_label(obj)
    asy         <- eff$assay
    asy_lb      <- assay_label(asy, obj)
    test        <- eff$test
    logfc       <- eff$logfc
    minpct      <- eff$min_pct
    mindiff     <- eff$min_diff_pct
    covariate   <- eff$covariate
    sample_col  <- input$PbSampleCol
    group_col   <- input$PbGroupCol
    # Readable name of the condition column for the run info and the reports;
    # "~ organ + Genotype" can be checked against the dropdowns.
    group_lb    <- as.character(input$PbGroupCol)[1]
    if (is.na(group_lb) || !nzchar(group_lb)) group_lb <- "condition"
    cluster_col <- pb_cluster_col(input$PbClusterCol)
    cluster_only <- if (is.null(cluster_col)) NULL else pb_for_value(input$PbFor)
    comps       <- d$comparisons
    n_cmp       <- nrow(comps)
    n_profiles  <- nrow(d$profiles)
    spg_txt     <- paste(paste0(d$samples_per_group$group, "=", d$samples_per_group$n_samples),
                         collapse = ", ")
    design_notes <- d$notes

    long_task_state$cancelled <- FALSE
    my_seq <- long_task_state$seq + 1L
    long_task_state$seq <- my_seq

    wait_modal("Sample-level differential expression",
               detail = paste0("Summing counts into ", n_profiles,
                               " sample-level profiles, then testing ", n_cmp, " comparison(s)."),
               note = "Cancel stops the run after the current comparison.",
               progress_id = "pb_progress", cancel_id = "PbCancel", total = n_cmp)

    pb_obj  <- NULL
    results <- vector("list", n_cmp)
    errors  <- character(0)
    ci      <- 0L

    finish_pb <- function() {
      removeModal()
      keep <- !vapply(results, is.null, logical(1))
      res <- if (any(keep)) do.call(rbind, results[keep]) else NULL
      if (is.null(res) || nrow(res) == 0) {
        show_error("No sample-level results",
                   "No comparison returned a gene with the current thresholds.",
                   subtitle = if (length(errors) > 0) paste(errors, collapse = " ") else
                     "Lower the logFC / min.pct thresholds, or check the assay.",
                   size = "l")
        return(invisible(NULL))
      }
      rownames(res) <- NULL
      front <- intersect(c("cluster", "comparison", "n_sample_case", "n_sample_control"),
                         names(res))
      res <- res[, c(front, setdiff(names(res), front)), drop = FALSE]
      # Each analysis has its own result card and its own store.
      PbRes$degs      <- res
      PbRes$degs_ready <- TRUE
      PbRes$warnings  <- c(errors, design_notes)
      PbRes$run_info  <- run_info_line(
        paste(nrow(res), "genes"),
        paste0("samples: ", spg_txt),
        paste0("profiles: ", n_profiles),
        paste("test:", test),
        paste("logFC >=", logfc),
        paste("min.pct:", minpct),
        paste("assay:", asy_lb),
        if (!is.null(cluster_only)) paste0("cell group: ", cluster_only),
        if (!is.null(covariate)) paste0("design: ~ ", covariate, " + ", group_lb),
        dataset = ds)
      # Start the new table from every comparison; a label from the previous run
      # is meaningless once the design changed.
      updateSelectInput(session, "PbComparisonFilter", selected = "__all__")
      updateTabsetPanel(session, "DegsResultTabs", selected = "pb")
      showNotification(ui = tagList(icon("check-circle", style = "color: #047857; margin-right: 5px;"),
                                    "Sample-level DE ready."),
                       type = "message", duration = 5)
      invisible(NULL)
    }

    step_body <- function() {
      if (!identical(long_task_state$seq, my_seq)) return(invisible(NULL))
      if (long_task_state$cancelled) {
        removeModal()
        showNotification(ui = tagList(icon("ban", style = "margin-right: 5px;"),
                                      "Sample-level DE cancelled."),
                         type = "warning", duration = 5)
        return(invisible(NULL))
      }
      if (is.null(pb_obj)) {
        built <- tryCatch(pseudobulk_build(obj, asy, sample_col, group_col, cluster_col,
                                           covariate_col = covariate,
                                           cluster_only = cluster_only,
                                           min_cells = eff$min_cells),
                          error = function(e) e)
        if (inherits(built, "error")) {
          removeModal()
          show_error("Pseudobulk construction failed", conditionMessage(built),
                     subtitle = paste0("Check that assay '", asy_lb,
                                       "' still carries the requested layer and that the ",
                                       "sample / condition columns still exist."))
          return(invisible(NULL))
        }
        pb_obj <<- built
        shinyjs::html(id = "pb_progress_text",
                      html = paste0("Profiles built: ", ncol(pb_obj)))
        later::later(step, 0)
        return(invisible(NULL))
      }

      ci <<- ci + 1L
      if (ci > n_cmp) {
        finish_pb()
        return(invisible(NULL))
      }
      row <- comps[ci, , drop = FALSE]
      cmp_cluster <- if (is.null(cluster_col)) NULL else row$cluster
      out <- tryCatch(
        if (is.null(covariate)) {
          pseudobulk_test(pb_obj, row$case, row$control, cluster = cmp_cluster,
                          test = test, logfc = logfc, min_pct = minpct,
                          min_diff_pct = mindiff)
        } else {
          pseudobulk_test_covariate(pb_obj, row$case, row$control, cluster = cmp_cluster,
                                    covariate = covariate, logfc = logfc,
                                    min_pct = minpct, min_diff_pct = mindiff,
                                    condition_label = group_lb)
        },
        error = function(e) e)
      if (inherits(out, "error")) {
        errors <<- c(errors, paste0(row$label, ": ", conditionMessage(out)))
      } else {
        note <- attr(out, "df_note")
        if (!is.null(note)) errors <<- c(errors, paste0(row$label, ": ", note))
        # "All cells" rather than NA: the column then reads as a deliberate
        # choice instead of a missing value, and the CSV keeps the same schema.
        out$cluster <- if (is.null(cluster_col)) "All cells" else row$cluster
        out$comparison <- row$label
        out$n_sample_case <- row$n_sample_case
        out$n_sample_control <- row$n_sample_control
        results[[ci]] <<- out
      }
      updateProgressBar(session, id = "pb_progress", value = ci, total = n_cmp)
      shinyjs::html(id = "pb_progress_text",
                    html = paste0("Comparison ", ci, " / ", n_cmp, ": ", row$label))
      later::later(step, 0)
    }
    step <- function() shiny::withReactiveDomain(session, step_body())
    later::later(step, 0)
  })

  # Notes from the last sample-level run (dropped profiles, skipped comparisons,
  # per-comparison errors). Rendered inside the shared Analysis Results card and
  # cleared by the cell-level analyses, so it never describes the wrong table.
  output$degs_pb_warnings <- renderUI({
    msgs <- DEGs$warnings
    if (is.null(msgs) || length(msgs) == 0) return(NULL)
    div(style = "background: #FFFBEB; border: 1px solid #FCD34D; border-radius: 6px; padding: 8px 12px; margin-bottom: 8px;",
      p(strong("Notes"), style = "margin: 0 0 4px 0; font-size: 12px; color: #92400E;"),
      tags$ul(style = "margin: 0; padding-left: 18px; font-size: 12px; color: #92400E;",
              lapply(msgs, function(x) tags$li(x))))
  })

  # The sample-level test reuses the thresholds from the Custom Parameters tab;
  output$PbSharedParams.UI <- renderUI({
    p <- deg_shared_params()
    # The sample-level test has its own selector, and a covariate forces the GLM.
    test <- input$PbTest
    if (is.null(test) || !length(test) || !nzchar(test)) test <- "DESeq2"
    if (!is.null(pb_cluster_col(input$PbCovariate))) test <- "DESeq2"
    deg_params_line(p$assay, test, p$logfc, p$min_pct, p$min_diff_pct)
  })
  # part-5: output results
  # Provenance block above the result table: timestamp + dataset on the first
  # line, analysis + main parameters indented on the second.
  # ---- one result card per analysis -----------------------------------------
  # Cluster markers, two-group DEGs and sample-level DE each keep their own store,
  # column dictionary and card, so a run can never overwrite a table that has
  # different columns or a different meaning for pct.1 / pct.2.
  ##################################################################
  # Part-1b: Conserved markers (one test per condition, M2)
  ##################################################################
  # Seurat::FindConservedMarkers() tests the cluster against the rest of each
  # condition separately and keeps the genes that pass in every condition. The
  # panel only chooses the design (cluster column, condition column, clusters);
  # assay, test and thresholds come from the Custom Parameters tab, like the
  # other DEG panels.
  Conserved <- reactiveValues(degs = NULL, groups = character(0),
                              run_info = NULL, warnings = character(0))

  # Assay, test and thresholds are shared by every DEG panel and all come from
  # the Custom Parameters tab; each panel only adds its own design choices.
  deg_shared_params <- function() {
    assay <- tryCatch(as.character(input$DEGsAssay)[1], error = function(e) NA_character_)
    if (length(assay) != 1 || is.na(assay) || !nzchar(assay)) {
      assay <- tryCatch(DefaultAssay(data$obj), error = function(e) "RNA")
    }
    num <- function(x, d) {
      x <- suppressWarnings(as.numeric(x))
      if (length(x) != 1 || !is.finite(x)) d else x
    }
    test <- input$testuse
    if (is.null(test) || !length(test) || !nzchar(test)) test <- "wilcox"
    list(assay = assay, test = as.character(test),
         logfc = num(input$logfcthreshold, 0.1),
         min_pct = num(input$minpct, 0.01),
         min_diff_pct = num(input$mindiffpct, 0))
  }

  conserved_params <- function() deg_shared_params()

  # Parameter echo above the run buttons of the other two panels: same helper,
  # so wording, markup and position stay identical to Conserved Markers.
  output$ClusterMarkersParams.UI <- renderUI({
    p <- deg_shared_params()
    deg_params_line(p$assay, p$test, p$logfc, p$min_pct, p$min_diff_pct)
  })

  output$TwoGroupParams.UI <- renderUI({
    p <- deg_shared_params()
    deg_params_line(p$assay, p$test, p$logfc, p$min_pct, p$min_diff_pct)
  })

  # Condition column: character/factor metadata with 2-12 levels, never the
  # cluster column itself.
  output$ConservedGroupVar.UI <- renderUI({
    req(data$obj, input$ConservedClusterResolution)
    meta <- data$obj@meta.data
    ok <- vapply(meta, function(x) {
      if (!(is.character(x) || is.factor(x))) return(FALSE)
      n <- length(unique(as.character(x[!is.na(x)])))
      n >= 2 && n <= 12
    }, logical(1))
    cols <- setdiff(names(meta)[ok], input$ConservedClusterResolution)
    if (length(cols) == 0) {
      return(tags$p(style = "color: #B91C1C; margin: 8px 0;",
                    "No condition column with 2-12 levels is available in this object."))
    }
    current <- isolate(input$ConservedGroupVar)
    selected <- if (!is.null(current) && length(current) == 1 && current %in% cols) current else cols[1]
    selectInput("ConservedGroupVar", "Group by (condition):", choices = cols, selected = selected)
  })

  # Clusters to test: every level of the chosen resolution, selected by default.
  output$ConservedIdents.UI <- renderUI({
    req(data$obj, input$ConservedClusterResolution)
    col <- input$ConservedClusterResolution
    if (!col %in% colnames(data$obj@meta.data)) return(NULL)
    vals <- data$obj@meta.data[[col]]
    lv <- if (is.factor(vals)) {
      levels(droplevels(vals))
    } else {
      sort(unique(as.character(vals[!is.na(vals)])))
    }
    lv <- lv[nzchar(lv)]
    if (length(lv) == 0) return(NULL)
    shinyWidgets::pickerInput("ConservedIdents", "Clusters:",
                              choices = lv, selected = lv, multiple = TRUE,
                              options = shinyWidgets::pickerOptions(
                                actionsBox = TRUE, size = 10,
                                selectedTextFormat = "count > 3"))
  })

  # The summary view only exists once the conditions outnumber what a reader can
  # still compare side by side; in that case it is on by default.
  output$ConservedSummaryOnly.UI <- renderUI({
    req(data$obj, input$ConservedGroupVar)
    vals <- data$obj@meta.data[[input$ConservedGroupVar]]
    n <- length(unique(as.character(vals[!is.na(vals)])))
    if (n <= 4) return(NULL)
    # width = 100% keeps the sentence on one line: Shiny gives a checkbox a
    # 300 px container by default, which wrapped this label after "one".
    checkboxInput("ConservedSummaryOnly",
                  paste0("Summary only (", n, " conditions: one condition's statistics per gene)"),
                  value = TRUE,
                  width = "100%")
  })

  output$ConservedSharedParams.UI <- renderUI({
    p <- conserved_params()
    deg_params_line(p$assay, p$test, p$logfc, p$min_pct, p$min_diff_pct)
  })

  # Two things this panel cannot show in the parameter line: the test runs once
  # per condition (so its cost multiplies with the condition count), and the
  # covariate adjustment chosen on the Two-group tab does not apply here -
  # FindConservedMarkers() has no latent.vars in its signature.
  output$ConservedCost.UI <- renderUI({
    req(data$obj, input$ConservedGroupVar)
    p <- conserved_params()
    cond_vals <- tryCatch(as.character(data$obj@meta.data[[input$ConservedGroupVar]]),
                          error = function(e) NULL)
    n_cond <- if (is.null(cond_vals)) NA_integer_ else
      length(unique(cond_vals[!is.na(cond_vals) & nzchar(cond_vals)]))
    n_feat <- tryCatch(length(rownames(data$obj[[p$assay]])), error = function(e) NA_integer_)
    cat_df <- deg_test_catalog()
    ms <- cat_df$ms_per_gene[match(p$test, cat_df$test)]
    secs <- if (length(ms) == 1 && is.finite(ms) && is.finite(n_feat) && is.finite(n_cond)) {
      n_feat * n_cond * ms / 1000
    } else {
      NA_real_
    }
    fmt_time <- function(s) {
      if (s < 90) paste0(round(s), " s")
      else if (s < 5400) paste0(round(s / 60), " min")
      else paste0(format(round(s / 3600, 1), nsmall = 1), " h")
    }
    tagList(
      p(icon("circle-info"),
        paste0(" The test runs once per condition and the p-values are combined with ",
               "metap::minimump. Covariate adjustment set on the Two-group tab is not ",
               "applied here."),
        class = "se-note-text", style = "margin: 0 0 8px 0;"),
      if (identical(p$test, "DESeq2")) {
        div(class = "se-tip-box",
            p(paste0("DESeq2 at cell level is slower than negbinom and often fails ",
                     "outright here: its size factors need genes detected in every ",
                     "cell. Prefer wilcox for this panel."),
              class = "se-note-text", style = "margin: 0;"))
      } else if (is.finite(secs) && !p$test %in% c("wilcox", "wilcox_limma", "t")) {
        # Shown for every model-based test, not only for the slow ones: the point
        # is the multiplication by the condition count, which is easy to miss.
        div(class = "se-tip-box",
            style = if (secs > 3600) "border-left: 4px solid #B42318;" else NULL,
            p(paste0("Rough estimate: ", format(n_feat, big.mark = ","), " features x ",
                     n_cond, " conditions at about ", ms, " ms per feature per ",
                     "condition = ", fmt_time(secs), "."),
              class = "se-note-text", style = "margin: 0;"),
            if (secs > 3600) {
              p("That is hours; wilcox finishes this panel in minutes unless you need the model.",
                class = "se-note-text", style = "margin: 6px 0 0 0; color: #B42318;")
            })
      }
    )
  })

  conserved_plan <- reactive({
    req(data$obj, input$ConservedClusterResolution, input$ConservedGroupVar)
    chk <- conserved_check(data$obj@meta.data, input$ConservedClusterResolution,
                           input$ConservedGroupVar, idents = input$ConservedIdents,
                           min_cells_group = 3L)
    # metap is a hard requirement of Seurat::FindConservedMarkers(); say so here
    # rather than letting the call fail once per cluster.
    if (!isTRUE(requireNamespace("metap", quietly = TRUE))) {
      # A half-installed package leaves a folder behind, so system.file() alone
      # would report success while Seurat::FindConservedMarkers() still stops.
      stale <- nzchar(system.file(package = "metap"))
      chk$blockers <- c(chk$blockers, paste0(
        "Package 'metap' is required by Seurat::FindConservedMarkers but cannot be loaded",
        if (stale) " (a 'metap' folder exists but is not a working install; reinstall it)."
        else " (install.packages(\"metap\")), then restart SeuratExplorer."))
      chk$ok <- FALSE
    }
    chk
  })

  output$ConservedPlan.UI <- renderUI({
    chk <- conserved_plan()
    ok <- isTRUE(chk$ok)
    vals <- data$obj@meta.data[[input$ConservedGroupVar]]
    groups <- sort(unique(as.character(vals[!is.na(vals)])))
    profiles <- if (is.null(chk$clusters)) 0L else
      sum(chk$clusters$n_groups[chk$clusters$testable])
    details <- c(
      paste0("Clusters to test: ", length(chk$testable)),
      paste0("Conditions (", length(groups), "): ", paste(groups, collapse = ", ")),
      paste0("Profiles with >= 3 cells: ", profiles),
      "Only genes that pass the thresholds in every condition are kept."
    )
    div(style = paste0("margin: 0 15px 15px 15px; padding: 12px 14px; border-radius: 6px; ",
                       if (ok) "background: #ECFDF5; border: 1px solid #A7F3D0;"
                       else "background: #FEF2F2; border: 1px solid #FECACA;"),
        div(style = paste0("font-weight: 600; margin-bottom: 6px; color: ",
                           if (ok) "#047857" else "#B91C1C"),
            icon(if (ok) "circle-check" else "circle-exclamation"), " ",
            if (ok) "Ready to run" else "Cannot run yet"),
        tags$ul(style = "margin: 0 0 0 18px; padding: 0;",
                lapply(if (ok) details else unique(chk$blockers),
                       function(x) tags$li(x))),
        if (ok && length(chk$notes) > 0) {
          div(style = "margin-top: 8px; color: #92400E;",
              icon("circle-info"), " ", paste(chk$notes, collapse = " "))
        }
    )
  })

  observe({
    shinyjs::toggleState("ConservedRun", condition = isTRUE(conserved_plan()$ok))
  })

  observeEvent(input$ConservedCancel, {
    long_task_state$cancelled <- TRUE
  }, ignoreInit = TRUE)

  observeEvent(input$ConservedRun, {
    chk <- conserved_plan()
    if (!isTRUE(chk$ok)) {
      show_error("Conserved markers cannot run yet",
                 if (length(chk$blockers) > 0) chk$blockers[1] else "The design is not usable.",
                 subtitle = if (length(chk$blockers) > 1) paste(chk$blockers[-1], collapse = " ") else NULL)
      return()
    }
    # later() callbacks are not reactive contexts: capture everything here.
    cds <- data$obj
    ds <- dataset_label(cds)
    p <- conserved_params()
    asy <- p$assay
    asy_lb <- assay_label(asy, cds)
    testuse <- p$test
    lfc <- p$logfc
    minpct <- p$min_pct
    mindiff <- p$min_diff_pct
    cluster_col <- input$ConservedClusterResolution
    group_col <- input$ConservedGroupVar
    idents <- as.character(chk$testable)
    skipped <- chk$skipped
    groups_all <- sort(unique(as.character(cds@meta.data[[group_col]])))

    cds <- tryCatch(join_layers_if_needed(cds, asy), error = function(e) {
      showNotification("Layers could not be joined; using the first layer.", type = "warning")
      cds
    })
    Idents(cds) <- cluster_col

    long_task_state$cancelled <- FALSE
    my_seq <- long_task_state$seq + 1L
    long_task_state$seq <- my_seq
    wait_modal("Conserved markers",
               detail = paste0("Testing ", length(idents), " cluster(s) separately in ",
                               length(groups_all), " condition(s)."),
               note = "Cancel stops the run after the cluster being tested.",
               progress_id = "conserved_progress",
               cancel_id = "ConservedCancel",
               total = length(idents))

    parts <- vector("list", length(idents))
    names(parts) <- idents
    warn_msgs <- character(0)
    fail_msgs <- character(0)
    current <- 0L

    finish <- function() {
      removeModal()
      degs <- conserved_bind(parts)
      # parts is pre-allocated per cluster: an empty slot means "no result", so
      # count the filled ones instead of length(parts).
      got <- sum(!vapply(parts, is.null, logical(1)))
      notes <- character(0)
      if (!is.null(skipped) && nrow(skipped) > 0) {
        notes <- c(notes, paste0("Not tested (fewer than 3 cells in two conditions): ",
                                 paste(skipped$cluster, collapse = ", "), "."))
      }
      if (is.null(degs) || nrow(degs) == 0) {
        # Keep the reasons where they can be read again: a modal disappears, and
        # "empty table" is misleading when every cluster actually errored out.
        Conserved$warnings <- unique(c(fail_msgs, warn_msgs, notes))
        if (got == 0 && length(fail_msgs) > 0) {
          show_error("Conserved markers failed",
                     fail_msgs[1],
                     subtitle = if (length(fail_msgs) > 1) {
                       paste0("Plus ", length(fail_msgs) - 1,
                              " more cluster(s) with errors; the first one is shown here.")
                     } else NULL)
        } else {
          show_error("No conserved markers",
                     "Every tested cluster returned an empty table with the current thresholds.",
                     subtitle = "Lower the log fold change threshold or the minimum expressing fraction, or split the conditions differently.")
        }
        return(invisible(NULL))
      }
      Conserved$degs <- degs
      # Local copy: reading Conserved$groups here would be a reactive read from
      # inside the later() callback, which has no reactive context.
      groups_used <- conserved_groups(degs)
      Conserved$groups <- groups_used
      Conserved$warnings <- unique(c(fail_msgs, warn_msgs, notes))
      Conserved$run_info <- run_info_line(
        paste(nrow(degs), "genes"),
        paste("clusters:", length(unique(as.character(degs$cluster)))),
        paste("conditions:", paste(groups_used, collapse = ", ")),
        paste("test:", testuse),
        paste("logFC >=", lfc),
        paste("min.pct:", minpct),
        paste("assay:", asy_lb),
        dataset = ds)
      updateTabsetPanel(session, "DegsResultTabs", selected = "conserved")
      showNotification(paste0("Conserved markers ready: ", nrow(degs), " genes."), type = "message")
      invisible(NULL)
    }

    step_body <- function() {
      if (!identical(long_task_state$seq, my_seq)) return(invisible(NULL))
      if (isTRUE(long_task_state$cancelled)) {
        removeModal()
        showNotification("Conserved markers cancelled.", type = "warning")
        return(invisible(NULL))
      }
      current <<- current + 1L
      if (current > length(idents)) {
        finish()
        return(invisible(NULL))
      }
      cl <- idents[current]
      shinyjs::html("conserved_progress_text",
                    paste0("Testing cluster ", cl, " (", current, " of ", length(idents), ")"))
      updateProgressBar(session, id = "conserved_progress",
                        value = current - 1L, total = length(idents))
      out <- tryCatch(
        withCallingHandlers(
          Seurat::FindConservedMarkers(cds, ident.1 = cl, grouping.var = group_col,
                                       assay = asy, verbose = FALSE,
                                       only.pos = TRUE, logfc.threshold = lfc,
                                       min.pct = minpct, min.diff.pct = mindiff,
                                       test.use = testuse, min.cells.group = 3),
          warning = function(w) {
            warn_msgs <<- c(warn_msgs, paste0("cluster ", cl, ": ", conditionMessage(w)))
            invokeRestart("muffleWarning")
          }),
        error = function(e) e)
      if (inherits(out, "error")) {
        fail_msgs <<- c(fail_msgs, paste0("cluster ", cl, ": ", conditionMessage(out)))
      } else if (!is.null(out) && nrow(out) > 0) {
        parts[[cl]] <<- out
      }
      updateProgressBar(session, id = "conserved_progress",
                        value = current, total = length(idents))
      later::later(step, 0)
    }
    step <- function() shiny::withReactiveDomain(session, step_body())
    later::later(step, 0)
  })

  # Table shown in the results card: the full matrix, or the per-gene summary
  # when more than four conditions are tested and the summary view is on.
  conserved_display_df <- function() {
    degs <- Conserved$degs
    if (is.null(degs) || nrow(degs) == 0) return(degs)
    if (!isTRUE(input$ConservedSummaryOnly) || length(Conserved$groups) <= 4) return(degs)
    conserved_summary_table(degs, Conserved$groups)
  }

  conserved_dict <- function() {
    if (isTRUE(input$ConservedSummaryOnly) && length(Conserved$groups) > 4) {
      conserved_summary_column_dict()
    } else {
      conserved_column_dict(Conserved$groups)
    }
  }

  degs_display_of <- function(df) {
    if (is.null(df)) return(NULL)
    if (!"gene" %in% names(df) && !is.null(rownames(df))) {
      df <- data.frame(gene = rownames(df), df, check.names = FALSE, stringsAsFactors = FALSE)
      rownames(df) <- NULL
    }
    df
  }

  degs_dt <- function(df, dict, export_name) {
    col_art <- dt_column_artifacts(df, dict)
    # Column roles. The cell-level tables use the plain names, the sample-level
    # table adds n_sample_*, and the conserved table repeats the statistics once
    # per condition ("<condition>_p_val", "<condition>_pct.1", ...); matching by
    # pattern keeps a single formatter for all of them.
    p_cols <- intersect(unique(c("p_val", "p_val_adj", "max_pval", "minimump_p_val",
                                 "MoransI_p_value",
                                 grep("_p_val$|_p_val_adj$", names(df), value = TRUE))),
                        names(df))
    fc_cols <- intersect(unique(c("avg_log2FC", "avg_logFC", "avg_diff",
                                  grep("_avg_log2FC$|_avg_logFC$|_avg_diff$", names(df), value = TRUE))),
                         names(df))
    pct_cols <- intersect(unique(c("pct.1", "pct.2",
                                   grep("_pct\\.1$|_pct\\.2$", names(df), value = TRUE))),
                           names(df))
    svf_cols <- intersect(c("r.metric", "MoransI_observed"), names(df))
    # intersect() first: n_sample_* only exist in the sample-level table, and a
    # missing name would become an NA target and break DT's columnDefs.
    num_targets <- match(intersect(unique(c(p_cols, fc_cols, pct_cols, svf_cols,
                                             "n_sample_case", "n_sample_control")),
                                   names(df)), names(df)) - 1L
    # p-values carry their own renderer: three significant digits, scientific
    # as soon as plain notation would need more than three decimals.
    p_targets <- match(p_cols, names(df)) - 1L
    col_defs <- list(list(className = "dt-right", targets = num_targets))
    if (length(p_targets) > 0) {
      col_defs <- c(col_defs, list(list(targets = p_targets,
                                   render = dt_pvalue_render())))
    }
    # autoWidth = FALSE gives the table 100% of its container. With autoWidth
    # TRUE, DataTables wrote a pixel width taken from the cell contents, so a
    # narrow table shrank to its text and a wide one ran past the card.
    data_res <- DT::datatable(df,
                              extensions = 'Buttons',
                              selection = "single",
                              rownames = FALSE,
                              colnames = col_art$labels,
                              options = list(scrollX = FALSE,
                                             paging = TRUE,
                                             searching = TRUE,
                                             autoWidth = FALSE,
                                             ordering = TRUE,
                                             dom = 'Bfrtip',
                                             columnDefs = col_defs,
                                             headerCallback = col_art$header_callback,
                                             buttons = list('copy',
                                                            list(extend = 'csv', title = export_name),
                                                            list(extend = 'excel', title = export_name))))
    # Average log fold change / difference: three decimals, like every plain number.
    for (acolumn in fc_cols) {
      if (acolumn %in% colnames(df)) {
        data_res <- DT::formatRound(data_res, columns = acolumn, digits = 3)
      }
    }
    # Fraction of cells / profiles expressing the gene: three decimals at most,
    # so "Profiles expressing (case)" no longer prints 0.666666666666667.
    data_res <- dt_round_plain(data_res, df, pct_cols)
    data_res <- dt_round_plain(data_res, df, svf_cols)
    data_res
  }

  # Register the provenance, column guide, readiness flag and table for one
  # result. `prefix` is also the id suffix used by the UI cards.
  #
  # `get_raw` is the unfiltered store, `get_df` what the table displays. Keeping
  # them apart matters: a display filter must never make a finished analysis look
  # like it produced nothing, so readiness and the tab count read the raw store.
  register_result <- function(prefix, get_df, get_info, dict_fun, export_name,
                              get_raw = get_df, empty_title = "No results",
                              empty_text = "No gene passed the thresholds.",
                              empty_hint = "Relax the thresholds on the Custom Parameters tab, or check the assay.") {
    output[[paste0(prefix, "_info")]] <- renderUI({
      run_info_ui(get_info(), one_line = TRUE)
    })
    output[[paste0(prefix, "_guide")]] <- renderUI({
      column_guide_ui(degs_display_of(get_raw()), dict_fun())
    })
    output[[paste0(prefix, "_ready")]] <- reactive({
      df <- get_raw()
      !is.null(df) && nrow(df) > 0
    })
    outputOptions(output, paste0(prefix, "_ready"), suspendWhenHidden = FALSE)
    # Row count in the label of this analysis' tab in the shared results card:
    # empty until the analysis has produced a table.
    output[[paste0(prefix, "_tab_n")]] <- renderText({
      df <- get_raw()
      if (is.null(df) || nrow(df) == 0) return("")
      paste0(" (", format(nrow(df), big.mark = ",", trim = TRUE), ")")
    })
    outputOptions(output, paste0(prefix, "_tab_n"), suspendWhenHidden = FALSE)
    output[[paste0("dataset_", prefix)]] <- DT::renderDT(server = FALSE, {
      raw <- degs_display_of(get_raw())
      req(raw)
      if (verbose) { message("SeuratExplorer: preparing dataset_", prefix, "...") }
      if (nrow(raw) == 0) {
        showModal(modalDialog(
          title = tagList(icon("exclamation-triangle"), empty_title),
          tags$div(
            tags$p(empty_text),
            tags$small(style = "color: #5C636A;", empty_hint)
          ),
          footer = modalButton("OK"),
          easyClose = TRUE,
          size = "m"
        ))
        return(NULL)
      }
      # A display filter can still leave nothing to show. That is not an empty
      # result, so it renders as an empty table (with the row note above it)
      # instead of a modal claiming the analysis found nothing.
      degs_dt(degs_display_of(get_df()), dict_fun(), export_name)
    })
  }

  # ---- Cluster filter above the cell-level tables ---------------------------
  # Same idea as the sample-level "Show comparison" filter: one dropdown that
  # narrows the displayed rows, plus a "Showing X of Y" note so a filtered table
  # can never pass for the whole result. Nothing is recomputed: readiness, the
  # tab count and the column guide keep reading the full store.

  # Cluster levels in the order they should be offered. Numeric ids sort
  # numerically, so the list reads 0, 1, 2, 10 instead of 0, 1, 10, 2.
  deg_cluster_levels <- function(df) {
    if (is.null(df) || nrow(df) == 0 || !"cluster" %in% names(df)) return(character(0))
    vals <- unique(as.character(df$cluster))
    vals <- vals[!is.na(vals) & nzchar(vals)]
    if (length(vals) == 0) return(character(0))
    num <- suppressWarnings(as.numeric(vals))
    if (!anyNA(num)) vals[order(num)] else sort(vals)
  }

  # The "__all__" sentinel and its validation are those of the For: selectors.
  deg_cluster_choice <- function(x) pb_for_value(x)

  # Rows whose cluster matches the current choice of `input_id`. A choice left
  # over from an earlier run (another clustering, another resolution) is ignored
  # rather than applied, so a stale value can never blank a finished table.
  deg_cluster_table <- function(df, input_id) {
    if (is.null(df) || !"cluster" %in% names(df)) return(df)
    sel <- deg_cluster_choice(input[[input_id]])
    if (is.null(sel)) return(df)
    vals <- as.character(df$cluster)
    if (!sel %in% vals) return(df)
    df[!is.na(vals) & vals == sel, , drop = FALSE]
  }

  # Only offered when the result really spans several clusters.
  deg_cluster_ui <- function(input_id, df) {
    levs <- deg_cluster_levels(df)
    if (length(levs) < 2) return(NULL)
    current <- isolate(input[[input_id]])
    selected <- if (!is.null(current) && length(current) == 1 &&
                    as.character(current) %in% c("__all__", levs)) as.character(current) else "__all__"
    selectInput(input_id, "Show cluster:",
                choices = c("All clusters" = "__all__", stats::setNames(levs, levs)),
                selected = selected,
                width = "360px")
  }

  # Mirrors PbRowsNote.UI: a filtered table must never look like the whole
  # result. `all_rows` is the unfiltered table, `shown_rows` what is rendered.
  deg_cluster_rows_note <- function(all_rows, shown_rows, input_id) {
    if (is.null(all_rows) || nrow(all_rows) == 0) return(NULL)
    total <- nrow(all_rows)
    shown <- if (is.null(shown_rows)) 0L else nrow(shown_rows)
    sel <- deg_cluster_choice(input[[input_id]])
    fmt <- function(x) format(x, big.mark = ",", trim = TRUE)
    if (is.null(sel) || shown >= total) {
      return(tags$div(class = "se-rows-note",
                      paste0("Showing all ", fmt(total), " rows.")))
    }
    tags$div(class = "se-rows-note",
             paste0("Showing ", fmt(shown), " of ", fmt(total),
                    " rows \u00b7 cluster ", sel))
  }

  # Wire the filter for one result and return the data frame its table renders.
  # `get_display` is what the table would show with no filter: the conserved
  # table can switch to its per-gene summary view, so it cannot read the raw
  # store here.
  register_cluster_filter <- function(prefix, get_display) {
    input_id <- paste0(prefix, "_cluster_filter")
    output[[paste0(prefix, "_cluster.UI")]] <- renderUI({
      deg_cluster_ui(input_id, get_display())
    })
    output[[paste0(prefix, "_rows.UI")]] <- renderUI({
      all_rows <- get_display()
      deg_cluster_rows_note(all_rows, deg_cluster_table(all_rows, input_id), input_id)
    })
    function() deg_cluster_table(get_display(), input_id)
  }

  degs_markers_filtered <- register_cluster_filter("degs_markers", function() DEGs$degs)
  conserved_filtered   <- register_cluster_filter("conserved",    conserved_display_df)

  # get_raw is the unfiltered store: the tab count and readiness must not follow
  # the display filter.
  register_result("degs_markers",  degs_markers_filtered,  function() DEGs$run_info,
                  degs_column_dict, "ClusterMarkers",
                  get_raw = function() DEGs$degs)
  register_result("degs_twogroup", function() DEGsTwo$degs, function() DEGsTwo$run_info,
                  degs_column_dict, "TwoGroupDEGs")

  # The sample-level table can span many comparisons; the filter above the table
  # narrows the display without recomputing anything.
  pb_table_df <- function() {
    df <- PbRes$degs
    if (is.null(df) || !"comparison" %in% names(df)) return(df)
    sel <- tryCatch(as.character(input$PbComparisonFilter)[1], error = function(e) NA_character_)
    if (is.na(sel) || !nzchar(sel) || identical(sel, "__all__")) return(df)
    # A selection made on an earlier run can name a comparison that no longer
    # exists - labels gain a "  [cluster]" suffix as soon as a cell-group column
    # is used. Fall back to every row, so a stale choice can never turn a
    # finished analysis into an empty table.
    if (!sel %in% as.character(df$comparison)) return(df)
    df[as.character(df$comparison) == sel, , drop = FALSE]
  }

  # "Showing X of Y rows" under the comparison filter, so a filtered table can
  # never be mistaken for the whole result.
  output$PbRowsNote.UI <- renderUI({
    raw <- PbRes$degs
    if (is.null(raw) || nrow(raw) == 0) return(NULL)
    shown <- pb_table_df()
    sel <- tryCatch(as.character(input$PbComparisonFilter)[1], error = function(e) NA_character_)
    fmt <- function(x) format(x, big.mark = ",", trim = TRUE)
    if (is.null(shown) || nrow(shown) == nrow(raw) ||
        is.na(sel) || !nzchar(sel) || identical(sel, "__all__")) {
      return(tags$div(class = "se-rows-note", paste0("Showing all ", fmt(nrow(raw)), " rows.")))
    }
    tags$div(class = "se-rows-note",
             paste0("Showing ", fmt(nrow(shown)), " of ", fmt(nrow(raw)),
                    " rows \u00b7 ", sel))
  })

  register_result("pb",            pb_table_df,             function() PbRes$run_info,
                  pb_column_dict,   "SampleLevelDE",
                  get_raw = function() PbRes$degs,
                  empty_title = "No rows to show",
                  empty_text = "The sample-level table has no rows for the current selection.",
                  empty_hint = "Set 'Show comparison' back to All comparisons, or re-run with looser thresholds.")

  register_result("conserved",   conserved_filtered,     function() Conserved$run_info,
                  conserved_dict,   "ConservedMarkers",
                  get_raw = function() Conserved$degs,
                  empty_title = "No conserved markers",
                  empty_text = "No gene passed the thresholds in every condition.",
                  empty_hint = "Lower the log fold change threshold or the minimum expressing fraction, or split the conditions differently.")

  db <- SeuratExplorer::GenesDB

  # External gene links for the row selected in any of the three result tables.
  # Rendered as one inline row inside the toolbar under the table: no spinner
  # (the lookup is in-memory) and a constant footprint, so neither a row
  # selection nor a species switch repaints the table.
  external_links_ui <- function(selected.gene, species = "human", sgenetype = "Symbol") {
    if (is.null(selected.gene) || length(selected.gene) == 0 || is.na(selected.gene)) {
      return(tags$span(class = "se-links-hint",
                       "Click a row in the table to see external links for that gene."))
    }
    selected.db <- db[[species]]
    if (is.null(selected.db) || !sgenetype %in% names(selected.db)) {
      return(tags$span(class = "se-links-hint",
                       paste0("The ", species, " database has no '", sgenetype,
                              "' identifiers to build links from.")))
    }
    hits <- selected.db[selected.db[, sgenetype] == selected.gene, , drop = FALSE]
    if (nrow(hits) == 0) {
      return(tags$span(class = "se-links-hint",
                       paste0("'", selected.gene, "' is not in the ", species,
                              " database for the selected feature type.")))
    }

    ids_of <- function(col) {
      if (!col %in% names(hits)) return(character(0))
      out <- as.character(hits[[col]])
      unique(out[!is.na(out) & nzchar(out)])
    }
    link <- function(label, url) {
      shiny::a(label, class = "btn btn-primary btn-sm se-link-btn",
               target = "_blank", rel = "noopener noreferrer", href = url)
    }

    links <- list()
    if (identical(species, "human")) {
      # GeneCards
      links <- c(links, lapply(ids_of("Symbol"), function(id)
        link("GeneCards", paste0("https://www.genecards.org/cgi-bin/carddisp.pl?gene=", id))))
      # Ensembl
      links <- c(links, lapply(ids_of("Ensembl"), function(id)
        link("Ensembl", paste0("http://www.ensembl.org/Homo_sapiens/geneview?gene=", id))))
      # HGNC
      links <- c(links, lapply(ids_of("HGNC"), function(id)
        link("HGNC", paste0("https://www.genenames.org/data/gene-symbol-report/#!/hgnc_id/", id))))
    } else if (identical(species, "mouse")) {
      # MGI
      links <- c(links, lapply(ids_of("MGI"), function(id)
        link("MGI", paste0("https://www.informatics.jax.org/marker/", id))))
      # Ensembl
      links <- c(links, lapply(ids_of("Ensembl"), function(id)
        link("Ensembl", paste0("http://www.ensembl.org/Mus_musculus/geneview?gene=", id))))
    } else if (identical(species, "fly")) {
      # FlyBase
      links <- c(links, lapply(ids_of("Ensembl"), function(id)
        link("FlyBase", paste0("https://flybase.org/reports/", id))))
      # Ensembl
      links <- c(links, lapply(ids_of("Ensembl"), function(id)
        link("Ensembl", paste0("https://www.ensembl.org/Drosophila_melanogaster/Gene/Summary?db=core;g=", id))))
    }
    # NCBI EntrezID
    links <- c(links, lapply(ids_of("EntrezID"), function(id)
      link("NCBI", paste0("https://www.ncbi.nlm.nih.gov/gene/?term=", id))))
    # UniProt
    links <- c(links, lapply(ids_of("UniProt"), function(id)
      link("UniProt", paste0("https://www.uniprot.org/uniprotkb/", id, "/entry"))))

    div(
      class = "se-links-row",
      tags$span(class = "se-links-gene", "Gene: ", tags$b(selected.gene)),
      if (length(links) == 0) {
        tags$span(class = "se-links-hint", "No identifier available for this gene.")
      } else {
        links
      }
    )
  }

  gene_of <- function(df, sel) {
    df <- degs_display_of(df)
    if (is.null(df) || is.null(sel) || nrow(df) < sel) return(NA_character_)
    as.character(df[sel, "gene"])
  }

  # Row indices refer to the table as filtered, so the lookup reads the same
  # data frame the table renders; the raw store would name another gene.
  output$ExternalLinks.UI <- renderUI({
    external_links_ui(gene_of(degs_markers_filtered(), input$dataset_degs_markers_rows_selected),
                      if (is.null(input$degs_markers_species)) "human" else input$degs_markers_species,
                      if (is.null(input$degs_markers_featuretype)) "Symbol" else input$degs_markers_featuretype)
  })
  output$ExternalLinks_twogroup.UI <- renderUI({
    external_links_ui(gene_of(DEGsTwo$degs, input$dataset_degs_twogroup_rows_selected),
                      if (is.null(input$degs_twogroup_species)) "human" else input$degs_twogroup_species,
                      if (is.null(input$degs_twogroup_featuretype)) "Symbol" else input$degs_twogroup_featuretype)
  })
  output$ExternalLinks_pb.UI <- renderUI({
    external_links_ui(gene_of(pb_table_df(), input$dataset_pb_rows_selected),
                      if (is.null(input$pb_species)) "human" else input$pb_species,
                      if (is.null(input$pb_featuretype)) "Symbol" else input$pb_featuretype)
  })
  output$ExternalLinks_conserved.UI <- renderUI({
    external_links_ui(gene_of(conserved_filtered(), input$dataset_conserved_rows_selected),
                      if (is.null(input$conserved_species)) "human" else input$conserved_species,
                      if (is.null(input$conserved_featuretype)) "Symbol" else input$conserved_featuretype)
  })

  ################################ Spatially Variable Features (DEGs page)
  # FindSpatiallyVariableFeatures() lives in its own analysis tab of the DEGs
  # page. The computation always runs on a local copy of the assay and the
  # result is stored here; the loaded Seurat object is never modified.
  SpatialVF <- reactiveValues(table = NULL, run_info = NULL, meta = NULL)

  # Show the three spatial pages and the Spatially Variable Features tabs only
  # for objects that contain a supported spatial image. The UI hides them by
  # default (body:not(.se-has-spatial)); this observer toggles the body class
  # through the shared JS handler and moves off a hidden tab when a non-spatial
  # object is loaded.
  observe({
    has <- isTRUE(spatial_available())
    session$sendCustomMessage("se-spatial-availability", has)
    if (!has) {
      cur_degs <- isolate(input$tabset_degs)
      if (!is.null(cur_degs) && length(cur_degs) == 1L &&
          identical(as.character(cur_degs), "spatial_vf_tab")) {
        try(updateTabsetPanel(session, "tabset_degs", selected = "Cluster Markers"), silent = TRUE)
      }
      cur_res <- isolate(input$DegsResultTabs)
      if (!is.null(cur_res) && length(cur_res) == 1L &&
          identical(as.character(cur_res), "spatial_vf")) {
        try(updateTabsetPanel(session, "DegsResultTabs", selected = "degs_markers"), silent = TRUE)
      }
      if (!is.null(isolate(SpatialVF$table)) ||
          !is.null(isolate(SpatialVF$run_info)) ||
          !is.null(isolate(SpatialVF$meta))) {
        SpatialVF$table <- NULL
        SpatialVF$run_info <- NULL
        SpatialVF$meta <- NULL
      }
    }
  })

  spatial_vf_method_label <- function(method) {
    if (identical(method, "moransi")) "Moran's I" else "Mark variogram"
  }

  spatial_vf_slots_map <- reactive({
    obj <- data$obj
    if (is.null(obj)) return(list())
    allowed <- assay_allowed_slots[['SpatialFeatureAssay']]
    assays <- tryCatch(SeuratObject::Assays(obj), error = function(e) character(0))
    out <- list()
    for (a in assays) {
      # Layers() lists the layers that actually hold data; slotNames() (used by
      # prepare_assays_slots for v3 Assay objects) also lists empty scale.data.
      ly <- tryCatch(as.character(SeuratObject::Layers(obj[[a]])),
                     error = function(e) character(0))
      ly <- allowed[allowed %in% ly]
      if (length(ly)) out[[a]] <- ly
    }
    out
  })

  spatial_vf_assays_options <- reactive({
    map <- spatial_vf_slots_map()
    if (is.null(map) || !length(map)) return(character(0))
    filter_assay(assay_info = map,
                 allowed_slots = assay_allowed_slots[['SpatialFeatureAssay']])
  })

  # Default assay for the analysis: prefer an assay with VariableFeatures (so
  # the default "Variable features" source works), keeping the image's own
  # assay first for spatial images and the object's default assay first for FOV
  # images. Falls back to the image's assay / default assay.
  spatial_vf_preferred_assay <- function(obj, info, assays_options) {
    img_assay <- if (!is.null(info) && !is.na(info$assay) && nzchar(info$assay)) info$assay else NULL
    cand <- if (!is.null(info) && identical(info$kind, "spatial")) {
      c(img_assay, data$assay_default)
    } else {
      c(data$assay_default, img_assay)
    }
    cand <- unique(cand[!is.na(cand) & nzchar(cand) & cand %in% assays_options])
    for (a in cand) {
      n_vf <- length(tryCatch(SeuratObject::VariableFeatures(obj[[a]]),
                              error = function(e) character(0)))
      if (n_vf > 0) return(a)
    }
    fallback <- if (!is.null(info) && identical(info$kind, "spatial") && !is.null(img_assay)) {
      img_assay
    } else data$assay_default
    if (!is.null(fallback) && fallback %in% assays_options) return(fallback)
    if (!is.null(img_assay) && img_assay %in% assays_options) return(img_assay)
    if (!is.null(data$assay_default) && data$assay_default %in% assays_options) return(data$assay_default)
    assays_options[1]
  }

  spatial_vf_image <- reactive({
    obj <- data$obj
    if (is.null(obj)) return(NULL)
    imgs <- spatial_images(obj)
    if (!length(imgs)) return(NULL)
    cur <- input$SpatialVFImage
    if (is.null(cur) || length(cur) != 1L || is.na(cur) || !nzchar(cur) ||
        !(cur %in% imgs)) {
      cur <- spatial_default_image(obj)
    }
    if (is.null(cur) || !length(cur) || is.na(cur) || !nzchar(cur)) return(NULL)
    as.character(cur)[1]
  })

  spatial_vf_info <- reactive({
    obj <- data$obj
    info_img <- spatial_vf_image()
    if (is.null(obj) || is.null(info_img)) return(NULL)
    spatial_image_info(obj, info_img)
  })

  spatial_vf_coords <- reactive({
    obj <- data$obj
    info <- spatial_vf_info()
    if (is.null(obj) || is.null(info)) return(list(error = "No spatial image is selected."))
    spatial_svf_coords(obj, info)
  })

  # One reactive describing the current form state. The UI notes and the run
  # handler both read it, so what is shown is what will be executed.
  spatial_vf_plan <- reactive({
    obj <- data$obj
    if (is.null(obj)) return(list(error = "No object is loaded."))
    imgs <- spatial_images(obj)
    if (!length(imgs)) return(list(error = "This object has no spatial images, so spatially variable features cannot be computed."))
    image <- spatial_vf_image()
    info <- spatial_vf_info()
    if (is.null(info)) return(list(error = "Please select a spatial image."))
    map <- spatial_vf_slots_map()
    assays_options <- spatial_vf_assays_options()
    if (!length(assays_options)) {
      return(list(error = "This object has no assay with an expression layer."))
    }
    assay <- input$SpatialVFAssay
    if (is.null(assay) || length(assay) != 1L || is.na(assay) || !(assay %in% assays_options)) {
      assay <- spatial_vf_preferred_assay(obj, info, assays_options)
    }
    slots <- filter_slot(assay_info = map, assay_selected = assay,
                         allowed_slots = assay_allowed_slots[['SpatialFeatureAssay']])
    layer <- input$SpatialVFLayer
    if (is.null(layer) || length(layer) != 1L || is.na(layer) || !(layer %in% slots)) {
      layer <- if ("scale.data" %in% slots) "scale.data" else if ("data" %in% slots) "data" else if (length(slots)) slots[1] else NULL
    }
    if (is.null(layer)) return(list(error = "The selected assay has no usable expression layer."))

    source <- input$SpatialVFFeatureSource
    if (is.null(source) || length(source) != 1L || !(source %in% c("variable", "custom", "all"))) {
      source <- "variable"
    }
    top_n <- input$SpatialVFTopN
    if (is.null(top_n)) top_n <- 100
    feat <- spatial_svf_features(obj, assay, layer, source = source,
                                 top_n = top_n, custom_text = input$SpatialVFCustomFeatures)
    features <- if (is.null(feat$features)) character(0) else feat$features

    deps_m <- spatial_svf_dependencies("moransi")
    deps_v <- spatial_svf_dependencies("markvariogram")
    avail <- c(if (deps_m$ok) "moransi", if (deps_v$ok) "markvariogram")
    method <- input$SpatialVFMethod
    if (is.null(method) || length(method) != 1L || !(method %in% avail)) {
      method <- if (length(avail)) avail[1] else "moransi"
    }
    deps <- if (identical(method, "moransi")) deps_m else deps_v

    coords <- spatial_vf_coords()
    coords_error <- coords$error
    layer_cells <- tryCatch(SeuratObject::Cells(obj[[assay]], layer = layer),
                            error = function(e) character(0))
    n_matched <- if (is.null(coords_error) && length(layer_cells)) {
      length(intersect(coords$cells, layer_cells))
    } else 0L

    binned <- isTRUE(input$SpatialVFBin)
    xc <- suppressWarnings(as.integer(input$SpatialVFXcuts))
    yc <- suppressWarnings(as.integer(input$SpatialVFYcuts))
    if (length(xc) != 1L || is.na(xc) || xc < 2L) xc <- 50L
    if (length(yc) != 1L || is.na(yc) || yc < 2L) yc <- 50L
    est <- spatial_svf_estimate(n_cells = n_matched, n_features = length(features),
                                method = method,
                                x.cuts = if (binned) xc else NULL,
                                y.cuts = if (binned) yc else NULL)
    r_metric <- suppressWarnings(as.numeric(input$SpatialVFRMetric))
    if (length(r_metric) != 1L || is.na(r_metric) || !is.finite(r_metric) || r_metric <= 0) r_metric <- 5
    nfeature_flag <- suppressWarnings(as.integer(input$SpatialVFTopFlag))
    if (length(nfeature_flag) != 1L || is.na(nfeature_flag) || nfeature_flag < 1L) nfeature_flag <- 2000L

    list(error = NULL, obj = obj, image = image, info = info,
         assay = assay, layer = layer, slots = slots, assays_options = assays_options,
         source = source, features = features,
         feature_error = feat$error, missing = feat$missing,
         feature_note = feat$note,
         method = method, deps = deps,
         coords = coords, coords_error = coords_error,
         n_matched = n_matched, n_layer_cells = length(layer_cells),
         binned = binned, x.cuts = if (binned) xc else NULL,
         y.cuts = if (binned) yc else NULL, est = est,
         r_metric = r_metric, nfeatures = nfeature_flag)
  })

  output$SpatialVFImage.UI <- renderUI({
    obj <- data$obj
    if (is.null(obj)) return(NULL)
    imgs <- spatial_images(obj)
    if (!length(imgs)) {
      return(div(class = "se-note-box",
                 p("This object has no spatial images, so spatially variable features cannot be computed.",
                   class = "se-note-text")))
    }
    ch <- spatial_image_choices()
    if (is.null(ch)) return(NULL)
    selectInput("SpatialVFImage", "Image / FOV:",
                choices = ch$choices, selected = spatial_vf_image())
  })

  output$SpatialVFAssay.UI <- renderUI({
    assays_options <- spatial_vf_assays_options()
    if (!length(assays_options)) {
      return(div(class = "se-note-box",
                 p("This object has no assay with an expression layer.",
                   class = "se-note-text")))
    }
    info <- spatial_vf_info()
    selected <- spatial_vf_preferred_assay(data$obj, info, assays_options)
    selectInput("SpatialVFAssay", "Assay:", choices = assays_options, selected = selected)
  })

  output$SpatialVFAssayNote.UI <- renderUI({
    info <- spatial_vf_info()
    if (is.null(info) || !identical(info$kind, "spatial")) return(NULL)
    sel <- input$SpatialVFAssay
    if (is.null(sel) || length(sel) != 1L || is.na(sel) || is.na(info$assay) ||
        !nzchar(info$assay) || identical(sel, info$assay)) return(NULL)
    div(class = "se-note-box",
        p(sprintf("The image '%s' belongs to assay '%s', and the two assays may not share cells. Only cells present in both are used; if the run reports that too few cells match, switch the assay back to '%s'.",
                  info$name, info$assay, info$assay), class = "se-note-text"))
  })

  output$SpatialVFLayer.UI <- renderUI({
    map <- spatial_vf_slots_map()
    if (is.null(map) || !length(map)) return(NULL)
    assays_options <- spatial_vf_assays_options()
    assay <- input$SpatialVFAssay
    if (is.null(assay) || length(assay) != 1L || is.na(assay) || !(assay %in% assays_options)) {
      assay <- spatial_vf_preferred_assay(data$obj, spatial_vf_info(), assays_options)
    }
    if (is.null(assay)) return(NULL)
    slots <- filter_slot(assay_info = map, assay_selected = assay,
                         allowed_slots = assay_allowed_slots[['SpatialFeatureAssay']])
    if (!length(slots)) {
      return(div(class = "se-note-box",
                 p("The selected assay has no usable expression layer.",
                   class = "se-note-text")))
    }
    cur <- isolate(input$SpatialVFLayer)
    selected <- if (!is.null(cur) && length(cur) == 1L && !is.na(cur) && cur %in% slots) {
      cur
    } else if ("scale.data" %in% slots) {
      "scale.data"
    } else if ("data" %in% slots) {
      "data"
    } else {
      slots[1]
    }
    selectInput("SpatialVFLayer", "Layer:", choices = slots, selected = selected)
  })

  output$SpatialVFLayerNote.UI <- renderUI({
    lyr <- input$SpatialVFLayer
    if (is.null(lyr) || length(lyr) != 1L || is.na(lyr)) return(NULL)
    if (identical(as.character(lyr), "counts")) {
      return(div(class = "se-note-box",
                 p("The counts layer is unnormalized, so spatial scores can be dominated by library size. Use data or scale.data when the assay has one.",
                   class = "se-note-text")))
    }
    NULL
  })

  output$SpatialVFMethod.UI <- renderUI({
    deps_m <- spatial_svf_dependencies("moransi")
    deps_v <- spatial_svf_dependencies("markvariogram")
    avail <- c(if (deps_m$ok) "moransi", if (deps_v$ok) "markvariogram")
    if (!length(avail)) {
      return(div(class = "se-note-box",
                 p(paste0("Neither method can run: install Rfast2 or ape for Moran's I, ",
                          "or spatstat.explore and spatstat.geom for the mark variogram."),
                   class = "se-note-text")))
    }
    labels <- c(moransi = "Moran's I (spatial autocorrelation)",
                markvariogram = "Mark variogram")
    cur <- isolate(input$SpatialVFMethod)
    if (is.null(cur) || length(cur) != 1L || !(cur %in% avail)) cur <- avail[1]
    selectInput("SpatialVFMethod", "Method:",
                choices = stats::setNames(avail, labels[avail]),
                selected = cur)
  })

  output$SpatialVFMethodNote.UI <- renderUI({
    m <- input$SpatialVFMethod
    if (is.null(m) || length(m) != 1L || is.na(m) ||
        !(m %in% c("moransi", "markvariogram"))) return(NULL)
    dep <- spatial_svf_dependencies(m)
    txt <- if (identical(m, "moransi")) {
      "Moran's I measures global spatial autocorrelation (the vignette's recommended ranking). Features are ordered by p-value (ascending) and |Moran's I| (descending)."
    } else {
      "The mark variogram compares expression similarity with spatial distance. Features are ordered by r.metric (ascending; smaller = more spatially patterned)."
    }
    div(class = if (isTRUE(dep$ok)) "se-hint" else "se-note-box",
        p(paste0(txt, " ", dep$message),
          class = if (isTRUE(dep$ok)) "se-hint" else "se-note-text"))
  })

  output$SpatialVFFeatureNote.UI <- renderUI({
    plan <- spatial_vf_plan()
    if (is.null(plan) || !is.null(plan$error)) return(NULL)
    if (!is.null(plan$feature_error)) {
      return(div(class = "se-note-box",
                 p(plan$feature_error, class = "se-note-text", style = "color:#92400E;")))
    }
    parts <- character(0)
    parts <- c(parts, paste0("Using ", format(length(plan$features), big.mark = ","),
                             " feature(s) from layer '", plan$layer, "'."))
    if (length(plan$missing)) {
      parts <- c(parts, paste0("Not found in layer (skipped): ",
                               paste(utils::head(plan$missing, 8), collapse = ", "),
                               if (length(plan$missing) > 8) " ..." else ""))
    }
    if (length(plan$feature_note)) parts <- c(parts, plan$feature_note)
    div(class = "se-note-box",
        lapply(parts, function(x) p(x, class = "se-note-text")))
  })

  output$SpatialVFEstimate.UI <- renderUI({
    plan <- spatial_vf_plan()
    if (is.null(plan)) return(NULL)
    if (!is.null(plan$error)) {
      return(div(class = "se-note-box", p(plan$error, class = "se-note-text")))
    }
    fmt <- function(x) format(x, big.mark = ",", trim = TRUE)
    fmt_time <- function(s) {
      if (!is.finite(s)) return("?")
      if (s < 60) sprintf("%.1f s", s) else if (s < 3600) sprintf("%.1f min", s / 60) else sprintf("%.1f h", s / 3600)
    }
    msgs <- character(0)
    warns <- character(0)
    if (!is.null(plan$coords_error)) {
      warns <- c(warns, plan$coords_error)
    } else {
      msgs <- c(msgs, sprintf("Image '%s' (%s): %s coordinates; %s cells in assay '%s' layer '%s'; %s matched.",
                              plan$image, paste(plan$info$class, collapse = "/"),
                              fmt(plan$coords$n_cells), fmt(plan$n_layer_cells),
                              plan$assay, plan$layer, fmt(plan$n_matched)))
    }
    if (!is.null(plan$feature_error)) {
      warns <- c(warns, plan$feature_error)
    } else if (length(plan$features)) {
      est <- plan$est
      msgs <- c(msgs, sprintf("Features: %s | dense expression matrix ~%.2f GB.",
                              fmt(length(plan$features)), est$mem_expr_gb))
      if (isTRUE(plan$binned)) {
        msgs <- c(msgs, sprintf("Grid %d x %d: up to %s bins; distance matrix <= %.2f GB.",
                                plan$x.cuts, plan$y.cuts,
                                fmt(plan$x.cuts * plan$y.cuts), est$mem_dist_gb))
      } else {
        msgs <- c(msgs, sprintf("Un-binned: distance matrix ~%.2f GB.", est$mem_dist_gb))
      }
      if (identical(plan$method, "markvariogram") && is.finite(est$time_mark_s)) {
        msgs <- c(msgs, paste0("Estimated mark variogram time ~ ", fmt_time(est$time_mark_s), "."))
      }
      if (!isTRUE(plan$binned) && plan$n_matched > 12000L) {
        warns <- c(warns, "More than 12,000 cells without binning is not allowed. Tick 'Average into a spatial grid' (e.g. 50 x 50) or choose a zoom/smaller image.")
      }
      if (isTRUE(plan$binned) && plan$x.cuts * plan$y.cuts > 10000L) {
        warns <- c(warns, "The grid has more than 10,000 bins. Use a coarser grid (e.g. 50 x 50).")
      }
      if (is.finite(est$mem_expr_gb) && est$mem_expr_gb > 2) {
        warns <- c(warns, "The dense expression matrix is above the 2 GB limit. Reduce the number of features or choose a smaller/zoom image.")
      }
    }
    if (!isTRUE(plan$deps$ok)) warns <- c(warns, plan$deps$message)
    if (length(plan$missing)) {
      msgs <- c(msgs, paste0("Features not in the layer (will be skipped): ",
                             paste(utils::head(plan$missing, 8), collapse = ", "),
                             if (length(plan$missing) > 8) " ..." else ""))
    }
    if (length(plan$feature_note)) msgs <- c(msgs, plan$feature_note)
    div(
      if (length(msgs)) {
        div(class = "se-hint", lapply(unique(msgs), function(x) tags$div(x)))
      } else NULL,
      if (length(warns)) {
        div(class = "se-note-box",
            style = "margin-top: 6px; background: #FFFBEB; border-color: #FDE68A;",
            lapply(unique(warns), function(x)
              p(x, class = "se-note-text", style = "color: #92400E;")))
      } else NULL
    )
  })

  observeEvent(input$SpatialVFRun, {
    if (verbose) { message("SeuratExplorer: preparing SpatialVFRun...") }
    plan <- spatial_vf_plan()
    if (is.null(plan)) return(invisible(NULL))
    if (!is.null(plan$error)) {
      show_error("Cannot run spatially variable features", plan$error)
      return(invisible(NULL))
    }
    if (!is.null(plan$coords_error)) {
      show_error("Cannot read image coordinates", plan$coords_error)
      return(invisible(NULL))
    }
    if (!is.null(plan$feature_error)) {
      show_error("Choose features to test", plan$feature_error)
      return(invisible(NULL))
    }
    if (!isTRUE(plan$deps$ok)) {
      show_error("Method dependencies are missing", plan$deps$message)
      return(invisible(NULL))
    }
    if (!length(plan$features)) {
      show_error("Choose features to test", "No valid features were selected.")
      return(invisible(NULL))
    }
    wait_modal("Finding spatially variable features",
               detail = sprintf("Testing %s feature(s) on %s image cell(s)%s. This can take several minutes for large images; keep this tab open.",
                                format(length(plan$features), big.mark = ","),
                                format(plan$n_matched, big.mark = ","),
                                if (isTRUE(plan$binned)) sprintf(" (grid %d x %d)", plan$x.cuts, plan$y.cuts) else ""),
               note = "The computation runs on a local copy; the loaded object is not modified.")
    res <- tryCatch(
      spatial_svf_run(data$obj, image = plan$image, assay = plan$assay,
                      layer = plan$layer, features = plan$features,
                      method = plan$method, r.metric = plan$r_metric,
                      x.cuts = plan$x.cuts, y.cuts = plan$y.cuts,
                      nfeatures = plan$nfeatures, verbose = FALSE),
      error = function(e) list(error = paste0("Unexpected error: ", conditionMessage(e)))
    )
    removeModal()
    if (!is.null(res$error)) {
      show_error("Spatially variable features failed", res$error)
      return(invisible(NULL))
    }
    SpatialVF$table <- res$table
    meta <- res
    meta$table <- NULL
    SpatialVF$meta <- meta
    SpatialVF$run_info <- run_info_line(
      paste0("Spatially variable features (", spatial_vf_method_label(res$params$method), ")"),
      paste0(format(nrow(res$table), big.mark = ","), " features ranked"),
      paste0("assay: ", res$params$assay, " | layer: ", res$params$layer,
             " | image: ", res$params$image),
      paste0("cells: ", format(res$n_cells, big.mark = ","),
             if (!is.null(res$n_bins)) paste0(" -> grid bins: ", format(res$n_bins, big.mark = ",")) else NULL),
      if (identical(res$params$method, "markvariogram")) paste0("r.metric: ", res$params$r.metric) else NULL,
      paste0("runtime: ", round(res$elapsed, 1), " s"),
      obj = data$obj
    )
    updateTabsetPanel(session, "DegsResultTabs", selected = "spatial_vf")
  })

  spatial_vf_column_dict <- function() {
    r <- SpatialVF$meta$params$r.metric
    r_lab <- if (!is.null(r) && length(r) == 1L && is.finite(r)) {
      paste0("r.metric.", r)
    } else "r.metric"
    data.frame(
      column = c("gene", "rank", "spatially.variable", "r.metric",
                 "MoransI_observed", "MoransI_p_value"),
      label = c("Feature", "Rank", "Spatially variable", "r.metric",
                "Moran's I", "p-value"),
      help = c("Feature symbol or name",
               "Rank among tested features (1 = most spatially patterned)",
               "Marked as spatially variable (top N flagged)",
               "Mark variogram r.metric value (lower = more spatially patterned)",
               "Observed Moran's I spatial autocorrelation",
               "p-value of Moran's I"),
      full = c(
        "Feature (gene) name from the selected assay layer.",
        "Rank of the feature among the features tested in this run; 1 is the most spatially patterned. For mark variogram lower r.metric ranks first; for Moran's I smaller p-value then larger |Moran's I| ranks first.",
        paste0("TRUE for the top N ranked features (the 'Flag top N features as spatially variable' setting). ",
               "All scored features still appear in the table with their rank."),
        paste0("Mark variogram r.metric value read at r = ", r_lab,
               " (image coordinate units). Lower values indicate stronger spatial patterning."),
        "Observed global Moran's I spatial autocorrelation statistic.",
        "p-value from the Moran's I test (smaller values indicate stronger evidence of spatial autocorrelation)."
      ),
      stringsAsFactors = FALSE
    )
  }

  register_result("spatial_vf", function() SpatialVF$table,
                  function() SpatialVF$run_info,
                  spatial_vf_column_dict, "SpatiallyVariableFeatures",
                  get_raw = function() SpatialVF$table,
                  empty_title = "No spatially variable features",
                  empty_text = "No feature could be scored across the image cells in the selected layer.",
                  empty_hint = "Choose another assay/layer, check that the selected features are expressed, or enter other features.")

  output$ExternalLinks_spatial_vf.UI <- renderUI({
    external_links_ui(gene_of(SpatialVF$table, input$dataset_spatial_vf_rows_selected),
                      if (is.null(input$spatial_vf_species)) "human" else input$spatial_vf_species,
                      if (is.null(input$spatial_vf_featuretype)) "Symbol" else input$spatial_vf_featuretype)
  })

  output$SpatialVFNotes.UI <- renderUI({
    meta <- SpatialVF$meta
    if (is.null(meta)) return(NULL)
    msgs <- character(0)
    msgs <- c(msgs, paste0(
      "Computed on a local copy of the assay; the loaded object (metadata, assay feature columns and commands) was not modified."))
    if (isTRUE(meta$params$binned)) {
      msgs <- c(msgs, sprintf(
        "Expression was averaged into a %d x %d spatial grid before scoring (%s cells -> %s occupied bins). The ranking is at grid-bin resolution.",
        meta$params$x.cuts, meta$params$y.cuts,
        format(meta$n_cells, big.mark = ","), format(meta$n_bins, big.mark = ",")))
    }
    if (!is.null(meta$requested) && meta$requested > meta$computed) {
      msgs <- c(msgs, sprintf("%s of %s requested features were scored; the rest were constant across cells or could not be scored.",
                              format(meta$computed, big.mark = ","),
                              format(meta$requested, big.mark = ",")))
    }
    if (length(meta$dropped)) {
      msgs <- c(msgs, paste0("Unscored features: ",
                             paste(utils::head(meta$dropped, 12), collapse = ", "),
                             if (length(meta$dropped) > 12) paste0(" ... (+", length(meta$dropped) - 12, " more)") else ""))
    }
    if (length(meta$missing)) {
      msgs <- c(msgs, paste0("Not found in layer: ",
                             paste(utils::head(meta$missing, 12), collapse = ", "),
                             if (length(meta$missing) > 12) paste0(" ... (+", length(meta$missing) - 12, " more)") else ""))
    }
    if (length(meta$warnings)) {
      msgs <- c(msgs, paste0("Seurat notes: ", paste(unique(meta$warnings), collapse = "; ")))
    }
    div(style = paste0("margin: 0 0 12px 0; padding: 10px 12px; background: #EFF6FF;",
                       " border: 1px solid #BFDBFE; border-radius: 6px;"),
        div(style = "font-weight: 600; color: #1E40AF; margin-bottom: 4px;",
            icon("circle-info"), " Notes for this run"),
        tags$ul(style = "margin: 0 0 0 18px; padding: 0; color: #1E3A8A;",
                lapply(msgs, function(m) tags$li(m))))
  })

  # Clusters that Seurat skipped, and any cluster whose test failed: reported
  # above the table instead of failing the whole run.
  output$conserved_warnings <- renderUI({
    msgs <- Conserved$warnings
    if (is.null(msgs) || length(msgs) == 0) return(NULL)
    div(style = paste0("margin: 0 0 12px 0; padding: 10px 12px; background: #FFFBEB;",
                       " border: 1px solid #FDE68A; border-radius: 6px;"),
        div(style = "font-weight: 600; color: #92400E; margin-bottom: 4px;",
            icon("circle-info"), " Notes for this run"),
        tags$ul(style = "margin: 0 0 0 18px; padding: 0; color: #92400E;",
                lapply(utils::head(msgs, 40), function(m) tags$li(m))),
        if (length(msgs) > 40) {
          div(style = "color: #92400E;", paste0("... and ", length(msgs) - 40, " more"))
        })
  })

  # The table can show a per-gene summary; the download always holds every
  # condition, because DataTables export only the visible columns.
  # The table has its own CSV button, and DataTables exports exactly what is
  # shown; that is already the whole matrix unless the summary view replaced it.
  # So the extra button only appears in that case, instead of duplicating.
  output$ConservedDownload.UI <- renderUI({
    if (!isTRUE(input$ConservedSummaryOnly) || length(Conserved$groups) <= 4) return(NULL)
    div(style = "text-align: right; margin: -6px 0 8px 0;",
        downloadButton("ConservedDownload", "Download full table (CSV)",
                       class = "btn-action"))
  })

  output$ConservedDownload <- downloadHandler(
    filename = function() paste0("conserved-markers-", format(Sys.time(), "%Y%m%d-%H%M%S"), ".csv"),
    content = function(file) {
      degs <- Conserved$degs
      req(degs)
      utils::write.csv(degs, file, row.names = FALSE, fileEncoding = "UTF-8")
    })

  ################################ Top genes analysis
  TopGenes <- reactiveValues(topgenes = NULL, topgenes_ready = FALSE, run_info = NULL)

  output$TopGenes_ready <- reactive({
    return(TopGenes$topgenes_ready)
  })

  outputOptions(output, 'TopGenes_ready', suspendWhenHidden=FALSE)

  # define Cluster Annotation choice
  output$TopGenesSelectedClusters.UI <- renderUI({
    req(input$TopGenesClusterResolution)
    if(verbose){message("SeuratExplorer: preparing TopGenesSelectedClusters.UI...")}
    shinyWidgets::pickerInput(inputId = "TopGenesSelectedClusters",
                              label = "Subset cells:",
                              choices = levels(data$obj@meta.data[,input$TopGenesClusterResolution]),
                              selected = levels(data$obj@meta.data[,input$TopGenesClusterResolution]),
                              options = shinyWidgets::pickerOptions(actionsBox = TRUE,
                                                                    size = 10,
                                                                    selectedTextFormat = "count > 3"),
                              multiple = TRUE)
  })

  observeEvent(input$TopGenesAnalysis, {
    if(verbose){message("SeuratExplorer: preparing TopGenesAnalysis...")}
    wait_modal("Calculating Top Genes at Cell Level",
               detail = "Please wait, this usually takes a few minutes.",
               note = "Cancel stops the run after the current batch of cells.",
               progress_id = "topgenes_progress",
               cancel_id = "TopGenesCancel")

    prefix_ok <- tryCatch({
      cds <- data$obj
      Idents(cds) <- input$TopGenesClusterResolution
      cds <- subset_Seurat(cds, idents = input$TopGenesSelectedClusters)
      counts.expr <- get_counts_matrix(cds, input$TopGenesAssay)
      TRUE
    }, error = function(e) {
      removeModal()
      show_error("Top genes analysis failed", conditionMessage(e))
      FALSE
    })
    if (!isTRUE(prefix_ok)) return()
    # later() callbacks are NOT reactive contexts: every input used by the
    # chunked loop (including the provenance line) must be captured here.
    tg_assay <- input$TopGenesAssay
    # Provenance values, resolved now: data$obj cannot be read from a later().
    tg_dataset <- dataset_label(cds)
    tg_assay_label <- assay_label(tg_assay, cds)
    cutoff <- input$TopGenesTopPercent / 100
    group_by <- if (input$TopGenesClusterLevel) input$TopGenesClusterResolution else NULL

    cell_names <- colnames(cds)
    if (is.null(group_by)) {
      cells_by_group <- list(AllSelectedCells = cell_names)
    } else {
      g <- as.character(cds@meta.data[[group_by]])
      lev <- unique(g[!is.na(g)])
      cells_by_group <- lapply(lev, function(x) cell_names[!is.na(g) & g == x])
      names(cells_by_group) <- lev
    }
    # same minimum-size rule as top_genes()
    cells_by_group <- cells_by_group[vapply(cells_by_group, length, integer(1)) >= 3]

    block_size <- 1500L
    tasks <- list()
    for (nm in names(cells_by_group)) {
      cells <- cells_by_group[[nm]]
      starts <- seq.int(1L, length(cells), by = block_size)
      for (s in starts) {
        tasks[[length(tasks) + 1L]] <- list(
          group = nm,
          cells = cells[s:min(s + block_size - 1L, length(cells))]
        )
      }
    }

    long_task_state$cancelled <- FALSE
    my_seq <- long_task_state$seq + 1L
    long_task_state$seq <- my_seq
    collected <- list()
    out_rows <- list()
    current_group <- NULL
    ti <- 0L

    flush_group <- function() {
      if (is.null(current_group)) return(invisible(NULL))
      out_rows[[current_group]] <<- top_genes_aggregate(
        gene_list = collected[[current_group]],
        expr_mat = counts.expr[, cells_by_group[[current_group]], drop = FALSE],
        celltype = current_group
      )
      invisible(NULL)
    }

    finish_topgene_cells <- function() {
      removeModal()
      res <- if (length(out_rows) == 0) data.frame() else do.call(rbind, out_rows)
      if (nrow(res) > 0) rownames(res) <- NULL
      TopGenes$topgenes <- res
      if (nrow(res) > 0) {
        TopGenes$run_info <- run_info_line(
          "Top genes by cell",
          paste(nrow(res), "genes"),
          paste("UMI cutoff:", paste0(round(cutoff * 100, 2), "%")),
          paste("groups:", length(cells_by_group)),
          paste("assay:", tg_assay_label),
          dataset = tg_dataset)
        TopGenes$topgenes_ready <- TRUE
        showNotification(  ui = tagList(
          icon("check-circle", style = "color: #047857; margin-right: 5px;"),
          "Top genes ready."
        ), type = "message", duration = 5)
      } else {
        showModal(modalDialog(
          title = tagList(icon("exclamation-triangle"), "No results"),
          tags$div(
            tags$p("No gene was found in the selected cells."),
            tags$small(style = "color: #5C636A;", "Lower the UMI cutoff, or include more cells under Subset cells.")
          ),
          footer = modalButton("OK"),
          easyClose = TRUE,
          size = "m"
        ))
      }
      invisible(NULL)
    }

    step_body <- function() {
      if (!identical(long_task_state$seq, my_seq)) return(invisible(NULL))
      if (long_task_state$cancelled) {
        removeModal()
        showNotification(ui = tagList(icon("ban", style = "margin-right: 5px;"),
                                      "Top genes cancelled."),
                         type = "warning", duration = 5)
        return(invisible(NULL))
      }
      ti <<- ti + 1L
      if (ti > length(tasks)) {
        flush_group()
        finish_topgene_cells()
        return(invisible(NULL))
      }
      tk <- tasks[[ti]]
      if (!identical(tk$group, current_group)) {
        flush_group()
        current_group <<- tk$group
        collected[[current_group]] <<- list()
      }
      collected[[current_group]] <<- c(collected[[current_group]],
                                       top_genes_cell_block(counts.expr, cutoff, tk$cells))

      pct <- round(ti / length(tasks) * 100)
      updateProgressBar(session, id = "topgenes_progress", value = pct, total = 100)
      shinyjs::html(id = "topgenes_progress_text",
                    html = paste0("Group: ", tk$group, " - ", pct, "%"))
      later::later(step, 0)
    }
    step <- function() shiny::withReactiveDomain(session, step_body())

    later::later(step, 0)
  })

  observeEvent(input$TopAccumulatedGenesAnalysis, {
    if(verbose){message("SeuratExplorer: preparing TopAccumulatedGenesAnalysis...")}
    wait_modal("Calculating Accumulated Top Genes",
               detail = "Please wait, this usually takes a few minutes.",
               note = "Cancel stops the run after the current group has finished.",
               progress_id = "topgenes_acc_progress",
               cancel_id = "TopGenesCancel")

    prefix_ok <- tryCatch({
      cds <- data$obj
      Idents(cds) <- input$TopGenesClusterResolution
      cds <- subset_Seurat(cds, idents = input$TopGenesSelectedClusters)
      counts.expr <- get_counts_matrix(cds, input$TopGenesAssay)
      TRUE
    }, error = function(e) {
      removeModal()
      show_error("Accumulated top genes failed", conditionMessage(e))
      FALSE
    })
    if (!isTRUE(prefix_ok)) return()
    # captured for the later() callbacks, see the note in TopGenesAnalysis()
    tg_assay <- input$TopGenesAssay
    # Provenance values, resolved now: data$obj cannot be read from a later().
    tg_dataset <- dataset_label(cds)
    tg_assay_label <- assay_label(tg_assay, cds)
    group_by <- if (input$TopGenesClusterLevel) input$TopGenesClusterResolution else NULL

    cell_names <- colnames(cds)
    if (is.null(group_by)) {
      cells_by_group <- list(AllSelectedCells = cell_names)
    } else {
      g <- as.character(cds@meta.data[[group_by]])
      lev <- unique(g[!is.na(g)])
      cells_by_group <- lapply(lev, function(x) cell_names[!is.na(g) & g == x])
      names(cells_by_group) <- lev
    }
    cells_by_group <- cells_by_group[vapply(cells_by_group, length, integer(1)) >= 3]

    long_task_state$cancelled <- FALSE
    my_seq <- long_task_state$seq + 1L
    long_task_state$seq <- my_seq
    top_n <- input$TopGenesTopN
    out_rows <- list()
    gi <- 0L

    finish_topgene_acc <- function() {
      removeModal()
      res <- if (length(out_rows) == 0) data.frame() else do.call(rbind, out_rows)
      if (nrow(res) > 0) rownames(res) <- NULL
      TopGenes$topgenes <- res
      if (nrow(res) > 0) {
        TopGenes$run_info <- run_info_line(
          "Accumulated top genes",
          paste(nrow(res), "genes"),
          paste("top n:", top_n),
          paste("groups:", length(cells_by_group)),
          paste("assay:", tg_assay_label),
          dataset = tg_dataset)
        TopGenes$topgenes_ready <- TRUE
        showNotification(  ui = tagList(
          icon("check-circle", style = "color: #047857; margin-right: 5px;"),
          "Accumulated top genes ready."
        ), type = "message", duration = 5)
      } else {
        showModal(modalDialog(
          title = tagList(icon("exclamation-triangle"), "No results"),
          tags$div(
            tags$p("No gene was found in the selected cells."),
            tags$small(style = "color: #5C636A;", "Include more cells under Subset cells; groups with fewer than three cells are skipped.")
          ),
          footer = modalButton("OK"),
          easyClose = TRUE,
          size = "m"
        ))
      }
      invisible(NULL)
    }

    step_body <- function() {
      if (!identical(long_task_state$seq, my_seq)) return(invisible(NULL))
      if (long_task_state$cancelled) {
        removeModal()
        showNotification(ui = tagList(icon("ban", style = "margin-right: 5px;"),
                                      "Top genes cancelled."),
                         type = "warning", duration = 5)
        return(invisible(NULL))
      }
      gi <<- gi + 1L
      if (gi > length(cells_by_group)) {
        finish_topgene_acc()
        return(invisible(NULL))
      }
      nm <- names(cells_by_group)[gi]
      out_rows[[nm]] <<- top_accumulated_genes_core(
        expr_mat = counts.expr[, cells_by_group[[nm]], drop = FALSE],
        top_n = top_n,
        celltype = nm
      )
      pct <- round(gi / length(cells_by_group) * 100)
      updateProgressBar(session, id = "topgenes_acc_progress", value = pct, total = 100)
      shinyjs::html(id = "topgenes_acc_progress_text",
                    html = paste0("Group: ", nm, " - ", pct, "%"))
      later::later(step, 0)
    }
    step <- function() shiny::withReactiveDomain(session, step_body())

    later::later(step, 0)
  })

  output$topgenes_run_info <- renderUI({
    run_info_ui(TopGenes$run_info)
  })

  # Collapsible column guide above the Top Genes table.
  output$topgenes_colguide <- renderUI({
    column_guide_ui(TopGenes$topgenes, top_genes_column_dict())
  })

  output$dataset_topgenes <-  DT::renderDT(server=FALSE,{
    req(TopGenes$topgenes)
    if(verbose){message("SeuratExplorer: preparing topgenes...")}
    df <- TopGenes$topgenes
    # Readable headers and hover explanations come from the shared dictionary;
    # columns that are not in it fall back to their raw name.
    col_art <- dt_column_artifacts(df, top_genes_column_dict())
    # Show data
    # scrollX splits the table into a separate header table and body table; their
    # column widths can drift apart after sorting (header cells end up sized from
    # the header text, body cells from the data). Keep a single <table> instead, so
    # header and body share one layout and cannot become misaligned.
    # Counts and percentages read best right-aligned so digits line up.
    num_targets <- match(intersect(c("total.cells", "total.pos.cells", "total.UMI.pct",
                                     "cut.Cells", "cut.pct.mean", "cut.pct.median",
                                     "MeanUMICounts", "PCT"),
                                   names(df)), names(df)) - 1L
    dt <- DT::datatable(df, extensions = 'Buttons',
                  colnames = col_art$labels,
                  options = list(scrollX = FALSE,
                                 paging = TRUE, searching = TRUE,
                                 autoWidth = TRUE,
                                 ordering = TRUE, dom = 'Bfrtip',
                                 columnDefs = list(list(className = "dt-right",
                                                        targets = num_targets)),
                                 headerCallback = col_art$header_callback,
                                 buttons = list('copy',
                                                list(extend = 'csv', title = "top-features"),
                                                list(extend = 'excel', title = "top-features"))))
    # Values are stored as 0-1 fractions; show them as percentages. The exported
    # CSV/Excel keep the raw values because the export reads the underlying data.
    pct_cols <- intersect(c("total.UMI.pct", "cut.pct.mean", "cut.pct.median", "PCT"), names(df))
    if (length(pct_cols) > 0) {
      dt <- DT::formatPercentage(dt, pct_cols, digits = 2)
    }
    # Mean UMI counts are stored with four decimals; the table shows three.
    dt <- dt_round_plain(dt, df, c("MeanUMICounts"))
    dt
  })

  ################################ Feature Summary
  FeatureSummary <- reactiveValues(summary = NULL, summary_ready = FALSE, run_info = NULL)

  output$FeatureSummary_ready <- reactive({
    return(FeatureSummary$summary_ready)
  })

  outputOptions(output, 'FeatureSummary_ready', suspendWhenHidden=FALSE)

  # define Cluster Annotation choice
  output$FeatureSummarySelectedClusters.UI <- renderUI({
    req(input$FeatureSummaryClusterResolution)
    if(verbose){message("SeuratExplorer: preparing FeatureSummarySelectedClusters.UI...")}
    shinyWidgets::pickerInput(inputId = "FeatureSummarySelectedClusters", label = "Subset cells:",
                              choices = levels(data$obj@meta.data[,input$FeatureSummaryClusterResolution]),
                              selected = levels(data$obj@meta.data[,input$FeatureSummaryClusterResolution]),
                              options = shinyWidgets::pickerOptions(actionsBox = TRUE,
                                                                    size = 10,
                                                                    selectedTextFormat = "count > 3"),
                              multiple = TRUE)
  })

  observeEvent(input$FeatureSummaryAnalysis, {
    if(verbose){message("SeuratExplorer: preparing FeatureSummaryAnalysis...")}
    if(is.na(input$FeatureSummarySymbol)){
      GeneRevised <- NA
    }else{
      GeneRevised <- CheckGene(InputGene = input$FeatureSummarySymbol,
                               GeneLibrary =  rownames(data$obj[[input$FeatureSummaryAssay]]))
    }
    if (any(is.na(GeneRevised))) {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Check the gene symbols"),
        tags$div(
          tags$p(check_genes_error),
          tags$small(style = "color: #5C636A;", "Only genes present in the selected assay can be used.")
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
    }else{
      wait_modal("Summarizing Features",
                 detail = "Please wait, summarizing features usually takes a few minutes.")
      on.exit(removeModal(), add = TRUE)   # never leave the wait modal behind
      compute_ok <- tryCatch({
        cds <- data$obj
        Idents(cds) <- input$FeatureSummaryClusterResolution
        cds <- subset_Seurat(cds, idents = input$FeatureSummarySelectedClusters)
        if (input$FeatureSummaryClusterLevel) {
          FeatureSummary$summary <- summary_features(SeuratObj = cds,
                                                     features = GeneRevised,
                                                     group.by = input$FeatureSummaryClusterResolution,
                                                     assay = input$FeatureSummaryAssay)
        }else{
          FeatureSummary$summary <- summary_features(SeuratObj = cds,
                                                     features = GeneRevised,
                                                     group.by = NULL,
                                                     assay = input$FeatureSummaryAssay)
        }
        TRUE
      }, error = function(e) {
        show_error("Feature summary failed", conditionMessage(e))
      })
      if (!isTRUE(compute_ok)) return()
      removeModal()
      FeatureSummary$run_info <- run_info_line(
        "Feature summary",
        paste(nrow(FeatureSummary$summary), "rows"),
        paste(length(GeneRevised), "features"),
        paste("group by:", if (isTRUE(input$FeatureSummaryClusterLevel)) {
          input$FeatureSummaryClusterResolution
        } else {
          "all cells"
        }),
        paste("assay:", assay_label(input$FeatureSummaryAssay, data$obj)),
        obj = data$obj)
      FeatureSummary$summary_ready <- TRUE
      showNotification(  ui = tagList(
        icon("check-circle", style = "color: #047857; margin-right: 5px;"),
        "Feature summary ready.",
      ), type = "message", duration = 5)
    }
  })

  output$featuresummary_run_info <- renderUI({
    run_info_ui(FeatureSummary$run_info)
  })

  output$featuresummary_colguide <- renderUI({
    column_guide_ui(FeatureSummary$summary, feature_summary_column_dict())
  })

  output$dataset_featuresummary <-  DT::renderDT(server=FALSE,{
    req(FeatureSummary$summary)
    if(verbose){message("SeuratExplorer: preparing dataset_featuresummary...")}
    df <- FeatureSummary$summary
    col_art <- dt_column_artifacts(df, feature_summary_column_dict())
    # Counts and expression values read best right-aligned.
    num_targets <- match(intersect(c("TotalCells", "PCT", "Expr.mean", "Expr.median"),
                                   names(df)), names(df)) - 1L
    # Show data
    dt <- DT::datatable(df, extensions = 'Buttons',
                  rownames = FALSE,
                  colnames = col_art$labels,
                  # A single <table> (no scrollX): the header and body share one
                  # layout, so they cannot drift apart after sorting.
                  options = list(scrollX = FALSE,
                                 # lengthMenu = c(5,10,15),
                                 paging = TRUE,
                                 searching = TRUE,
                                 autoWidth = TRUE,
                                 ordering = TRUE,
                                 dom = 'Bfrtip',
                                 columnDefs = list(list(className = "dt-right",
                                                        targets = num_targets)),
                                 headerCallback = col_art$header_callback,
                                 buttons = list('copy',
                                                list(extend = 'csv', title = "feature-summary"),
                                                list(extend = 'excel', title = "feature-summary"))))
    # PCT, mean and median expression are stored with four decimals; show three.
    dt_round_plain(dt, df, c("PCT", "Expr.mean", "Expr.median"))
  })

  ################################ Feature Correlation
  FeatureCorrelation <- reactiveValues(summary = NULL, summary_ready = FALSE, run_info = NULL)

  output$FeatureCorrelation_ready <- reactive({
    return(FeatureCorrelation$summary_ready)
  })

  outputOptions(output, 'FeatureCorrelation_ready', suspendWhenHidden=FALSE)

  # define the idents used
  output$FeatureCorrelationIdentsSelected.UI <- renderUI({
    req(input$FeatureCorrelationClusterResolution)
    if(verbose){message("SeuratExplorer: preparing FeatureCorrelationIdentsSelected.UI...")}
    shinyWidgets::pickerInput(inputId = "FeatureCorrelationIdentsSelected", label = "Clusters Used:",
                              choices = levels(data$obj@meta.data[,input$FeatureCorrelationClusterResolution]),
                              selected = levels(data$obj@meta.data[,input$FeatureCorrelationClusterResolution]),
                              options = shinyWidgets::pickerOptions(actionsBox = TRUE,
                                                                    size = 10,
                                                                    selectedTextFormat = "count > 3"),
                              multiple = TRUE)
  })



  observeEvent(input$TopCorrelationAnalysis, {
    if(verbose){message("SeuratExplorer: preparing TopCorrelationAnalysis...")}
    cor_method   <- input$correlationmethod
    cor_assay    <- input$FeatureCorrelationAssay
    cor_res_col  <- input$FeatureCorrelationClusterResolution
    cor_idents   <- input$FeatureCorrelationIdentsSelected

    wait_modal("Calculating Top Correlations",
               detail = "Calculating top correlated gene pairs, which usually takes longer...",
               note = "Cancel stops the run after the current block of genes.",
               progress_id = "topcor_progress",
               cancel_id = "TopCorrelationCancel")

    prefix_ok <- tryCatch({
      cds <- data$obj
      Seurat::Idents(cds) <- cor_res_col
      cds <- subset_Seurat(cds, idents = cor_idents)

      normalized.expr <- get_data_matrix(cds, cor_assay)
      gene_means <- rowMeans(normalized.expr)
      normalized.expr <- normalized.expr[gene_means > 0.1, , drop = FALSE]
      TRUE
    }, error = function(e) {
      removeModal()
      show_error("Top correlation analysis failed", conditionMessage(e))
      FALSE
    })
    if (!isTRUE(prefix_ok)) return()
    # Provenance values, resolved now: finish_topcor() runs from a later()
    # callback, where reactive values such as data$obj cannot be read.
    cor_dataset <- dataset_label(cds)
    cor_assay_label <- assay_label(cor_assay, cds)

    if (nrow(normalized.expr) < 2) {
      removeModal()
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Not enough genes"),
        tags$div(
          tags$p("Too few expressed genes remain for a correlation analysis."),
          tags$small(style = "color: #5C636A;", "Genes with mean expression <= 0.1 are removed before the analysis.")
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
    } else {
      # Keep this sparse: the blocked correlation path never needs a dense
      # cells x genes matrix (see pearson_block_cor()).
      expr_t <- if (inherits(normalized.expr, "Matrix")) Matrix::t(normalized.expr) else t(normalized.expr)
      normalized.expr <- NULL
      n_genes <- ncol(expr_t)
      # Top N comes from the UI; fall back to 1000 when the input is not ready.
      keep_n <- input$correlationTopN
      if (is.null(keep_n) || length(keep_n) != 1 || !is.finite(keep_n)) keep_n <- 1000L
      keep_n <- as.integer(max(10, min(keep_n, 100000)))
      block_size <- max(50L, ceiling(n_genes / 40))
      blocks <- split(seq_len(n_genes), ceiling(seq_len(n_genes) / block_size))

      long_task_state$cancelled <- FALSE
      my_seq <- long_task_state$seq + 1L
      long_task_state$seq <- my_seq
      parts <- vector("list", length(blocks))
      bi <- 0L

      finish_topcor <- function() {
        removeModal()
        res <- finalize_top_correlations(parts, top = keep_n)
        FeatureCorrelation$summary <- res
        if (nrow(res) > 0) {
          FeatureCorrelation$run_info <- run_info_line(
            "Top correlated pairs",
            paste(nrow(res), "pairs"),
            paste("method:", cor_method),
            paste("top:", keep_n),
            paste("assay:", cor_assay_label),
            dataset = cor_dataset)
          FeatureCorrelation$summary_ready <- TRUE
          showNotification(  ui = tagList(
            icon("check-circle", style = "color: #047857; margin-right: 5px;"),
            "Top correlations ready."
          ), type = "message", duration = 5)
        } else {
          showModal(modalDialog(
            title = tagList(icon("exclamation-triangle"), "No results"),
            tags$div(
              tags$p("No gene pair passed the expression filter."),
              tags$small(style = "color: #5C636A;", "Only genes with mean expression above 0.1 are tested; widen the cell selection or pick another assay.")
            ),
            footer = modalButton("OK"),
            easyClose = TRUE,
            size = "m"
          ))
        }
        invisible(NULL)
      }

      step_body <- function() {
        if (!identical(long_task_state$seq, my_seq)) return(invisible(NULL))
        if (long_task_state$cancelled) {
          removeModal()
          showNotification(ui = tagList(icon("ban", style = "margin-right: 5px;"),
                                        "Top correlation cancelled."),
                           type = "warning", duration = 5)
          return(invisible(NULL))
        }
        bi <<- bi + 1L
        if (bi > length(blocks)) {
          finish_topcor()
          return(invisible(NULL))
        }
        idx <- blocks[[bi]]
        out <- tryCatch(
          calculate_top_correlations_block(expr_t, min(idx), max(idx),
                                           method = cor_method, keep = keep_n),
          error = function(e) e
        )
        if (inherits(out, "error")) {
          removeModal()
          showModal(modalDialog(
            title = tagList(icon("exclamation-triangle"), "Calculation failed"),
            tags$div(
              tags$p("Correlation calculation failed:"),
              tags$pre(style = "color: #B42318; white-space: pre-wrap;", out$message)
            ),
            footer = modalButton("OK"),
            easyClose = TRUE,
            size = "l"
          ))
          return(invisible(NULL))
        }
        parts[[bi]] <<- out
        pct <- round(bi / length(blocks) * 100)
        updateProgressBar(session, id = "topcor_progress", value = pct, total = 100)
        shinyjs::html(id = "topcor_progress_text",
                      html = paste0("Genes ", min(idx), "-", max(idx), " of ", n_genes,
                                    " (", pct, "%)"))
        later::later(step, 0)
      }
      step <- function() shiny::withReactiveDomain(session, step_body())

      later::later(step, 0)
    }
  })

  observeEvent(input$MostCorrelatedAnalysis, {
    if(verbose){message("SeuratExplorer: preparing MostCorrelatedAnalysis...")}
    feature.revised <- ReviseGene(Agene = trimws(input$MostCorrelatedAGene),
                                  GeneLibrary = rownames(data$obj[[input$FeatureCorrelationAssay]]))
    if(is.na(feature.revised)){
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Gene not found"),
        tags$div(
          tags$p("That gene is not in the selected assay."),
          tags$small(style = "color: #5C636A;", "Check the spelling; gene symbols are case-insensitive.")
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
    }else{
      wait_modal("Calculating Correlations",
                 detail = "Calculating the genes most correlated with the input gene, which usually takes longer...",
                 note = "This step runs in one pass and cannot be cancelled.")
      on.exit(removeModal(), add = TRUE)   # never leave the wait modal behind
      compute_ok <- tryCatch({
        cds <- data$obj
        Seurat::Idents(cds) <- input$FeatureCorrelationClusterResolution
        cds <- subset_Seurat(cds, idents = input$FeatureCorrelationIdentsSelected)
        FeatureCorrelation$summary <- calculate_most_correlated(SeuratObj = cds,
                                                               feature = feature.revised,
                                                               method = input$correlationmethod,
                                                               assay = input$FeatureCorrelationAssay)
        TRUE
      }, error = function(e) {
        show_error("Correlation analysis failed", conditionMessage(e))
      })
      if (!isTRUE(compute_ok)) return()
      removeModal()
      if (nrow(FeatureCorrelation$summary) > 0) {
        FeatureCorrelation$run_info <- run_info_line(
          "Most correlated genes",
          paste(nrow(FeatureCorrelation$summary), "genes"),
          paste("feature:", feature.revised),
          paste("method:", input$correlationmethod),
          paste("assay:", assay_label(input$FeatureCorrelationAssay, data$obj)),
          obj = data$obj)
        FeatureCorrelation$summary_ready <- TRUE
        showNotification(  ui = tagList(
          icon("check-circle", style = "color: #047857; margin-right: 5px;"),
          "Most correlated genes ready."
        ), type = "message", duration = 5)
      }else{
        show_error("No results",
                   "No gene pair passed the expression filter.",
                   subtitle = "Only genes with mean expression above 0.1 are tested.",
                   size = "l")
      }
    }
  })

  observeEvent(input$calculatecorrelation, {
    if(verbose){message("SeuratExplorer: preparing calculatecorrelation...")}
    if(is.na(input$CorrelationGeneList)){
      GeneRevised <- NA
    }else{
      GeneRevised <- CheckGene(InputGene = input$CorrelationGeneList,
                               GeneLibrary =  rownames(data$obj[[input$FeatureCorrelationAssay]]))
    }
    if (any(is.na(GeneRevised))) {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Check the gene symbols"),
        tags$div(
          tags$p(check_genes_error),
          tags$small(style = "color: #5C636A;", "Only genes present in the selected assay can be used.")
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
    }else if(length(GeneRevised) < 2){
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Two genes needed"),
        tags$div(
          tags$p("Enter at least two genes."),
          tags$small(style = "color: #5C636A;", "A correlation needs two or more genes; one gene on its own has nothing to pair with.")
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
    }else{
      wait_modal("Calculating Correlations",
                 detail = "Calculating the correlation for the specified gene list...",
                 note = "This step runs in one pass and cannot be cancelled.")
      on.exit(removeModal(), add = TRUE)   # never leave the wait modal behind
      compute_ok <- tryCatch({
        cds <- data$obj
        Seurat::Idents(cds) <- input$FeatureCorrelationClusterResolution
        cds <- subset_Seurat(cds, idents = input$FeatureCorrelationIdentsSelected)
        FeatureCorrelation$summary <- calculate_correlation(SeuratObj = cds,
                                                           features = GeneRevised,
                                                           method = input$correlationmethod,
                                                           assay = input$FeatureCorrelationAssay)
        TRUE
      }, error = function(e) {
        show_error("Correlation analysis failed", conditionMessage(e))
      })
      if (!isTRUE(compute_ok)) return()
      removeModal()
      if (nrow(FeatureCorrelation$summary) > 0) {
        FeatureCorrelation$run_info <- run_info_line(
          "Correlation in a gene list",
          paste(nrow(FeatureCorrelation$summary), "pairs"),
          paste(length(GeneRevised), "genes"),
          paste("method:", input$correlationmethod),
          paste("assay:", assay_label(input$FeatureCorrelationAssay, data$obj)),
          obj = data$obj)
        FeatureCorrelation$summary_ready <- TRUE
        showNotification(  ui = tagList(
          icon("check-circle", style = "color: #047857; margin-right: 5px;"),
          "Gene correlation ready."
        ), type = "message", duration = 5)
      }else{
        showModal(modalDialog(
          title = tagList(icon("exclamation-triangle"), "Error"),
          tags$div(
            tags$p("No gene pairs found."),
            tags$small(style = "color: #5C636A;", "Some genes may have very low expression values.")
          ),
          footer = modalButton("OK"),
          easyClose = TRUE,
          size = "m"
        ))
      }
    }
  })

  output$correlation_run_info <- renderUI({
    run_info_ui(FeatureCorrelation$run_info)
  })

  output$dataset_correlation <-  DT::renderDT(server=FALSE,{
    req(FeatureCorrelation$summary)
    if(verbose){message("SeuratExplorer: preparing dataset_featuresummary...")}
    # Show data
    df <- FeatureCorrelation$summary
    num_targets <- match(intersect("correlation", names(df)), names(df)) - 1L
    dt <- DT::datatable(df, extensions = 'Buttons',
                  # A row click loads that gene pair into the scatter below.
                  selection = "single",
                  # A single <table> (no scrollX): the header and body share one
                  # layout, so they cannot drift apart after sorting.
                  options = list(scrollX = FALSE,
                                 paging = TRUE, searching = TRUE,
                                 autoWidth = TRUE,
                                 ordering = TRUE, dom = 'Bfrtip',
                                 columnDefs = list(list(className = "dt-right",
                                                        targets = num_targets)),
                                 buttons = list('copy',
                                                list(extend = 'csv', title = "feature-correlation"),
                                                list(extend = 'excel', title = "feature-correlation"))))
    # Correlation coefficients are stored with four decimals; show three.
    dt_round_plain(dt, df, c("correlation"))
  })

  # ---- Scatter of two features ---------------------------------------------
  # Closes the loop with the table above: a row click loads its gene pair here.
  # Only two columns are fetched, so this is a plain renderPlot - no wait modal,
  # no cancel button.
  #
  # "(none)" cannot be expressed by omitting group.by: Seurat falls back to
  # "ident" (group.by <- group.by %||% "ident"), which would colour the points by
  # the cells clusters. A single colour is built instead by collapsing the idents
  # of this render local copy and drawing with one fixed colour.
  scatter_single_colour <- "#6B7280"

  # The placeholder text is the only thing on an empty card, so it is wrapped to
  # two lines and set larger than the axis labels.
  featurescatter_message_plot <- function(text) {
    wrapped <- paste(strwrap(text, width = 42), collapse = "\n")
    ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0, y = 0, label = wrapped,
                        color = "#5C636A", size = 6, lineheight = 1.25) +
      ggplot2::theme_bw() +
      ggplot2::geom_blank() +
      ggplot2::theme(axis.title = ggplot2::element_blank(),
                     axis.text = ggplot2::element_blank(),
                     axis.ticks = ggplot2::element_blank(),
                     panel.grid = ggplot2::element_blank())
  }

  # Discrete metadata columns only: colouring by a continuous column would give
  # one colour per distinct value.
  output$FeatureScatterGroupBy.UI <- renderUI({
    req(data$obj)
    meta <- data$obj@meta.data
    ok <- vapply(meta, function(x) {
      if (!(is.character(x) || is.factor(x))) return(FALSE)
      n <- length(unique(as.character(x[!is.na(x)])))
      n >= 1 && n <= 60
    }, logical(1))
    cols <- names(meta)[ok]
    current  <- isolate(input$FeatureScatterGroupBy)
    fallback <- isolate(input$FeatureCorrelationClusterResolution)
    selected <- if (!is.null(current) && length(current) == 1 &&
                    as.character(current) %in% c("__none__", cols)) {
      as.character(current)
    } else if (!is.null(fallback) && fallback %in% cols) {
      fallback
    } else {
      "__none__"
    }
    selectInput("FeatureScatterGroupBy", "Colour by:",
                choices = c("(none)" = "__none__", stats::setNames(cols, cols)),
                selected = selected)
  })

  # A row click fills both boxes. Only the click writes here, so replacing the
  # table never overwrites a pair the user typed by hand.
  observeEvent(input$dataset_correlation_rows_selected, {
    sel <- input$dataset_correlation_rows_selected
    df  <- FeatureCorrelation$summary
    if (is.null(df) || length(sel) == 0 || !all(c("GeneA", "GeneB") %in% names(df))) return()
    i <- suppressWarnings(as.integer(sel[1]))
    if (is.na(i) || i < 1L || i > nrow(df)) return()
    updateTextInput(session, "FeatureScatterFeature1", value = as.character(df$GeneA[i]))
    updateTextInput(session, "FeatureScatterFeature2", value = as.character(df$GeneB[i]))
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  # A real loess curve through the same two columns the points show. Seurat own
  # `smooth` argument is not a curve: FeatureScatter draws a 2D density tile with
  # MASS::kde2d, which fails on ordinary scatters ("h must be a vector of length
  # 2") and leaves the plot unchanged. This layer replaces it.
  featurescatter_loess_layer <- function(x, y, groups = NULL) {
    keep <- is.finite(x) & is.finite(y)
    # loess needs a handful of points and some spread on both axes.
    if (sum(keep) < 20L) return(NULL)
    x <- x[keep]
    y <- y[keep]
    g <- if (is.null(groups)) NULL else groups[keep]
    if (length(unique(x)) < 5L || length(unique(y)) < 5L) return(NULL)
    # A loess fit over a six-figure point cloud costs seconds; a 20k thinning
    # draws the same curve and keeps the plot interactive.
    if (length(x) > 20000L) {
      take <- unique(round(seq(1, length(x), length.out = 20000L)))
      x <- x[take]
      y <- y[take]
      if (!is.null(g)) g <- g[take]
    }
    if (is.null(g)) {
      return(ggplot2::geom_smooth(
        data = data.frame(x = x, y = y),
        mapping = ggplot2::aes(x = x, y = y),
        method = "loess", formula = y ~ x, se = FALSE,
        colour = "#374151", linewidth = 0.7,
        inherit.aes = FALSE))
    }
    ggplot2::geom_smooth(
      data = data.frame(x = x, y = y, grp = g),
      mapping = ggplot2::aes(x = x, y = y, colour = grp, group = grp),
      method = "loess", formula = y ~ x, se = FALSE,
      linewidth = 0.6, show.legend = FALSE,
      inherit.aes = FALSE)
  }

  # Everything the scatter needs, with the reason when it cannot be drawn. Kept
  # out of renderPlot() so the plot and its PDF always come from one evaluation.
  featurescatter_state <- reactive({
    req(data$obj, input$FeatureCorrelationAssay)
    assay <- as.character(input$FeatureCorrelationAssay)[1]
    if (!assay %in% names(data$obj@assays)) {
      return(list(ok = FALSE,
                  msg = "That assay is no longer in the object; pick another one in Step 1."))
    }
    clean <- function(x) {
      if (is.null(x) || length(x) == 0) return("")
      x <- tryCatch(as.character(x)[1], error = function(e) NA_character_)
      if (is.na(x)) "" else trimws(x)
    }
    f1 <- clean(input$FeatureScatterFeature1)
    f2 <- clean(input$FeatureScatterFeature2)
    if (!nzchar(f1) || !nzchar(f2)) {
      return(list(ok = FALSE,
                  msg = "Type two features, or click a row in the correlation table above to load a pair."))
    }
    if (identical(f1, f2)) {
      return(list(ok = FALSE,
                  msg = paste0(f1, " against itself is a straight line; use two different features.")))
    }
    # Genes of the chosen assay plus the numeric metadata columns the rest of the
    # app already accepts; FetchData reads both.
    allowed <- c(rownames(data$obj[[assay]]), data$extra_qc_options)
    bad <- unique(c(f1, f2)[!c(f1, f2) %in% allowed])
    if (length(bad) > 0) {
      return(list(ok = FALSE,
                  msg = paste0("Not found in assay '", assay, "': ", paste(bad, collapse = ", "),
                               ". Check the spelling, or pick another assay in Step 1.")))
    }

    # Same cells as the table: same cluster column, same selection.
    cds <- data$obj
    res_col    <- input$FeatureCorrelationClusterResolution
    idents_sel <- input$FeatureCorrelationIdentsSelected
    if (!is.null(res_col) && length(res_col) == 1 && res_col %in% colnames(cds@meta.data) &&
        !is.null(idents_sel) && length(idents_sel) > 0) {
      cds <- tryCatch({
        Seurat::Idents(cds) <- res_col
        subset_Seurat(cds, idents = idents_sel)
      }, error = function(e) e)
      if (inherits(cds, "error")) {
        return(list(ok = FALSE,
                    msg = paste0("The selected clusters could not be applied: ", conditionMessage(cds))))
      }
      if (ncol(cds) == 0) {
        return(list(ok = FALSE, msg = "The selected clusters contain no cells."))
      }
    }

    grp <- input$FeatureScatterGroupBy
    sel_grp <- if (is.null(grp) || length(grp) == 0) "" else as.character(grp)[1]
    single <- !nzchar(sel_grp) || identical(sel_grp, "__none__")
    cols <- NULL
    group_by <- NULL
    if (single) {
      Seurat::Idents(cds) <- "All cells"
      cols <- scatter_single_colour
    } else {
      group_by <- sel_grp
      if (!group_by %in% colnames(cds@meta.data)) {
        return(list(ok = FALSE,
                    msg = paste0("Column '", group_by, "' is no longer in the metadata; pick another one.")))
      }
      # FeatureScatter re-factors the column itself, so the palette has to follow
      # factor() and not the stored level order: that keeps a custom cluster
      # colour on the same level.
      map <- get_cluster_color_map(data, group_by)
      if (!is.null(map)) {
        lv <- levels(factor(cds@meta.data[[group_by]]))
        cols <- unname(complete_cluster_colors(map, lv))
      }
    }

    pt <- suppressWarnings(as.numeric(input$FeatureScatterPointSize))
    if (length(pt) != 1 || !is.finite(pt) || pt <= 0) pt <- 1

    p <- tryCatch(
      Seurat::FeatureScatter(cds,
                             feature1 = f1, feature2 = f2,
                             group.by = group_by, cols = cols,
                             pt.size = pt,
                             # Not Seurat smooth: that is a 2D density tile whose
                             # bandwidth fails here. The checkbox adds a loess
                             # curve to the finished plot instead.
                             smooth = FALSE,
                             slot = "data",
                             # The built-in label is always Pearson at two decimals;
                             # the subtitle reports the method this page selected.
                             plot.cor = FALSE,
                             shuffle = TRUE, seed = 1),
      error = function(e) e)
    if (inherits(p, "error")) {
      return(list(ok = FALSE,
                  msg = paste0("This scatter cannot be drawn: ", conditionMessage(p))))
    }
    if (single) p <- p + Seurat::NoLegend()

    # Same cells, same assay, same method as the table, so the two numbers can be
    # compared directly.
    method <- if (identical(as.character(input$correlationmethod)[1], "spearman")) "spearman" else "pearson"
    fetched <- tryCatch(Seurat::FetchData(cds, vars = c(f1, f2), layer = "data"),
                        error = function(e) NULL)
    r_val <- NA_real_
    n_val <- 0L
    if (!is.null(fetched) && ncol(fetched) >= 2) {
      keep <- stats::complete.cases(fetched)
      n_val <- sum(keep)
      if (n_val >= 3L) {
        r_val <- suppressWarnings(stats::cor(fetched[[1]][keep], fetched[[2]][keep], method = method))
      }
    }
    subtitle <- if (is.finite(r_val)) {
      paste0(method, " r = ", formatC(r_val, format = "f", digits = 3),
             " \u00b7 n = ", format(n_val, big.mark = ",", trim = TRUE), " cells")
    } else {
      paste0("r not available (n = ", format(n_val, big.mark = ",", trim = TRUE), " cells)")
    }
    out <- p + ggplot2::labs(subtitle = subtitle)
    if (isTRUE(input$FeatureScatterSmooth) && !is.null(fetched) && ncol(fetched) >= 2) {
      fit_groups <- if (single) NULL else factor(as.character(cds@meta.data[[group_by]]))
      fit_layer <- featurescatter_loess_layer(fetched[[1]], fetched[[2]], fit_groups)
      if (!is.null(fit_layer)) out <- out + fit_layer
    }
    list(ok = TRUE, plot = out)
  })

  # One size for the screen and the PDF: the plot fills the card width and its
  # height follows the Height/Width Ratio slider. The height is rounded to 10 px
  # so a one-pixel width change cannot bounce the layout back and forth, and it
  # is kept inside a usable band so an extreme ratio cannot collapse the card.
  featurescatter_size <- function() {
    w <- num_or(session$clientData$output_featurescatter_width, 800)
    ratio <- num_or(input$FeatureScatterHWRatio, 0.7)
    h <- max(320, min(1200, round(w * ratio / 10) * 10))
    c(width = w, height = h)
  }

  output$featurescatter <- renderPlot({
    st <- featurescatter_state()
    sz <- featurescatter_size()
    p <- if (isTRUE(st$ok)) st$plot else featurescatter_message_plot(st$msg)
    # The PDF is written from exactly this plot and size (see save_cached_plot).
    store_plot(plot_cache, "featurescatter", p, sz[["width"]], sz[["height"]])
    p
  }, height = function() featurescatter_size()[["height"]])

  output$downloadfeaturescatter <- downloadHandler(
    filename = function() "feature-scatter.pdf",
    content = function(file) {
      save_cached_plot(plot_cache, "featurescatter", file)
    })

  ############################## Gene Based Cluster
  # Assay slot UI
  # define slot Choice UI
  output$geneclustersAssaySlots.UI <- renderUI({
    req(input$GeneclustersAssay)
    if(verbose){message("SeuratExplorer: preparing geneclustersAssaySlots.UI...")}
    slot_choices <- filter_slot(assay_info = data$assays_slots_options,
                                assay_selected = input$GeneclustersAssay,
                                allowed_slots = assay_allowed_slots[['GeneclustersAssay']])
    if (!length(slot_choices)) return(NULL)
    selectInput("geneclustersSlot", "Slot:",
                choices = slot_choices,
                selected = if ('data' %in% slot_choices) 'data' else slot_choices[1]) # default use data slot
  })

  # Hint: available genes + numeric metadata columns
  output$geneclusters_hints.UI <- renderUI({
    if (length(data$extra_qc_options) == 0) {
      p("Enter a gene symbol.",
        class = "se-note-text")
    } else if (length(data$extra_qc_options) > 10) {
      p(paste0("Also supports numeric metadata columns: ", paste0(c(data$extra_qc_options[1:10], '...'), collapse = " "), "."),
        class = "se-note-text")
    } else {
      p(paste0("Also supports numeric metadata columns: ", paste0(data$extra_qc_options, collapse = " "), "."),
        class = "se-note-text")
    }
  })

  # Reactive state
  geneclusters_expr <- reactiveVal(NULL)
  geneclusters_expr_gene <- reactiveVal(NULL)
  geneclusters_cutoffs <- reactiveVal(NULL)
  geneclusters_table_df <- reactiveVal(data.frame())
  # Snapshot fed to the DT widget. Kept separate from geneclusters_table_df()
  # so a cell edit does not re-render (and close) the table.
  geneclusters_table_seed <- reactiveVal(
    data.frame(condition = character(0), name = character(0), stringsAsFactors = FALSE))
  geneclusters_histogram_ready <- reactiveVal(FALSE)
  geneclusters_table_ready <- reactiveVal(FALSE)
  # Bumped to force the DT widget to repaint the seed once the panel that
  # holds the table is visible again; see the note in the Apply Cutoffs
  # observer.
  geneclusters_table_render <- reactiveVal(0)
  geneclusters_check_ok <- reactiveVal(FALSE)
  geneclusters_new_anno <- reactiveVal(NULL)
  # TRUE once the current preview has been written; kept so the Download button
  # can still export the mapping after Submit, while a second Submit is refused
  # until Check is run again.
  geneclusters_submitted <- reactiveVal(FALSE)

  output$geneclusters_histogram_ready <- reactive({ geneclusters_histogram_ready() })
  output$geneclusters_table_ready <- reactive({ geneclusters_table_ready() })
  outputOptions(output, 'geneclusters_histogram_ready', suspendWhenHidden = FALSE)
  outputOptions(output, 'geneclusters_table_ready', suspendWhenHidden = FALSE)

  # Editable classification table. It is rendered from the seed, so individual
  # cell edits (which update geneclusters_table_df() on blur) do not rebuild
  # the table and close an editor Enter has just opened; a new cutoff run
  # refreshes the seed and therefore the table.
  output$geneclusters_table <- DT::renderDataTable({
    geneclusters_table_render() # repaint trigger, see Apply Cutoffs
    editable_mapping_datatable(
      geneclusters_table_seed(), 0,
      paste0("Double-click '-' to start editing; Enter confirms and opens the ",
             "next row. Allowed: letters, numbers, spaces, -, + and _."),
      widths = c("56%", "44%"))
  }, server = FALSE)

  # Output column name and overwrite option. Rendered in the Actions card once
  # the classification table exists; the default follows the current gene and
  # the user can keep several classifications of the same gene under their own
  # names.
  output$geneclustersColumnName.UI <- renderUI({
    gene <- geneclusters_expr_gene()
    if (is.null(gene) || !nzchar(gene)) return(NULL)
    default_name <- paste0(gsub("[^A-Za-z0-9_]", "_", gene), "_cluster")
    div(
      textInput("geneclustersColumnName", "Output column name:",
                value = default_name, width = "100%"),
      checkboxInput("geneclustersOverwrite",
                    "Replace existing column if the name is already in use",
                    value = FALSE),
      p(paste0("Only letters, numbers, and underscore allowed. Tick the box to ",
               "overwrite an existing column with the same name."),
        style = "font-size: 11px; color: #5C636A; margin-top: -8px; margin-bottom: 12px;")
    )
  })

  # Resolve the column name for Check/Submit: the input value when set, else the
  # gene-based default used before the name could be edited.
  geneclusters_column_name <- function(gene) {
    nm <- input$geneclustersColumnName
    if (is.null(nm) || length(nm) != 1L || is.na(nm)) nm <- ""
    nm <- trimws(as.character(nm))
    if (!nzchar(nm)) {
      nm <- paste0(gsub("[^A-Za-z0-9_]", "_", gene), "_cluster")
    }
    nm
  }

  # Gene expression histogram: one definition for every state (the placeholder
  # before a gene has been read, the plot afterwards). It used to be
  # re-registered from the Generate Histogram and Apply Cutoffs handlers, so every
  # display option had to be wired into each copy; reading the reactive state here
  # keeps the bin count, the y-axis scale, the cutoff lines and the download cache
  # in sync, and lets the display options take effect without pressing a button.
  output$geneclusters_histogram <- renderPlot({
    plot_w <- num_or(session$clientData$output_geneclusters_histogram_width, 800)
    plot_h <- num_or(session$clientData$output_geneclusters_histogram_height, 480)
    expr_vals <- geneclusters_expr()

    if (is.null(expr_vals)) {
      # Nothing read yet: keep the instruction slide, and cache it so the
      # download button always has something to write.
      p <- ggplot2::ggplot() +
        ggplot2::annotate('text', x = 0, y = 0, label = 'Enter a gene symbol or numeric metadata column,\nthen click "Generate Histogram".',
                          color = 'darkgrey', size = 6) +
        ggplot2::theme_void()
    } else {
      gene <- geneclusters_expr_gene()
      bins <- round(num_or(input$geneclustersBins, 50))
      bins <- max(2, min(500, bins))
      y_scale <- input$geneclustersYAxis
      if (is.null(y_scale) || length(y_scale) != 1L || is.na(y_scale) ||
          !y_scale %in% c("linear", "sqrt", "pseudo_log")) {
        y_scale <- "linear"
      }

      p <- ggplot2::ggplot(data.frame(expr = expr_vals), ggplot2::aes(x = expr)) +
        ggplot2::geom_histogram(bins = bins, fill = "#3b82f6", alpha = 0.7, color = "white") +
        ggplot2::labs(x = gene, y = genecluster_y_label(y_scale),
                      title = paste("Expression of", gene)) +
        genecluster_y_scale(y_scale) +
        ggplot2::theme_bw() +
        ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
      cuts <- geneclusters_cutoffs()
      if (!is.null(cuts) && length(cuts) > 0) {
        for (cval in cuts) {
          p <- p + ggplot2::geom_vline(xintercept = cval, color = "#B42318", linetype = "dashed", linewidth = 1)
        }
      }
    }

    store_plot(plot_cache, "geneclusters_histogram", p, plot_w, plot_h)
    p
  })

  # Download the histogram exactly as shown (same bins, y-axis scale and cutoff
  # lines) at the size the browser drew it.
  output$geneclustersHistogramDownload <- downloadHandler(
    filename = function() {
      gene <- geneclusters_expr_gene()
      if (is.null(gene) || !nzchar(gene)) gene <- "gene"
      paste0("gene-expression-histogram-", gsub("[^A-Za-z0-9._-]", "_", gene), ".pdf")
    },
    content = function(file) {
      save_cached_plot(plot_cache, "geneclusters_histogram", file)
    })

  # Generate histogram
  observeEvent(input$geneclustersPlotHistogram, {
    input_name <- trimws(input$geneclustersGeneSymbol)
    gene <- ReviseGene(Agene = input_name,
                       GeneLibrary = rownames(data$obj@assays[[input$GeneclustersAssay]]))
    if (is.na(gene)) {
      # fall back to a numeric column in cell metadata (e.g. a module score)
      if (input_name %in% data$extra_qc_options) {
        gene <- input_name
      } else {
        showModal(modalDialog(title = "Not found",
                              "That gene or numeric metadata column is not in the selected assay.",
                              easyClose = TRUE, footer = modalButton("OK")))
        return()
      }
    }
    geneclusters_expr_gene(gene)

    # Extract expression / values (gene from assay, or numeric column from meta.data)
    vals <- get_genecluster_values(obj = data$obj, name = gene,
                                   assay = input$GeneclustersAssay,
                                   layer = input$geneclustersSlot,
                                   meta_numeric_columns = data$extra_qc_options)
    if (is.null(vals)) {
      showModal(modalDialog(title = "No values",
                            "Values could not be read from the selected assay slot.",
                            easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    # Exclude NA
    vals <- vals[!is.na(vals)]
    if (length(vals) == 0) {
      showModal(modalDialog(title = "No values",
                            "All values for this input are NA.",
                            easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    geneclusters_expr(vals)
    geneclusters_cutoffs(NULL)
    geneclusters_table_ready(FALSE)
    # A new gene invalidates any earlier Check result.
    geneclusters_new_anno(NULL)
    geneclusters_check_ok(FALSE)
    geneclusters_submitted(FALSE)

    geneclusters_histogram_ready(TRUE)
  })

  # Apply cutoffs
  observeEvent(input$geneclustersApplyCutoffs, {
    req(geneclusters_expr())

    # A new gene hides the table until the cutoffs are applied again (see the
    # Generate Histogram handler), so on this run the widget cannot paint the
    # payload we are about to send. Remember that to schedule a repaint below.
    table_was_hidden <- !isTRUE(isolate(geneclusters_table_ready()))

    cuts_text <- trimws(unlist(strsplit(input$geneclustersCutoffs, ",")))
    cuts <- suppressWarnings(as.numeric(cuts_text))
    cuts <- cuts[!is.na(cuts)]
    if (length(cuts) == 0) {
      showModal(modalDialog(title = "Invalid cutoffs",
                            "Enter numeric cutoff values separated by commas, for example 0.5, 1.0, 2.0.",
                            easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    cuts <- sort(cuts)
    geneclusters_cutoffs(cuts)
    n <- length(cuts)

    # Build condition labels
    conditions <- character(n + 1)
    if (n == 1) {
      conditions[1] <- paste0("<= ", cuts[1])
      conditions[2] <- paste0("> ", cuts[1])
    } else {
      conditions[1] <- paste0("<= ", cuts[1])
      for (i in seq_len(n - 1)) {
        conditions[i + 1] <- paste0("> ", cuts[i], " & <= ", cuts[i + 1])
      }
      conditions[n + 1] <- paste0("> ", cuts[n])
    }

    # Re-applying the same cutoffs is the normal next step after switching to
    # another gene, so keep the group names the user already gave these
    # conditions: resetting them to "-" threw real input away and made Check
    # reject a table that still looked complete on screen. Only a change in the
    # classification itself clears the names.
    previous <- geneclusters_table_df()
    names_carried <- rep("-", n + 1)
    if (is.data.frame(previous) &&
        all(c("condition", "name") %in% colnames(previous)) &&
        nrow(previous) == length(conditions) &&
        identical(as.character(previous$condition), conditions)) {
      names_carried <- as.character(previous$name)
      names_carried[is.na(names_carried)] <- "-"
    }

    df <- data.frame(condition = conditions, name = names_carried, stringsAsFactors = FALSE)
    geneclusters_table_df(df)
    geneclusters_table_seed(df)
    geneclusters_table_ready(TRUE)
    # New cutoffs mean the classification changed; require Check again.
    geneclusters_new_anno(NULL)
    geneclusters_check_ok(FALSE)
    geneclusters_submitted(FALSE)

    # Shiny applies output values before it re-evaluates conditionalPanels in
    # the same flush, and a widget inside a hidden panel has no size, so
    # DataTables stores the new payload instead of painting it (DT option
    # lazyRender). It paints it later from its resize() method, which Shiny
    # only calls on a size change -- and reopening the panel at the size it had
    # before is no size change. The widget could therefore keep showing the
    # previous rows and names while the server had already moved on. Bumping
    # the render key after this flush repaints the table with the data the
    # server will actually validate.
    if (table_was_hidden) {
      session$onFlushed(function() {
        geneclusters_table_render(isolate(geneclusters_table_render()) + 1)
      }, once = TRUE)
    }
  })

  # Track table edits. Only the working copy changes; the seed feeding the DT
  # widget is left alone so the table is not rebuilt mid-edit.
  observeEvent(input$geneclusters_table_cell_edit, {
    info <- input$geneclusters_table_cell_edit
    new_df <- geneclusters_table_df()
    new_df[info$row, info$col + 1] <- trimws(info$value)
    geneclusters_table_df(new_df)
    # Edited names no longer match the last Check result.
    geneclusters_new_anno(NULL)
    geneclusters_check_ok(FALSE)
    geneclusters_submitted(FALSE)
  })

  # Check / Validate
  observeEvent(input$geneclustersCheck, {
    req(geneclusters_expr(), geneclusters_cutoffs(), geneclusters_expr_gene())
    # Every Check starts from a clean slate: a failed re-check must not leave an
    # older preview around for Submit to pick up.
    geneclusters_new_anno(NULL)
    geneclusters_check_ok(FALSE)
    geneclusters_submitted(FALSE)

    df <- geneclusters_table_df()
    gene <- geneclusters_expr_gene()
    new_col_name <- geneclusters_column_name(gene)
    overwrite <- isTRUE(input$geneclustersOverwrite)
    col_exists <- new_col_name %in% colnames(data$obj@meta.data)

    if (!check_allowed_chars(new_col_name, allowed_characters = "[^A-Za-z0-9_]")) {
      showModal(modalDialog(title = "Invalid column name",
                            "The output column name contains characters that are not allowed. Only letters, numbers, and underscore are allowed.",
                            easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    if ('-' %in% df$name) {
      showModal(modalDialog(title = "Names not set",
                            "'-' marks a group whose name was not edited. Give every group a name.",
                            easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    if ('' %in% trimws(df$name)) {
      showModal(modalDialog(title = "Empty name",
                            "A group name cannot be empty.",
                            easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    if (!all(sapply(df$name, check_allowed_chars))) {
      err_names <- df$name[!sapply(df$name, check_allowed_chars)]
      showModal(modalDialog(title = "Unsupported characters",
        HTML(paste(c("These names contain characters that are not allowed:", err_names), collapse = '<br>')),
        easyClose = TRUE, footer = modalButton("OK"), size = "l"))
      return()
    }
    if (col_exists && !overwrite) {
      showModal(modalDialog(title = "Column in use",
        tagList(
          p(paste0("Column '", new_col_name, "' already exists in the metadata.")),
          p("Tick 'Replace existing column if the name is already in use' to overwrite it, or enter a different column name.")
        ),
        easyClose = TRUE, footer = modalButton("OK")))
      return()
    }

    # Classify cells
    vals <- geneclusters_expr()
    cuts <- geneclusters_cutoffs()
    n <- length(cuts)

    # Get cell names (non-NA values); supports both genes and numeric meta.data columns
    vals_all <- get_genecluster_values(obj = data$obj, name = gene,
                                       assay = input$GeneclustersAssay,
                                       layer = input$geneclustersSlot,
                                       meta_numeric_columns = data$extra_qc_options)
    cell_has_expr <- !is.na(vals_all)
    expr_cells <- names(vals_all)[cell_has_expr]
    expr_vals <- vals_all[cell_has_expr]

    groups <- rep(NA_character_, length(expr_vals))
    groups[expr_vals <= cuts[1]] <- df$name[1]
    if (n >= 2) {
      for (i in seq_len(n - 1)) {
        idx <- expr_vals > cuts[i] & expr_vals <= cuts[i + 1]
        groups[idx] <- df$name[i + 1]
      }
    }
    groups[expr_vals > cuts[n]] <- df$name[n + 1]

    # Store for submit
    geneclusters_new_anno(list(
      col_name = new_col_name,
      cells = expr_cells,
      groups = groups,
      mapping_df = df,
      overwrite = overwrite
    ))
    geneclusters_check_ok(TRUE)
    showModal(modalDialog(title = "Check Passed",
      if (col_exists && overwrite) {
        paste0("Column '", new_col_name, "' already exists and will be replaced with ", n + 1, " groups.")
      } else {
        paste0("Column '", new_col_name, "' will be added with ", n + 1, " groups.")
      },
      easyClose = TRUE, footer = modalButton("OK")))
  })

  # Submit / Add annotation
  observeEvent(input$geneclustersSubmit, {
    anno <- geneclusters_new_anno()
    if (is.null(anno)) {
      showModal(modalDialog(title = "Run Check first",
                            "Click Check to preview the groups before submitting.",
                            easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    if (isTRUE(geneclusters_submitted())) {
      showModal(modalDialog(title = "Already submitted",
                            "This annotation was added to the metadata already. Click Check again to preview another update.",
                            easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    col_exists <- anno$col_name %in% colnames(data$obj@meta.data)
    if (col_exists && !isTRUE(anno$overwrite)) {
      showModal(modalDialog(title = "Already submitted",
        paste0("Column '", anno$col_name, "' already exists in the metadata. ",
               "Tick 'Replace existing column if the name is already in use' and click Check again to overwrite it."),
        easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    replaced <- col_exists

    cds <- data$obj
    new_col <- rep(NA_character_, ncol(cds))
    names(new_col) <- colnames(cds)
    new_col[anno$cells] <- anno$groups
    cds@meta.data[, anno$col_name] <- new_col
    cds@meta.data[, anno$col_name] <- factor(cds@meta.data[, anno$col_name],
                                              levels = anno$mapping_df$name)

    data$obj <- cds
    data$cluster_options <- prepare_cluster_options(df = data$obj@meta.data,
                                                    verbose = getOption('SeuratExplorerVerbose'))
    data$split_options <- prepare_split_options(df = data$obj@meta.data,
                                                max.level = data$split_maxlevel,
                                                verbose = getOption('SeuratExplorerVerbose'))
    data$version <- data$version + 1

    # The checked preview has been written. Keep it for Download Mapping, but
    # refuse a second Submit until Check is run again.
    geneclusters_submitted(TRUE)
    geneclusters_check_ok(FALSE)

    showModal(modalDialog(
      title = if (replaced) "Replaced" else "Added",
      paste0("Annotation '", anno$col_name, "' was ",
             if (replaced) "replaced in" else "added to", " the metadata."),
      easyClose = TRUE, footer = modalButton("OK")))
    showNotification(
      ui = tagList(icon("check-circle"),
                   if (replaced) "Gene-based clusters updated." else "Gene-based clusters added."),
      type = "message", duration = 5)
  })

  # Download
  output$geneclustersDownload <- downloadHandler(
    filename = function() {
      anno <- geneclusters_new_anno()
      if (is.null(anno) || !nzchar(anno$col_name)) return("gene_cluster_mapping.csv")
      paste0(gsub("[^A-Za-z0-9._-]", "_", anno$col_name), "_mapping.csv")
    },
    content = function(file) {
      anno <- geneclusters_new_anno()
      if (is.null(anno)) {
        write.csv(data.frame(), file, row.names = FALSE)
      } else {
        df <- anno$mapping_df
        colnames(df) <- c("condition", anno$col_name)
        write.csv(df, file, row.names = FALSE)
      }
    }
  )

  ############################## Module Score
  # Reactive state
  modulescore_valid_genes <- reactiveVal(NULL)
  modulescore_checked <- reactiveVal(FALSE)
  # AUCell rankings cache: kept outside the Seurat object on purpose (large,
  # and the object is copied on every assignment). Cleared when the session ends.
  aucell_rankings_cache <- new.env(parent = emptyenv())
  # Remember the last method so the selector keeps the user's choice.
  modulescore_method_last <- reactiveVal("addmodulescore")

  # Package availability is an "is it installed?" question. requireNamespace()
  # also *loads* the namespace, and AUCell pulls in SummarizedExperiment,
  # GSEABase, BiocParallel and DelayedArray: ~7 s on this machine. Running that
  # inside renderUI() made the Scoring Method / Score Name panel show up long
  # after the "All genes found" toast, because Shiny sends showNotification()
  # immediately but batches output HTML only at the end of the same flush.
  # system.file() is a plain library-path lookup and answers in microseconds.
  modulescore_aucell_installed <- nzchar(system.file(package = "AUCell"))

  # The panel this message refers to is built by output$ModuleScoreName.UI and
  # output$ModuleScoreSubmit.UI during the same flush. onFlushed() runs after
  # those HTML updates have been batched and sent, so the toast and the panel
  # appear together instead of the message jumping ahead of the UI.
  modulescore_notify_after_ui <- function(message, duration = 5) {
    session$onFlushed(once = TRUE, function() {
      showNotification(message, type = "message", duration = duration)
    })
  }

  # Name input and submit button (shown after gene check passes)
  output$ModuleScoreName.UI <- renderUI({
    if (!modulescore_checked()) return(NULL)
    aucell_available <- modulescore_aucell_installed
    method_choices <- c("AddModuleScore (Seurat)" = "addmodulescore")
    if (aucell_available) {
      method_choices <- c(method_choices, "AUCell" = "aucell")
    }
    method_selected <- modulescore_method_last()
    if (!(method_selected %in% as.character(method_choices))) {
      method_selected <- "addmodulescore"
    }
    tagList(
      div(style = "margin-top: 15px;",
        selectInput("ModuleScoreMethod", "Scoring Method:",
          choices = method_choices, selected = method_selected, width = '100%')
      ),
      if (!aucell_available) {
        div(style = "background: #fff3cd; padding: 5px 8px; border-radius: 4px; margin-top: 4px;",
          p("AUCell is not installed, so only AddModuleScore is available. Install it with BiocManager::install(\"AUCell\").",
            style = "font-size: 11px; margin: 0; color: #92400E;"))
      },
      conditionalPanel(
        condition = "input.ModuleScoreMethod == 'aucell'",
        div(style = "margin-top: 8px;",
          numericInput("ModuleScoreAucMaxRank", "AUC max rank (% of genes):",
            value = 5, min = 1, max = 100, step = 1, width = '100%'),
          p("Share of the top-ranked genes used to compute the AUC (AUCell default: 5%).",
            style = "font-size: 11px; margin: 0; color: #5C636A;")),
        div(style = "background: #e9ecef; padding: 5px 8px; border-radius: 4px; margin-top: 6px;",
          p("AUCell is ranking-based and deterministic. It always uses the normalized 'data' layer (raw counts are used only when that layer is missing).",
            style = "font-size: 11px; margin: 0; color: #5C636A;"))
      ),
      div(style = "margin-top: 15px;",
        textInput("ModuleScoreName", "Score Name:", value = "",
          placeholder = "e.g. T_cell_signature",
          width = '100%'),
        div(style = "background: #e9ecef; padding: 5px; border-radius: 4px; margin-top: 4px;",
          p("Only letters, numbers, and underscore allowed.", style = "font-size: 11px; margin: 0; color: #5C636A;"))
      )
    )
  })

  output$ModuleScoreSubmit.UI <- renderUI({
    if (!modulescore_checked()) return(NULL)
    div(style = "margin-top: 10px;",
      actionButton("ModuleScoreCompute", label = "Compute Module Score",
        icon = icon("calculator"), class = "btn-primary btn-action",
        style = modulescore_action_button_style)
    )
  })

  # Gene check
  observeEvent(input$ModuleScoreCheckGenes, {
    req(input$ModuleScoreFeatures, input$ModuleScoreAssay)
    gene_lib <- rownames(data$obj@assays[[input$ModuleScoreAssay]])
    input_genes <- trimws(unlist(strsplit(input$ModuleScoreFeatures, "[[:space:],;]+")))
    input_genes <- input_genes[input_genes != ""]
    if (length(input_genes) == 0) {
      showModal(modalDialog(title = "Error", "Please enter at least one gene symbol.",
        easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    # Check each gene individually
    matched <- sapply(input_genes, function(g) ReviseGene(g, gene_lib))
    found_mask <- !is.na(matched)
    found_genes <- unique(unname(matched[found_mask]))
    missing_genes <- input_genes[!found_mask]

    if (length(found_genes) == 0) {
      showModal(modalDialog(title = "No matching genes",
        "None of the input genes were found in the selected assay.",
        easyClose = TRUE, footer = modalButton("OK")))
      modulescore_checked(FALSE)
    } else if (length(missing_genes) > 0) {
      showModal(modalDialog(
        title = "Partial Match",
        tagList(
          p(paste0(length(found_genes), " gene(s) found, ", length(missing_genes), " gene(s) not found.")),
          p(strong("Not found:"), paste(head(missing_genes, 10), collapse = ", "),
            if (length(missing_genes) > 10) paste0(" ... and ", length(missing_genes) - 10, " more")),
          p("Continue with the found genes?")
        ),
        footer = tagList(
          actionButton("ModuleScoreContinue", "Continue", class = "btn-primary btn-action"),
          modalButton("Cancel")
        ),
        easyClose = TRUE, size = "m"
      ))
      modulescore_valid_genes(found_genes)
    } else {
      modulescore_valid_genes(found_genes)
      modulescore_checked(TRUE)
      modulescore_notify_after_ui("All genes found. Enter a name, then click Compute Module Score.")
    }
  })

  # Continue after partial match
  observeEvent(input$ModuleScoreContinue, {
    removeModal()
    modulescore_checked(TRUE)
    modulescore_notify_after_ui("Enter a name and click Compute Module Score.")
  }, ignoreInit = TRUE)

  # Compute module score
  observeEvent(input$ModuleScoreCompute, {
    req(modulescore_valid_genes(), input$ModuleScoreName, input$ModuleScoreAssay)
    name <- trimws(input$ModuleScoreName)
    genes <- modulescore_valid_genes()
    method <- if (is.null(input$ModuleScoreMethod)) "addmodulescore" else input$ModuleScoreMethod
    if (!(method %in% c("addmodulescore", "aucell"))) method <- "addmodulescore"

    # Validate name
    if (name == "") {
      showModal(modalDialog(title = "Name required",
                            "Give the score a name before computing it.",
                            easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    if (!check_allowed_chars(name, allowed_characters = "[^a-zA-Z0-9_]")) {
      showModal(modalDialog(title = "Invalid name",
        "Name contains invalid characters. Only letters, numbers, and underscore allowed.",
        easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    if (name %in% colnames(data$obj@meta.data)) {
      showModal(modalDialog(title = "Name in use",
        paste0("Column '", name, "' already exists. Choose a different name."),
        easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    # AddModuleScore writes '<name>1' before renaming, so that column must be free too.
    if (method == "addmodulescore" && paste0(name, "1") %in% colnames(data$obj@meta.data)) {
      showModal(modalDialog(title = "Name in use",
        paste0("Column '", name, "1' already exists and would be overwritten by AddModuleScore. Choose a different name."),
        easyClose = TRUE, footer = modalButton("OK")))
      return()
    }

    auc_pct <- input$ModuleScoreAucMaxRank
    if (is.null(auc_pct) || !is.finite(auc_pct) || auc_pct <= 0) auc_pct <- 5

    result <- tryCatch(
      withProgress(message = "Computing module score...", value = 0, {
        incProgress(0.15, detail = if (method == "aucell") {
          "Building gene rankings (reused from cache after the first run)"
        } else {
          "Scoring cells"
        })
        out <- compute_gene_set_score(
          obj = data$obj, genes = genes, name = name, method = method,
          assay = input$ModuleScoreAssay, auc_pct = auc_pct,
          cache = aucell_rankings_cache)
        setProgress(1, detail = "Done")
        out
      }),
      error = function(e) e
    )

    if (inherits(result, "error")) {
      showModal(modalDialog(title = "Scoring failed",
        tagList(p(paste0("Module score failed (", method, "):")),
                tags$pre(result$message)),
        easyClose = TRUE, footer = modalButton("OK"), size = "l"))
    } else {
      data$obj <- result$obj
      modulescore_method_last(method)

      # Update options
      data$extra_qc_options <- prepare_qc_options(df = data$obj@meta.data,
                                                  types = c("double","integer","numeric"),
                                                  verbose = getOption('SeuratExplorerVerbose'))
      data$version <- data$version + 1

      info <- result$info
      method_label <- if (identical(info$method, "aucell")) "AUCell" else "AddModuleScore"
      detail_lines <- list(
        p(paste0("Module score '", name, "' computed successfully!")),
        p("Method: ", tags$b(method_label), " (", info$n_genes,
          " gene(s), assay ", info$assay, ")"),
        if (identical(info$method, "aucell")) {
          p(paste0("AUC computed over the top ", info$auc_max_rank, " ranked genes",
                   if (isTRUE(info$cached)) " (rankings reused from cache)" else ""))
        },
        if (!is.null(info$note)) {
          p(info$note, style = "color: #92400E;")
        },
        p("You can now explore this score in:",
          tags$ul(
            tags$li("Feature Plot - enter '", tags$b(name), "' in Gene Symbol"),
            tags$li("Violin Plot - enter '", tags$b(name), "' in Gene Symbol"),
            tags$li("Ridge Plot - enter '", tags$b(name), "' in Gene Symbol")
          ))
      )
      detail_lines <- Filter(Negate(is.null), detail_lines)
      showModal(modalDialog(
        title = tagList(icon("check-circle", style = "color: #047857;"), "Success"),
        do.call(tagList, detail_lines),
        easyClose = TRUE, footer = modalButton("OK"), size = "m"
      ))
      modulescore_checked(FALSE)
      modulescore_valid_genes(NULL)
      shinyjs::reset("ModuleScoreFeatures")
    }
  })

  ############################## Combination Based Cluster
  # First cluster resolution selector
  output$CombinedClusterResolution.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing CombinedClusterResolution.UI...")}
    selectInput("CombinedClusterResolution", "First Cluster:",
                choices = data$cluster_options)
  })

  # Second cluster resolution selector (exclude the first selection)
  output$CombinedClusterResolutionSecond.UI <- renderUI({
    req(input$CombinedClusterResolution)
    if(verbose){message("SeuratExplorer: preparing CombinedClusterResolutionSecond.UI...")}
    selectInput("CombinedClusterResolutionSecond", "Second Cluster:",
                choices = setdiff(data$cluster_options, input$CombinedClusterResolution))
  })

  # Reactive state
  combinedclusters_df <- reactiveVal(data.frame())
  # Snapshot fed to the DT widget. Kept separate from combinedclusters_df() so
  # a cell edit does not re-render (and close) the table; Generate refreshes it.
  combinedclusters_table_seed <- reactiveVal(
    data.frame(Cluster1 = character(0), Cluster2 = character(0),
               CellCount = integer(0), NewName = character(0),
               stringsAsFactors = FALSE))
  combinedclusters_generated <- reactiveVal(FALSE)
  combinedclusters_new_col <- reactiveVal("")

  # Drives the placeholder / table switch on the page.
  output$combinedclusters_ready <- reactive({ combinedclusters_generated() })
  outputOptions(output, 'combinedclusters_ready', suspendWhenHidden = FALSE)

  # Editable combination table. Rendered from the seed so individual cell edits
  # (which update combinedclusters_df() on blur) do not rebuild the table and
  # close an editor Enter has just opened.
  output$combinedclusters_table <- DT::renderDataTable({
    editable_mapping_datatable(
      combinedclusters_table_seed(), c(0, 1, 2),
      "Double-click a NewName cell to start editing; Enter confirms and opens the next row.",
      widths = c("27%", "27%", "16%", "30%"))
  }, server = FALSE)

  # Name input + submit UI (shown after generate)
  output$combinedclustersName.UI <- renderUI({
    if (!combinedclusters_generated()) return(NULL)
    default_name <- paste0(gsub("[^a-zA-Z0-9_]", "", input$CombinedClusterResolution),
                           "_",
                           gsub("[^a-zA-Z0-9_]", "", input$CombinedClusterResolutionSecond))
    div(style = "margin-top: 15px;",
      textInput("combinedclustersNewName", "New Cluster Name:",
        value = default_name, width = '100%'),
      div(style = "background: #e9ecef; padding: 5px; border-radius: 4px; margin-top: 4px;",
        p("Only letters, numbers, and underscore allowed.", style = "font-size: 11px; margin: 0; color: #5C636A;"))
    )
  })

  output$combinedclustersSubmit.UI <- renderUI({
    if (!combinedclusters_generated()) return(NULL)
    div(style = "margin-top: 10px;",
      actionButton("combinedclustersSubmit", label = "Submit",
        icon = icon("upload"), class = "btn-primary btn-action",
        style = "width: 100%; padding: 10px; border-radius: 6px; font-weight: 600;"),
      div(style = "margin-top: 10px;",
        downloadButton("combinedclustersDownload", "Download Mapping",
          icon = icon("file-arrow-down"), class = "btn-default btn-action",
          style = "width: 100%; padding: 10px; border-radius: 6px; font-weight: 600;")
      )
    )
  })

  # Generate combination table
  observeEvent(input$combinedclustersGenerate, {
    req(input$CombinedClusterResolution, input$CombinedClusterResolutionSecond)
    res1 <- input$CombinedClusterResolution
    res2 <- input$CombinedClusterResolutionSecond
    if (res1 == res2) {
      showModal(modalDialog(title = "Same resolution",
        "Choose two different cluster resolutions to combine.",
        easyClose = TRUE, footer = modalButton("OK")))
      return()
    }

    meta <- data$obj@meta.data
    lev1 <- levels(meta[, res1])
    lev2 <- levels(meta[, res2])

    # All combinations in order (res1 slowest, res2 fastest)
    combos <- expand.grid(lev1, lev2, stringsAsFactors = FALSE)
    colnames(combos) <- c("V1", "V2")

    # Count cells for each combination
    res1_vals <- as.character(meta[, res1])
    res2_vals <- as.character(meta[, res2])
    cell_counts <- mapply(function(a, b) {
      sum(res1_vals == a & res2_vals == b, na.rm = TRUE)
    }, combos$V1, combos$V2)

    connector <- input$CombinedClusterConnector
    new_names <- paste0(combos$V1, connector, combos$V2)

    df <- data.frame(
      Cluster1 = combos$V1,
      Cluster2 = combos$V2,
      CellCount = cell_counts,
      NewName = new_names,
      stringsAsFactors = FALSE
    )
    # Keep only non-empty combinations
    df <- df[df$CellCount > 0, ]

    combinedclusters_df(df)
    combinedclusters_table_seed(df)
    combinedclusters_generated(TRUE)
    combinedclusters_new_col(paste0(res1, "_", res2))
  })

  # Track table edits (NewName column). Only the working copy changes; the seed
  # feeding the DT widget is left alone so the table is not rebuilt mid-edit.
  observeEvent(input$combinedclusters_table_cell_edit, {
    info <- input$combinedclusters_table_cell_edit
    new_df <- combinedclusters_df()
    new_df[info$row, info$col + 1] <- trimws(info$value)
    combinedclusters_df(new_df)
  })

  # Submit - validate and add annotation
  observeEvent(input$combinedclustersSubmit, {
    req(combinedclusters_generated())
    new_col_name <- trimws(input$combinedclustersNewName)

    if (new_col_name == "") {
      showModal(modalDialog(title = "Name required",
        "Give the new column a name before submitting.",
        easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    if (!check_allowed_chars(new_col_name, allowed_characters = "[^a-zA-Z0-9_]")) {
      showModal(modalDialog(title = "Invalid name",
        "Name contains invalid characters. Only letters, numbers, and underscore allowed.",
        easyClose = TRUE, footer = modalButton("OK")))
      return()
    }
    if (new_col_name %in% colnames(data$obj@meta.data)) {
      showModal(modalDialog(title = "Name in use",
        paste0("Column '", new_col_name, "' already exists in the metadata."),
        easyClose = TRUE, footer = modalButton("OK")))
      return()
    }

    df <- combinedclusters_df()
    res1 <- input$CombinedClusterResolution
    res2 <- input$CombinedClusterResolutionSecond
    connector <- input$CombinedClusterConnector

    cds <- data$obj
    meta <- cds@meta.data
    res1_vals <- as.character(meta[, res1])
    res2_vals <- as.character(meta[, res2])

    # Build mapping: original combo -> new name
    old_combo <- paste0(res1_vals, connector, res2_vals)
    # NewName was auto-generated as old_combo; user may have edited
    mapping <- setNames(df$NewName, paste0(df$Cluster1, connector, df$Cluster2))

    new_annotation <- mapping[old_combo]
    new_annotation[is.na(new_annotation)] <- NA_character_
    cds@meta.data[, new_col_name] <- factor(new_annotation, levels = df$NewName)

    data$obj <- cds
    data$cluster_options <- prepare_cluster_options(df = data$obj@meta.data,
                                                    verbose = getOption('SeuratExplorerVerbose'))
    data$split_options <- prepare_split_options(df = data$obj@meta.data,
                                                max.level = data$split_maxlevel,
                                                verbose = getOption('SeuratExplorerVerbose'))
    data$version <- data$version + 1

    showModal(modalDialog(
      title = tagList(icon("check-circle", style = "color: #047857;"), "Added"),
      paste0("Annotation '", new_col_name, "' was added to the metadata."),
      easyClose = TRUE, footer = modalButton("OK")))
    showNotification(ui = tagList(icon("check-circle"), "Combination clusters added."),
      type = "message", duration = 5)
  })

  # Download mapping
  output$combinedclustersDownload <- downloadHandler(
    filename = function() { "combination_cluster_mapping.csv" },
    content = function(file) {
      df <- combinedclusters_df()
      colnames(df) <- c(input$CombinedClusterResolution, input$CombinedClusterResolutionSecond,
                        "CellCount", "NewName")
      write.csv(df, file, row.names = FALSE)
    }
  )

  ############################## Cluster Cells
  # FindNeighbors + FindClusters on a chosen reduction. The graphs stay in
  # memory; Save writes one metadata column into data$obj and leaves both the
  # active Idents and obj@graphs untouched.
  cluster_cells <- reactiveValues(nn = NULL, snn = NULL, key = NULL,
                                  clusters = NULL, reduction = NULL,
                                  preview_reduction = NULL, run_info = NULL)

  leiden_available <- function() {
    isTRUE(tryCatch(
      requireNamespace("reticulate", quietly = TRUE) &&
        reticulate::py_module_available("leidenalg"),
      error = function(e) FALSE))
  }

  output$ClusterCellsReduction.UI <- renderUI({
    req(data$obj)
    reds <- SeuratObject::Reductions(data$obj)
    if (length(reds) == 0) {
      return(div(style = "background: #fdf2f8; border: 1px solid #ec4899; padding: 10px; border-radius: 4px; color: #92400e;",
                 tags$strong("No dimensionality reduction found."),
                 tags$p("Run PCA / UMAP first, or load an object that already contains one.",
                        style = "margin: 6px 0 0 0; font-size: 12px;")))
    }
    selectInput("ClusterCellsReduction", "Reduction:", choices = reds,
                selected = if ("pca" %in% reds) "pca" else reds[1],
                width = "100%")
  })

  output$ClusterCellsDims.UI <- renderUI({
    req(data$obj, input$ClusterCellsReduction)
    red <- input$ClusterCellsReduction
    if (!red %in% SeuratObject::Reductions(data$obj)) return(NULL)
    n <- ncol(SeuratObject::Embeddings(data$obj, red))
    if (n < 2) {
      return(p("This reduction has fewer than two dimensions.",
               style = "font-size: 12px; color: #92400e;"))
    }
    sliderInput("ClusterCellsDims", "Dimensions (dims):", min = 1, max = n,
                value = c(1, min(10, n)), step = 1)
  })

  output$ClusterCellsAssay.UI <- renderUI({
    req(data$obj)
    selectInput("ClusterCellsAssay", "Assay:", choices = SeuratObject::Assays(data$obj),
                selected = SeuratObject::DefaultAssay(data$obj), width = "100%")
  })

  output$ClusterCells_ready <- reactive({ !is.null(cluster_cells$clusters) })
  outputOptions(output, "ClusterCells_ready", suspendWhenHidden = FALSE)

  output$ClusterCells_run_info <- renderUI({
    run_info_ui(cluster_cells$run_info)
  })

  cluster_cells_input_error <- function() {
    if (is.null(data$obj)) return("Load a dataset first.")
    red <- input$ClusterCellsReduction
    if (is.null(red) || !red %in% SeuratObject::Reductions(data$obj)) return("Choose a valid reduction.")
    n_dim <- ncol(SeuratObject::Embeddings(data$obj, red))
    dims <- input$ClusterCellsDims
    if (is.null(dims) || length(dims) < 2) return("Select at least two dimensions.")
    if (min(dims) < 1 || max(dims) > n_dim) return(sprintf("dims must lie within 1-%d for this reduction.", n_dim))
    n_cells <- ncol(data$obj)
    k <- input$ClusterCellsK
    if (is.null(k) || !is.finite(k) || k < 2 || k >= n_cells) return(sprintf("k.param must be between 2 and %d.", n_cells - 1))
    prune <- input$ClusterCellsPrune
    if (is.null(prune) || !is.finite(prune) || prune < 0 || prune >= 1) return("prune.SNN must be between 0 and 1.")
    resn <- input$ClusterCellsResolution
    if (is.null(resn) || !is.finite(resn) || resn <= 0) return("Resolution must be greater than 0.")
    trees <- input$ClusterCellsTrees
    if (is.null(trees) || !is.finite(trees) || trees < 1) return("n.trees must be at least 1.")
    alg <- as.integer(input$ClusterCellsAlgorithm)
    if (is.na(alg) || !alg %in% 1:4) return("Choose a clustering algorithm.")
    if (alg == 4 && !leiden_available()) {
      return("Leiden clustering needs the leidenalg Python module. Install it with reticulate::py_install('leidenalg').")
    }
    NULL
  }

  observeEvent(input$ClusterCellsCompute, {
    err <- cluster_cells_input_error()
    if (!is.null(err)) { show_error("Cannot run clustering", err); return() }

    red    <- input$ClusterCellsReduction
    dims   <- sort(as.integer(input$ClusterCellsDims))
    k      <- as.integer(input$ClusterCellsK)
    prune  <- as.numeric(input$ClusterCellsPrune)
    method <- input$ClusterCellsNNMethod
    metric <- input$ClusterCellsMetric
    trees  <- as.integer(input$ClusterCellsTrees)
    assay  <- input$ClusterCellsAssay
    resn   <- as.numeric(input$ClusterCellsResolution)
    alg    <- as.integer(input$ClusterCellsAlgorithm)
    seed   <- as.integer(input$ClusterCellsSeed)
    nm     <- trimws(input$ClusterCellsName)
    if (!nzchar(nm)) nm <- paste0(assay, "_snn_res.", resn)

    key <- paste(data$Path, red, min(dims), max(dims), assay, k, prune, method, metric, trees, sep = "|")

    showModal(modalDialog(
      title = "Clustering cells",
      tags$div(style = "text-align: center; padding: 20px;",
        icon("circle-notch", class = "fa-spin fa-3x", style = "color: #1D4ED8; margin-bottom: 15px;"),
        tags$p("Finding neighbors and clustering. Large objects can take a while.",
               style = "color: #5C636A;")),
      footer = NULL, easyClose = FALSE, size = "m"))

    res <- tryCatch({
      cds <- data$obj
      if (!is.null(cluster_cells$snn) && identical(key, cluster_cells$key)) {
        cds@graphs[["se_cluster_nn"]]  <- cluster_cells$nn
        cds@graphs[["se_cluster_snn"]] <- cluster_cells$snn
      } else {
        cds <- Seurat::FindNeighbors(cds,
                     reduction = red, dims = seq(min(dims), max(dims)),
                     k.param = k, prune.SNN = prune,
                     nn.method = method, annoy.metric = metric, n.trees = trees,
                     assay = assay,
                     graph.name = c("se_cluster_nn", "se_cluster_snn"),
                     verbose = FALSE)
        cluster_cells$nn  <- cds@graphs[["se_cluster_nn"]]
        cluster_cells$snn <- cds@graphs[["se_cluster_snn"]]
        cluster_cells$key <- key
      }
      cds <- Seurat::FindClusters(cds, graph.name = "se_cluster_snn",
                 resolution = resn, algorithm = alg, random.seed = seed,
                 verbose = FALSE)
      list(clusters = SeuratObject::Idents(cds), reduction = red)
    }, error = function(e) e)

    removeModal()

    if (inherits(res, "error")) {
      show_error("Clustering failed", conditionMessage(res),
                 subtitle = "Common causes: dims exceed the reduction, k is larger than the number of cells, or Leiden is unavailable.")
      return()
    }

    # The preview opens on PCA by default; the selector above it can switch to
    # any other embedding without recomputing the clusters.
    preview_reds <- SeuratObject::Reductions(data$obj)
    cluster_cells$preview_reduction <- if ("pca" %in% preview_reds) "pca" else res$reduction
    cluster_cells$clusters  <- res$clusters
    cluster_cells$reduction <- res$reduction
    cluster_cells$run_info  <- run_info_line(
      "Clustering", paste(ncol(data$obj), "cells"),
      paste0("reduction: ", red, " (", min(dims), "-", max(dims), ")"),
      paste("k:", k), paste("resolution:", resn),
      paste0("clusters: ", nlevels(res$clusters)),
      paste("algorithm:", alg),
      obj = data$obj)

    updateTextInput(session, "ClusterCellsName", value = nm)
    showNotification(ui = tagList(icon("check-circle"), "Clustering finished. Review the preview, then Save."),
                     type = "message", duration = 5)
  })

  output$ClusterCellsPreviewReduction.UI <- renderUI({
    req(data$obj, cluster_cells$clusters)
    reds <- SeuratObject::Reductions(data$obj)
    if (length(reds) < 2) return(NULL)
    sel <- cluster_cells$preview_reduction
    if (is.null(sel) || !sel %in% reds) sel <- if ("pca" %in% reds) "pca" else reds[1]
    div(style = "max-width: 320px;",
      selectInput("ClusterCellsPreviewReduction", "Preview on:", choices = reds,
                  selected = sel, width = "100%")
    )
  })

  # Remember the user's preview choice so a later re-render of the selector
  # does not jump back to the default.
  observeEvent(input$ClusterCellsPreviewReduction, {
    if (!is.null(input$ClusterCellsPreviewReduction)) {
      cluster_cells$preview_reduction <- input$ClusterCellsPreviewReduction
    }
  }, ignoreInit = TRUE)

  output$ClusterCellsPreview <- renderPlot({
    req(cluster_cells$clusters)
    red <- input$ClusterCellsPreviewReduction
    if (is.null(red) || !red %in% SeuratObject::Reductions(data$obj)) {
      red <- cluster_cells$reduction
    }
    cds <- data$obj
    cds@meta.data[["se_cluster_preview"]] <- cluster_cells$clusters
    Seurat::DimPlot(cds, reduction = red,
                    group.by = "se_cluster_preview",
                    label = isTRUE(input$ClusterCellsShowLabel),
                    label.size = 5, pt.size = 0.8) +
      ggplot2::labs(color = "Cluster")
  })

  output$ClusterCellsSummary <- DT::renderDataTable({
    req(cluster_cells$clusters)
    df <- as.data.frame(table(cluster = as.character(cluster_cells$clusters)),
                        stringsAsFactors = FALSE)
    colnames(df) <- c("Cluster", "Cells")
    df$Percent <- round(100 * df$Cells / sum(df$Cells), 2)
    DT::datatable(df, rownames = FALSE,
                  options = list(dom = 't', paging = FALSE, ordering = TRUE))
  })

  observeEvent(input$ClusterCellsSave, {
    cl <- cluster_cells$clusters
    if (is.null(cl)) { show_error("Nothing to save", "Click Compute first."); return() }
    nm <- trimws(input$ClusterCellsName)
    if (!nzchar(nm)) {
      nm <- paste0(input$ClusterCellsAssay, "_snn_res.", as.numeric(input$ClusterCellsResolution))
    }
    if (!grepl("^[A-Za-z][A-Za-z0-9_.]{0,63}$", nm)) {
      show_error("Invalid column name",
                 "Use letters, numbers, dots and underscores, starting with a letter.")
      return()
    }
    if (nm %in% colnames(data$obj@meta.data)) {
      show_error("Column already exists",
                 sprintf("'%s' is already a metadata column. Choose another name.", nm))
      return()
    }
    lv <- levels(cl)
    lv_num <- suppressWarnings(as.integer(lv))
    if (!anyNA(lv_num)) lv <- lv[order(lv_num)]
    cds <- data$obj
    cds@meta.data[[nm]] <- factor(as.character(cl), levels = lv)
    data$obj <- cds
    data$cluster_options <- prepare_cluster_options(df = data$obj@meta.data,
                                                    verbose = getOption("SeuratExplorerVerbose"))
    data$split_options <- prepare_split_options(df = data$obj@meta.data,
                                                max.level = data$split_maxlevel,
                                                verbose = getOption("SeuratExplorerVerbose"))
    data$version <- data$version + 1
    updateTextInput(session, "ClusterCellsName", value = nm)
    showModal(modalDialog(title = "Saved",
                          paste0("'", nm, "' was added to the metadata."),
                          easyClose = TRUE, footer = modalButton("OK")))
    showNotification(ui = tagList(icon("check-circle"), "Clusters saved to the object."),
                     type = "message", duration = 5)
  })

  output$ClusterCellsDownload <- downloadHandler(
    filename = function() "cluster_cells_mapping.csv",
    content = function(file) {
      cl <- cluster_cells$clusters
      if (is.null(cl)) { write.csv(data.frame(), file, row.names = FALSE); return() }
      write.csv(data.frame(cell = names(cl), cluster = as.character(cl)),
                file, row.names = FALSE)
    }
  )

  ############################## Rename Clusters
  cell_annotation_df <- reactiveVal(data.frame())

  # Rows the table starts from. Kept separate from cell_annotation_df() so a
  # cell edit (which updates cell_annotation_df() on blur) does not invalidate
  # renderDataTable(): re-rendering would rebuild the table DOM and close the
  # editor Enter has just opened on the next row. It changes only when the
  # grouping or the loaded object changes.
  renameclustersTableData <- reactive({
    req(input$renameclustersClusterResolution)
    req(input$renameclustersClusterResolution %in% colnames(data$obj@meta.data))
    lv <- levels(data$obj@meta.data[[input$renameclustersClusterResolution]])
    data.frame(Old_Name = lv, New_Name = rep('-', length(lv)))
  })

  observe({
    cell_annotation_df(renameclustersTableData())
  })

  # server = FALSE keeps commit/draw in the browser, so an editor Enter opens on
  # the next row survives the commit of the current cell.
  output$cell_annotation <- DT::renderDataTable({
    editable_mapping_datatable(
      renameclustersTableData(), 0,
      paste0("Double-click '-' to start editing; Enter confirms and opens the ",
             "next row. Allowed: letters, numbers, spaces, -, + and _."),
      widths = c("50%", "50%"))
  }, server = FALSE)

  observeEvent(input$cell_annotation_cell_edit, {
    info <- input$cell_annotation_cell_edit
    new_df <- cell_annotation_df()
    new_df[info$row, info$col + 1] <- trimws(info$value)
    cell_annotation_df(new_df)
  })


  output$renameclusterscheck_OK <- reactive(FALSE)

  outputOptions(output, 'renameclusterscheck_OK', suspendWhenHidden = FALSE)

  new_anno_mapping <- reactiveValues(NewClusterName = '',
                                     OldClusterName = '',
                                     mapping = data.frame())

  observeEvent(input$renameclustersCheck, {
    # check input format
    if ('-' %in% cell_annotation_df()$New_Name) {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Names not set"),
        tags$div(
          tags$p("'-' marks a cluster whose name was not edited."),
          tags$small(style = "color: #5C636A;", "Give every cluster a name, then click Check again.")
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
      output$renameclusterscheck_OK <- reactive(FALSE)
    }else if('' %in% trimws(cell_annotation_df()$New_Name)){
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Empty name"),
        tags$div(
          tags$p("A cluster name cannot be empty."),
          tags$small(style = "color: #5C636A;", "Provide a name for every cluster.")
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
      output$renameclusterscheck_OK <- reactive(FALSE)
    }else if (!all(sapply(cell_annotation_df()$New_Name, check_allowed_chars))) {
      error_names <- cell_annotation_df()$New_Name[!sapply(cell_annotation_df()$New_Name, check_allowed_chars)]
      show_error("Unsupported characters",
                 HTML(paste(c("These names contain characters that are not allowed. Use letters, numbers, spaces, -, + and _ only:", error_names),
                            collapse = '<br>')),
                 size = "l")
      output$renameclusterscheck_OK <- reactive(FALSE)
    } else  if (!check_allowed_chars(input$renameclustersNewClusterName, allowed_characters = "[^a-zA-Z0-9_]")) {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Invalid column name"),
        tags$div(
          tags$p("The new column name contains characters that are not allowed."),
          tags$small(style = "color: #5C636A;", paste0("Only letters, numbers, and underscore are allowed. Input: ", input$renameclustersNewClusterName))
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
      output$renameclusterscheck_OK <- reactive(FALSE)
    }else{
      # check cluster name duplicates
      if (input$renameclustersNewClusterName %in% colnames(data$obj@meta.data)) {
          showModal(modalDialog(
            title = tagList(icon("exclamation-triangle"), "Name in use"),
            tags$div(
              tags$p("That column name already exists in the metadata."),
              tags$small(style = "color: #5C636A;", "Choose a name that is not used yet.")
            ),
            footer = modalButton("OK"),
            easyClose = TRUE,
            size = "m"
          ))
      }else{
        # show dimension plot
        cds <- data$obj
        Seurat::Idents(cds) <- input$renameclustersClusterResolution
        new_names_mapping <- cell_annotation_df()$New_Name
        names(new_names_mapping) <- cell_annotation_df()$Old_Name
        cds <- Seurat::RenameIdents(cds, new_names_mapping)
        if (length(data$reduction_options) == 0) {
          output$renameclusterdimplot <- renderPlot(empty_plot_no_reduction)
        } else {
          output$renameclusterdimplot <- renderPlot(Seurat::DimPlot(cds,
                                                                    reduction = resolve_reduction_choice(input$renameclustersDimensionReduction),
                                                                    label = TRUE,
                                                                    label.size = num_or(input$renameclustersLabelSize, 7)))
        }
        new_anno_mapping$NewClusterName <- input$renameclustersNewClusterName
        new_anno_mapping$OldClusterName = input$renameclustersClusterResolution
        new_anno_mapping$mapping = cell_annotation_df()
        # output$updated_df_output <- renderPrint({ # for debug
        #   str(reactiveValuesToList(new_anno_mapping))
        # })
        output$renameclusterscheck_OK <- reactive(TRUE)
      }
    }
  })

  output$renameclustersNewClusterNamehints.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing renameclustersNewClusterNamehints.UI...")}
    p(paste0("Use a name that does not already exist in the metadata. Allowed: letters, numbers, spaces, -, + and _. Spaces at either end are removed automatically."),
      class = "se-note-text")
  })

  observeEvent(input$renameclustersSubmit, {
    new_anno_mapping_list <- reactiveValuesToList(new_anno_mapping)
    need_update_data <- FALSE

    if (new_anno_mapping_list$NewClusterName == ''){
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Run Check first"),
        tags$div(
          tags$p("Click Check to validate the new names before submitting."),
          tags$small(style = "color: #5C636A;", "Nothing has been saved yet.")
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
    }else if(new_anno_mapping_list$NewClusterName %in% colnames(data$obj@meta.data)){
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Already submitted"),
        tags$div(
          tags$p("A column with this name already exists in the metadata."),
          tags$small(style = "color: #5C636A;", "This mapping was submitted already; do not submit it twice.")
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
    }else{
      cds <- data$obj
      Seurat::Idents(cds) <- new_anno_mapping_list$OldClusterName
      new_names_mapping <- new_anno_mapping_list$mapping$New_Name
      names(new_names_mapping) <- new_anno_mapping_list$mapping$Old_Name
      cds <- Seurat::RenameIdents(cds, new_names_mapping)
      cds@meta.data[, new_anno_mapping_list$NewClusterName] <- Idents(cds)
      data$obj <- cds
      data$cluster_options <- prepare_cluster_options(df = data$obj@meta.data,
                                                      verbose = getOption('SeuratExplorerVerbose'))
      data$split_options <- prepare_split_options(df = data$obj@meta.data,
                                                  max.level = data$split_maxlevel,
                                                  verbose = getOption('SeuratExplorerVerbose'))
      data$version <- data$version + 1
      showModal(modalDialog(
        title = tagList(
          icon("check-circle", style = "color: #047857; margin-right: 5px;"),
          "Saved"
        ),
        tags$div(
          tags$p("The new annotation was added."),
          tags$small(style = "color: #5C636A;", "Your changes have been saved.")
        ),
        footer = modalButton("OK"),
        easyClose = TRUE,
        size = "m"
      ))
      showNotification(  ui = tagList(
        icon("check-circle", style = "color: #047857; margin-right: 5px;"),
        "Cluster renamed."
      ), type = "message", duration = 5)
    }
  })

  output$renameclustersDownload <- downloadHandler(
    filename = function() {
      "new_annotation_mapping.csv"
    },
    content = function(file) {
      new_anno_mapping_list <- reactiveValuesToList(new_anno_mapping)
      df <- new_anno_mapping_list$mapping
      colnames(df) <- c(new_anno_mapping_list$OldClusterName, new_anno_mapping_list$NewClusterName)
      write.csv(df, file, row.names = FALSE)
    }
  )

  ############################## Reorder Clusters

  # Levels of the selected resolution, in their current factor order.
  reorderclustersLevels <- reactive({
    req(input$reorderclustersClusterResolution)
    req(input$reorderclustersClusterResolution %in% colnames(data$obj@meta.data))
    lv <- levels(data$obj@meta.data[[input$reorderclustersClusterResolution]])
    validate(need(length(lv) > 1,
                  "This column has fewer than two levels and cannot be reordered."))
    lv
  })

  output$reorderclustersOrder.UI <- renderUI({
    if(verbose){message("SeuratExplorer: preparing reorderclustersOrder.UI...")}
    shinyjqui::orderInput(inputId = "reorderclustersOrder",
                          label = "Drag to set the level order:",
                          items = reorderclustersLevels(),
                          width = "100%")
  })

  # Use the dragged order only when it is a complete permutation of the levels.
  reorderclustersOrder.Safe <- reactive({
    lv <- reorderclustersLevels()
    ord <- as.character(input$reorderclustersOrder)
    if (length(ord) == length(lv) && setequal(ord, lv)) ord else lv
  })

  output$reorderclustersdimplot <- renderPlot({
    req(data$obj, input$reorderclustersDimensionReduction)
    if (length(data$reduction_options) == 0) {
      return(empty_plot_no_reduction)
    }

    col <- input$reorderclustersClusterResolution
    lv <- reorderclustersOrder.Safe()

    cds <- data$obj
    cds@meta.data[[col]] <- factor(as.character(cds@meta.data[[col]]), levels = lv)

    # Custom colours stay attached to cluster labels, not positions.
    cols <- NULL
    color_map <- get_cluster_color_map(data, col)
    if (!is.null(color_map)) {
      cols <- unname(complete_cluster_colors(color_map, lv))
    }

    Seurat::DimPlot(cds,
                    reduction = resolve_reduction_choice(input$reorderclustersDimensionReduction),
                    group.by = col,
                    label = TRUE,
                    label.size = num_or(input$reorderclustersLabelSize, 7),
                    cols = cols)
  })

  observeEvent(input$reorderclustersReset, {
    shinyjqui::updateOrderInput(session, "reorderclustersOrder",
                                items = reorderclustersLevels())
  }, ignoreInit = TRUE)

  observeEvent(input$reorderclustersApply, {
    col <- input$reorderclustersClusterResolution
    lv <- reorderclustersOrder.Safe()

    req(data$obj, col %in% colnames(data$obj@meta.data))
    cur <- levels(data$obj@meta.data[[col]])

    if (length(cur) != length(lv) || !setequal(cur, lv)) {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Incomplete order"),
        "The new order must contain every current level exactly once.",
        easyClose = TRUE, footer = modalButton("OK"), size = "m"
      ))
      return()
    }

    if (identical(cur, lv)) {
      showNotification("Cluster order unchanged.", type = "message", duration = 3)
      return()
    }

    cds <- data$obj
    cds@meta.data[[col]] <- factor(as.character(cds@meta.data[[col]]), levels = lv)

    # Re-level active Idents only when they represent this same grouping.
    if (identical(as.character(SeuratObject::Idents(cds)),
                  as.character(cds@meta.data[[col]])) &&
        setequal(levels(SeuratObject::Idents(cds)), lv)) {
      SeuratObject::Idents(cds) <- factor(as.character(SeuratObject::Idents(cds)),
                                          levels = lv)
    }

    data$obj <- cds
    data$cluster_options <- prepare_cluster_options(
      df = data$obj@meta.data,
      verbose = getOption('SeuratExplorerVerbose'))
    data$split_options <- prepare_split_options(
      df = data$obj@meta.data,
      max.level = data$split_maxlevel,
      verbose = getOption('SeuratExplorerVerbose'))
    data$version <- data$version + 1

    # Invalidate staged Rename Clusters state for the same column.
    if (identical(input$renameclustersClusterResolution, col)) {
      new_anno_mapping$NewClusterName <- ''
      new_anno_mapping$OldClusterName <- ''
      new_anno_mapping$mapping <- data.frame()
      output$renameclusterscheck_OK <- reactive(FALSE)
    }

    showNotification(
      ui = tagList(
        icon("check-circle", style = "color: #047857; margin-right: 5px;"),
        "Cluster levels reordered."
      ),
      type = "message", duration = 5
    )
  }, ignoreInit = TRUE)

  ############################## Search features
  # output the features dataset
  output$dataset_features <- DT::renderDT(server = FALSE, {
    req(input$FeaturesDataframeAssay)
    # Show data. Like the DEGs result tables, keep one client-side <table>
    # (no scrollX / fixedColumns) with rownames hidden and autoWidth = FALSE:
    # the header and body then share one layout, so FeatureName stays aligned
    # with its cells, and the Buttons CSV/Excel exports receive every row
    # instead of only the current page of a server-side table.
    DT::datatable(data$gene_annotations_list[[input$FeaturesDataframeAssay]],
                  extensions = 'Buttons',
                  rownames = FALSE,
                  options = list(scrollX = FALSE,
                                 paging = TRUE, searching = TRUE,
                                 autoWidth = FALSE,
                                 ordering = TRUE, dom = 'Bfrtip',
                                 buttons = list('copy',
                                                list(extend = 'csv',
                                                     title = paste0("features-from-", input$FeaturesDataframeAssay)),
                                                list(extend = 'excel',
                                                     title = paste0("features-from-", input$FeaturesDataframeAssay)))))
  })

  ############################### Render metadata table
  # Server set to TRUE: https://stackoverflow.com/questions/50039186/add-download-buttons-in-dtrenderdatatable
  # when sever is set to TRUE, to download the whole data in DT button extensions.https://github.com/rstudio/DT/issues/267
  output$dataset_meta <- DT::renderDT(server=TRUE,{
    req(data$obj)
    # Show data
    DT::datatable(data$obj@meta.data,
                  callback = DT::JS("$('div.dt-buttons').append($('#download_meta_data'));"),
                  extensions = 'Buttons',
                  options = list(scrollX=TRUE,
                                 # lengthMenu = c(5,10,15),
                                 #paging = TRUE,
                                 #searching = TRUE,
                                 #fixedColumns = TRUE,
                                 #autoWidth = TRUE,
                                 ordering = TRUE,
                                 dom = 'Bfrtip',
                                 buttons = list('copy')
                  ))
  })

  output$download_meta_data <- downloadHandler(
    filename = function() {
      "cell-metadata.csv"
    },
    content = function(file) {
      write.csv(data$obj@meta.data, file)
    }
  )

  ############################### Render Object structure
  output$object_structure <- renderPrint({
    req(data$obj)
    str(data$obj, max.level = input$ObjectStrutureLevel) # Display the structure of the data frame
  })

  # The About tab knits the README. It is rendered on demand (the tab is hidden
  # until opened, so Shiny suspends this output), which keeps app startup fast.
  output$about_page <- renderUI({
    tryCatch(
      HTML(markdown::markdownToHTML(
        knitr::knit(system.file("extdata", "README.Rmd", package = "SeuratExplorer"),
                    quiet = TRUE),
        fragment.only = TRUE)),
      error = function(e) {
        p(paste("Could not render the About page:", conditionMessage(e)))
      })
  })

  ################################ Cluster Colors

  # Draft palette being edited in the UI (not yet submitted)
  cluster_color_draft <- reactiveValues(col = NULL, levels = character(0), colors = character(0),
                                        preview_reduction = NULL)
  # Bumped when the whole palette changes at once (Apply / Reset / Import) so
  # the picker list is rebuilt from the draft values.
  cluster_color_picker_version <- reactiveVal(0L)

  output$ClusterColorsResolution.UI <- renderUI({
    req(data$obj)
    choices <- data$cluster_options
    # Keep the user's current selection when this selector is rebuilt (Submit
    # writes data$obj, which invalidates this renderUI). isolate() reads the
    # value without adding a dependency on the input itself.
    current <- isolate(input$ClusterColorsResolution)
    selected <- if (!is.null(current) && current %in% choices) {
      current
    } else if (!is.null(data$cluster_default) &&
               data$cluster_default %in% choices) {
      data$cluster_default
    } else {
      choices[1]
    }
    selectInput("ClusterColorsResolution", "Cluster Resolution:",
                choices = choices, selected = selected)
  })

  # `data$obj` is deliberately NOT part of the event list: Shiny would run
  # identical() on the whole Seurat object on every flush. Path + version is a
  # cheap proxy (version is bumped by every annotation change).
  observeEvent(list(input$ClusterColorsResolution, data$Path, data$version,
                    data$cluster_colors), {
    req(data$obj, input$ClusterColorsResolution)
    col <- input$ClusterColorsResolution
    if (!(col %in% colnames(data$obj@meta.data))) return()
    lv <- levels(data$obj@meta.data[[col]])
    if (is.null(lv)) lv <- sort(unique(as.character(data$obj@meta.data[[col]])))
    cluster_color_draft$col <- col
    cluster_color_draft$levels <- lv
    cluster_color_draft$colors <- complete_cluster_colors(data$cluster_colors[[col]], lv)
  }, ignoreInit = FALSE)

  output$ClusterColorPickers.UI <- renderUI({
    # Rebuild only when the level set changes or Apply/Reset/Import changed the
    # whole palette. Ordinary edits do not bump this value, so dragging in one
    # picker is not interrupted.
    cluster_color_picker_version()
    lv <- cluster_color_draft$levels
    cols <- isolate(cluster_color_draft$colors)
    if (length(lv) == 0) {
      return(p("No cluster groups available.", style = "color: #5C636A; font-size: 12px;"))
    }
    if (length(cols) != length(lv)) cols <- complete_cluster_colors(NULL, lv)
    lapply(seq_along(lv), function(i) {
      fluidRow(
        column(5, div(style = "padding-top: 6px; font-size: 13px; color: #374151; word-break: break-all;",
                      lv[i])),
        column(7, colourpicker::colourInput(
          inputId = paste0("clustercolor_", i),
          label = NULL,
          value = if (is.na(cols[i])) "#808080" else unname(cols[i]),
          # "both" + "square": a hex text field plus a full colour picker, so
          # any colour can be typed or picked (not just a fixed swatch list).
          showColour = "both",
          palette = "square",
          width = "100%"
        ))
      )
    })
  })

  # Mirror the pickers into the draft. isolate() avoids a dependency on the
  # draft itself, so writing it back does not re-trigger this observer.
  observe({
    req(data$obj)
    lv <- cluster_color_draft$levels
    n <- length(lv)
    if (n == 0) return()
    cur <- isolate(cluster_color_draft$colors)
    if (length(cur) != n) return()
    vals <- cur
    changed <- FALSE
    for (i in seq_len(n)) {
      v <- input[[paste0("clustercolor_", i)]]
      # only accept a complete hex value: partial typed input must not
      # re-render the preview on every keystroke
      if (!is.null(v) && is_hex_color(v) && !identical(v, cur[[i]])) {
        vals[[i]] <- v
        changed <- TRUE
      }
    }
    if (changed) cluster_color_draft$colors <- vals
  })

  observeEvent(input$ClusterColorApplyPalette, {
    lv <- cluster_color_draft$levels
    n <- length(lv)
    if (n == 0) return()
    choice <- input$ClusterColorPalette

    # getColors() returns exactly n colours: it uses the named palette when it
    # is long enough and generates additional distinct colours otherwise.
    cols <- getColors(color.platte = color_list, choice = choice, n = n)
    if (length(cols) != n) cols <- scales::hue_pal()(n)

    palette_n <- if (identical(choice, "default") || identical(choice, "auto")) {
      n
    } else {
      length(color_list[[choice]])
    }
    if (!is.finite(palette_n)) palette_n <- n

    cluster_color_draft$colors <- unname(cols)
    cluster_color_picker_version(isolate(cluster_color_picker_version()) + 1L)
    msg <- if (palette_n < n) {
      paste0("Applied ", n, " colors (", palette_n, " from the palette, ",
             n - palette_n, " generated to fill the remaining groups).")
    } else {
      paste0("Applied ", n, " color(s).")
    }
    showNotification(ui = tagList(
      icon("palette", style = "margin-right: 5px;"),
      msg
    ), type = "message", duration = 5)
  }, ignoreInit = TRUE)

  observeEvent(input$ClusterColorReset, {
    req(data$obj)
    col <- cluster_color_draft$col
    lv <- cluster_color_draft$levels
    if (is.null(col) || length(lv) == 0) return()
    cols <- complete_cluster_colors(data$cluster_colors[[col]], lv)
    cluster_color_draft$colors <- cols
    cluster_color_picker_version(isolate(cluster_color_picker_version()) + 1L)
  }, ignoreInit = TRUE)

  observeEvent(input$ClusterColorClearSaved, {
    req(data$obj)
    col <- cluster_color_draft$col
    if (is.null(col)) return()
    # Destructive: ask before removing the saved palette.
    showModal(modalDialog(
      title = "Remove saved colors?",
      tags$p(paste0("Saved colors for '", col,
                    "' will be removed. You can set them again and Submit.")),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("ClusterColorClearSavedConfirm", "Remove", class = "btn-danger btn-action")
      ),
      easyClose = TRUE
    ))
  }, ignoreInit = TRUE)

  observeEvent(input$ClusterColorClearSavedConfirm, {
    removeModal()
    req(data$obj)
    col <- cluster_color_draft$col
    if (is.null(col)) return()
    cc <- data$cluster_colors
    if (is.null(cc)) cc <- list()
    cc[[col]] <- NULL
    data$cluster_colors <- cc

    obj <- data$obj
    if (!is.null(obj@misc$SeuratExplorer) &&
        !is.null(obj@misc$SeuratExplorer$cluster_colors)) {
      cc_obj <- obj@misc$SeuratExplorer$cluster_colors
      cc_obj[[col]] <- NULL
      obj@misc$SeuratExplorer$cluster_colors <-
        if (length(cc_obj) == 0) NULL else cc_obj
    }
    data$obj <- obj
    data$version <- data$version + 1
    showNotification(ui = tagList(icon("trash", style = "margin-right: 5px;"),
                                  "Saved colors removed for this resolution."),
                     type = "message", duration = 5)
  }, ignoreInit = TRUE)

  observeEvent(input$ClusterColorSubmit, {
    req(data$obj)
    col <- cluster_color_draft$col
    lv <- cluster_color_draft$levels
    cols <- isolate(cluster_color_draft$colors)
    if (is.null(col) || length(lv) == 0 || length(cols) != length(lv)) {
      show_error("Nothing to save", "Choose a cluster resolution first.")
      return()
    }
    if (any(!nzchar(cols))) {
      show_error("Invalid colors", "Every group needs a color.")
      return()
    }
    names(cols) <- lv
    cc <- data$cluster_colors
    if (is.null(cc)) cc <- list()
    cc[[col]] <- cols
    data$cluster_colors <- cc

    # Persist inside the object too, so an exported object keeps its colours.
    obj <- data$obj
    if (is.null(obj@misc$SeuratExplorer)) obj@misc$SeuratExplorer <- list()
    obj@misc$SeuratExplorer$cluster_colors <- cc
    data$obj <- obj
    data$version <- data$version + 1

    dup <- sum(duplicated(unname(cols)))
    showNotification(ui = tagList(
      icon("check-circle", style = "color: #047857; margin-right: 5px;"),
      paste0("Colors saved for ", length(lv), " groups."),
      if (dup > 0) paste0(" Warning: ", dup, " duplicate color(s) are in use.")
    ), type = if (dup > 0) "warning" else "message", duration = 6)
  }, ignoreInit = TRUE)

  output$ClusterColorStatus <- renderText({
    lv <- cluster_color_draft$levels
    if (length(lv) == 0) return("")
    cols <- cluster_color_draft$colors
    dup <- sum(duplicated(unname(cols)))
    col <- cluster_color_draft$col
    saved <- if (is.null(col)) NULL else data$cluster_colors[[col]]
    base <- complete_cluster_colors(saved, lv)
    dirty <- !identical(unname(base), unname(cols))
    paste0(length(lv), " groups · ",
           if (is.null(saved)) "no saved colors" else "saved colors loaded",
           if (dirty) " · unsaved changes",
           if (dup > 0) paste0(" · ", dup, " duplicate(s)"))
  })

  # Embedding used by the preview only: the colours are assigned per cluster, so
  # looking at the same colours on another embedding changes nothing else.
  output$ClusterColorsPreviewReduction.UI <- renderUI({
    req(data$obj)
    reds <- data$reduction_options
    if (length(reds) < 2) return(NULL)
    sel <- cluster_color_draft$preview_reduction
    if (is.null(sel) || !(sel %in% reds)) sel <- data$reduction_default
    if (is.null(sel) || !(sel %in% reds)) sel <- reds[1]
    div(style = "max-width: 320px;",
      selectInput("ClusterColorsPreviewReduction", "Preview on:", choices = reds,
                  selected = sel, width = "100%"))
  })

  # Keep the user's preview choice when the selector is rebuilt (a new
  # resolution, or the data update after Submit).
  observeEvent(input$ClusterColorsPreviewReduction, {
    if (!is.null(input$ClusterColorsPreviewReduction)) {
      cluster_color_draft$preview_reduction <- input$ClusterColorsPreviewReduction
    }
  }, ignoreInit = TRUE)

  output$clustercolors_preview <- renderPlot({
    req(data$obj)
    col <- cluster_color_draft$col
    if (is.null(col) || !(col %in% colnames(data$obj@meta.data))) return(empty_plot)
    if (length(data$reduction_options) == 0) return(empty_plot_no_reduction)

    red <- input$ClusterColorsPreviewReduction
    if (is.null(red) || !(red %in% data$reduction_options)) {
      red <- data$reduction_default
    }
    if (is.null(red) || !(red %in% data$reduction_options)) {
      red <- data$reduction_options[1]
    }

    cds <- data$obj
    lv <- levels(cds@meta.data[[col]])
    if (is.null(lv)) lv <- sort(unique(as.character(cds@meta.data[[col]])))
    draft <- cluster_color_draft$colors
    names(draft) <- cluster_color_draft$levels
    cols <- complete_cluster_colors(draft, lv)

    Seurat::DimPlot(cds, reduction = red, group.by = col,
                    label = isTRUE(input$ClusterColorShowLabels),
                    label.size = num_or(input$ClusterColorLabelSize, 7),
                    cols = unname(cols), pt.size = 0.8)
  })

  # Snapshot for the download handler (which runs outside a reactive context).
  cluster_color_snapshot <- new.env(parent = emptyenv())
  cluster_color_snapshot$levels <- character(0)
  cluster_color_snapshot$colors <- character(0)
  cluster_color_snapshot$col <- NULL
  observe({
    cluster_color_snapshot$levels <- cluster_color_draft$levels
    cluster_color_snapshot$colors <- cluster_color_draft$colors
    cluster_color_snapshot$col <- cluster_color_draft$col
  })

  output$download_cluster_colors <- downloadHandler(
    filename = function() {
      col <- cluster_color_snapshot$col
      paste0(gsub("[^A-Za-z0-9._-]+", "_", if (is.null(col)) "cluster" else col),
             "_cluster_colors_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      lv <- cluster_color_snapshot$levels
      cols <- cluster_color_snapshot$colors
      if (length(lv) == 0 || length(cols) != length(lv)) {
        utils::write.csv(data.frame(cluster = character(0), color = character(0)),
                         file, row.names = FALSE)
        return(invisible(NULL))
      }
      utils::write.csv(data.frame(cluster = lv, color = unname(cols),
                                  stringsAsFactors = FALSE),
                       file, row.names = FALSE)
    }
  )

  observeEvent(input$ClusterColorImportFile, {
    req(input$ClusterColorImportFile)
    lv <- cluster_color_draft$levels
    if (length(lv) == 0) return()
    df <- tryCatch(
      utils::read.csv(input$ClusterColorImportFile$datapath, stringsAsFactors = FALSE),
      error = function(e) NULL)
    if (is.null(df) || ncol(df) < 2) {
      show_error("Import failed",
                 "The CSV must contain at least two columns: cluster and color.")
      return()
    }
    names(df)[1:2] <- c("cluster", "color")
    df$cluster <- trimws(as.character(df$cluster))
    df$color <- trimws(as.character(df$color))
    bad <- !is_hex_color(df$color)
    if (any(bad)) {
      show_error("Import failed",
                 paste0(sum(bad), " row(s) do not contain a valid hex color (e.g. #E41A1C)."))
      return()
    }
    unknown <- setdiff(df$cluster, lv)
    df <- df[df$cluster %in% lv, , drop = FALSE]

    cols <- cluster_color_draft$colors
    names(cols) <- lv
    if (nrow(df) > 0) cols[df$cluster] <- df$color
    cluster_color_draft$colors <- unname(cols[lv])
    cluster_color_picker_version(isolate(cluster_color_picker_version()) + 1L)
    showNotification(ui = tagList(
      icon("file-import", style = "margin-right: 5px;"),
      paste0("Imported ", nrow(df), " color(s). Click Submit to apply them."),
      if (length(unknown) > 0) {
        paste0(" Ignored ", length(unknown), " group(s) not in this resolution.")
      }
    ), type = "message", duration = 6)
  }, ignoreInit = TRUE)

  ################################ Export Data
  # Can be turned off for multi-user deployments with
  # options(SeuratExplorerEnableObjectExport = FALSE).
  if (isTRUE(getOption("SeuratExplorerEnableObjectExport", TRUE))) {

    ## ---- filter rows (same interaction as DEGs Step 1) --------------------
    exportFilterState <- reactiveValues(count = 1)

    export_max_filters <- function() {
      n <- length(data$cluster_options)
      max(1L, min(n, 50L))
    }

    observeEvent(input$ExportAddFilter, {
      if (exportFilterState$count < export_max_filters()) {
        exportFilterState$count <- exportFilterState$count + 1
      }
    }, ignoreInit = TRUE)

    lapply(2:50, function(ii) {
      observeEvent(input[[paste0("ExportRemoveFilter_", ii)]], {
        if (ii <= exportFilterState$count) {
          exportFilterState$count <- exportFilterState$count - 1
        }
      }, ignoreInit = TRUE)
    })

    lapply(1:50, function(ii) {
      observeEvent(input[[paste0("ExportSubsetCells_", ii)]], {
        req(data$obj)
        col <- input[[paste0("ExportSubsetCells_", ii)]]
        if (!is.null(col) && col %in% colnames(data$obj@meta.data)) {
          shinyWidgets::updatePickerInput(session,
            inputId = paste0("ExportSubsetCellsValues_", ii),
            choices = levels(data$obj@meta.data[, col]),
            selected = levels(data$obj@meta.data[, col]))
        }
      }, ignoreInit = FALSE, ignoreNULL = TRUE)
    })

    output$ExportFilterRows.UI <- renderUI({
      req(data$obj)
      if (length(data$cluster_options) == 0) {
        return(p("No cluster/metadata column is available for filtering; the whole object will be exported.",
                 style = "color: #5C636A; font-size: 12px;"))
      }
      n <- exportFilterState$count
      if (!is.numeric(n) || length(n) != 1 || n < 1) n <- 1L
      lapply(seq_len(n), function(i) {
        cur_col <- isolate(input[[paste0("ExportSubsetCells_", i)]])
        cur_vals <- isolate(input[[paste0("ExportSubsetCellsValues_", i)]])
        eff_col <- if (!is.null(cur_col) && cur_col %in% colnames(data$obj@meta.data)) {
          cur_col
        } else {
          data$cluster_options[1]
        }
        picker_choices <- levels(data$obj@meta.data[, eff_col])
        picker_selected <- if (!is.null(cur_vals)) cur_vals else picker_choices

        fluidRow(
          column(6, selectInput(
            paste0("ExportSubsetCells_", i),
            label = if (i == 1) "Filter Cells By:" else paste0("Filter ", i, " By:"),
            choices = data$cluster_options,
            selected = cur_col
          )),
          column(5, shinyWidgets::pickerInput(
            inputId = paste0("ExportSubsetCellsValues_", i),
            label = "Keep:",
            choices = picker_choices,
            selected = picker_selected,
            multiple = TRUE,
            options = shinyWidgets::pickerOptions(actionsBox = TRUE, size = 10,
                                                  selectedTextFormat = "count > 3")
          )),
          column(1, if (i > 1) actionLink(
            paste0("ExportRemoveFilter_", i),
            label = NULL, icon = icon("times-circle"),
            style = "color: #B42318; font-size: 16px; margin-top: 25px;"
          ))
        )
      })
    })

    output$ExportAddFilter.UI <- renderUI({
      if (exportFilterState$count < export_max_filters()) {
        div(style = "margin-top: 8px;",
          actionLink("ExportAddFilter", label = NULL, icon = icon("plus-circle"),
                     style = "color: #047857; font-size: 16px;"),
          tags$span("Add filter condition",
                    style = "color: #5C636A; font-size: 13px; margin-left: 4px;")
        )
      }
    })

    observeEvent(input$ExportResetFilters, {
      req(data$obj)
      exportFilterState$count <- 1
      first_col <- data$cluster_options[1]
      updateSelectInput(session, "ExportSubsetCells_1", selected = first_col)
      if (!is.null(first_col) && first_col %in% colnames(data$obj@meta.data)) {
        shinyWidgets::updatePickerInput(session, "ExportSubsetCellsValues_1",
          choices = levels(data$obj@meta.data[, first_col]),
          selected = levels(data$obj@meta.data[, first_col]))
      }
      updateCheckboxInput(session, "ExportKeepNA", value = FALSE)
    }, ignoreInit = TRUE)

    ## ---- cell selection --------------------------------------------------
    # Only metadata is touched here, so the preview stays cheap even for
    # objects with millions of cells: no Seurat subset is built until download.
    export_filter_mask <- reactive({
      req(data$obj)
      meta <- data$obj@meta.data
      n <- nrow(meta)
      keep <- rep(TRUE, n)
      na_mask <- rep(FALSE, n)
      filters <- character(0)
      n_rows <- exportFilterState$count
      if (!is.numeric(n_rows) || length(n_rows) != 1 || n_rows < 1) n_rows <- 1L
      keep_na <- isTRUE(input$ExportKeepNA)

      for (i in seq_len(n_rows)) {
        col <- input[[paste0("ExportSubsetCells_", i)]]
        vals <- input[[paste0("ExportSubsetCellsValues_", i)]]
        if (is.null(col) || is.null(vals) || length(vals) == 0 ||
            !(col %in% colnames(meta))) next
        col_values <- as.character(meta[[col]])
        na_mask <- na_mask | (keep & is.na(col_values))
        hit <- col_values %in% as.character(vals)
        if (keep_na) hit <- hit | is.na(col_values)
        keep <- keep & hit
        filters <- c(filters, paste0(col, " in [", paste(vals, collapse = ", "), "]"))
      }

      list(keep = keep, n_keep = sum(keep), n_total = n,
           n_na = sum(na_mask), keep_na = keep_na, filters = filters)
    })

    # object.size() walks the whole object, so evaluate it once per dataset
    export_object_bytes <- reactive({
      req(data$obj)
      as.numeric(object.size(data$obj))
    })

    output$ExportSummary.UI <- renderUI({
      st <- export_filter_mask()
      pct <- if (st$n_total > 0) round(st$n_keep / st$n_total * 100, 1) else 0
      est <- tryCatch({
        bytes <- export_object_bytes() * st$n_keep / max(st$n_total, 1)
        format(structure(bytes, class = "object_size"), units = "auto")
      }, error = function(e) "unknown")

      tagList(
        h4(paste0(format(st$n_keep, big.mark = ","), " / ",
                  format(st$n_total, big.mark = ","), " cells  (", pct, "%)"),
           style = "color: #1D4ED8; margin-top: 0;"),
        p(paste0("Estimated object size: ~", est, " (before compression)"),
          style = "color: #5C636A; font-size: 12px; margin-bottom: 4px;"),
        if (isTRUE(st$keep_na) && st$n_na > 0) {
          p(paste0(format(st$n_na, big.mark = ","),
                   " cell(s) have NA in a filter column and are kept."),
            style = "color: #92400E; font-size: 12px; margin: 0;")
        } else if (!isTRUE(st$keep_na) && st$n_na > 0) {
          p(paste0(format(st$n_na, big.mark = ","),
                   " cell(s) were excluded because a filter column is NA."),
            style = "color: #92400E; font-size: 12px; margin: 0;")
        }
      )
    })

    output$ExportPreviewGroup.UI <- renderUI({
      req(data$obj)
      if (length(data$cluster_options) == 0) return(NULL)
      current <- isolate(input$ExportPreviewGroup)
      selected <- if (!is.null(current) && current %in% data$cluster_options) {
        current
      } else if (!is.null(data$cluster_default) &&
                 data$cluster_default %in% data$cluster_options) {
        data$cluster_default
      } else {
        data$cluster_options[1]
      }
      selectInput("ExportPreviewGroup", "Preview grouped by:",
                  choices = data$cluster_options,
                  selected = selected)
    })

    output$export_preview_table <- DT::renderDT(server = FALSE, {
      req(data$obj)
      st <- export_filter_mask()
      g <- input$ExportPreviewGroup
      if (is.null(g) || !(g %in% colnames(data$obj@meta.data))) return(NULL)

      vals <- as.character(data$obj@meta.data[[g]])
      vals[is.na(vals)] <- "(NA)"
      lev <- sort(unique(vals))
      total <- as.integer(table(factor(vals, levels = lev)))
      kept <- as.integer(table(factor(vals[st$keep], levels = lev)))
      df <- data.frame(
        Level = lev,
        `Total cells` = total,
        `Kept cells` = kept,
        `Kept (%)` = ifelse(total > 0, round(kept / total * 100, 1), 0),
        check.names = FALSE, stringsAsFactors = FALSE
      )
      DT::datatable(df, rownames = FALSE,
                    options = list(dom = "t", paging = FALSE, ordering = FALSE,
                                   columnDefs = list(list(className = "dt-center",
                                                          targets = "_all"))))
    })

    output$ExportDownload.UI <- renderUI({
      st <- export_filter_mask()
      if (st$n_keep < 1) {
        return(tags$button(
          class = "btn btn-primary btn-action", disabled = "disabled",
          style = "width: 100%; padding: 12px; border-radius: 8px; font-weight: 600;",
          icon("ban"), " No cells to export"))
      }
      downloadButton("download_export_object",
                     label = paste0("Download (", format(st$n_keep, big.mark = ","), " cells)"),
                     class = "btn-primary btn-action",
                     style = "width: 100%;")
    })

    ## ---- state snapshot for the download handler -------------------------
    # downloadHandler's content() runs outside a reactive context, so it must
    # not read input$ directly. Everything it needs is mirrored here.
    export_state <- new.env(parent = emptyenv())
    export_state$mask <- NULL
    export_state$n_keep <- 0L
    export_state$n_total <- 0L
    export_state$format <- "qs2"
    export_state$label <- "SeuratObject"
    export_state$filters <- character(0)
    export_state$drop_scale <- FALSE
    export_state$droplevels <- FALSE
    export_state$provenance <- TRUE
    export_state$rds_compress <- "gzip"
    export_state$qs_level <- 3L

    observe({
      st <- export_filter_mask()
      export_state$mask <- st$keep
      export_state$n_keep <- st$n_keep
      export_state$n_total <- st$n_total
      export_state$filters <- st$filters
      export_state$format <- if (identical(input$ExportFormat, "rds")) "rds" else "qs2"
      export_state$drop_scale <- isTRUE(input$ExportDropScaleData)
      export_state$droplevels <- isTRUE(input$ExportDroplevels)
      export_state$provenance <- !identical(input$ExportWriteProvenance, FALSE)
      if (!is.null(input$ExportRdsCompress)) {
        export_state$rds_compress <- input$ExportRdsCompress
      }
      lvl <- suppressWarnings(as.integer(input$ExportQsLevel))
      if (length(lvl) != 1 || is.na(lvl)) lvl <- 3L
      export_state$qs_level <- lvl
      label <- tryCatch(data$obj@project.name, error = function(e) NULL)
      if (is.null(label) || !nzchar(label)) label <- "SeuratObject"
      export_state$label <- gsub("[^A-Za-z0-9._-]+", "_", label)
    })

    output$download_export_object <- downloadHandler(
      filename = function() {
        paste0(export_state$label,
               "_subset_", export_state$n_keep,
               "_", format(Sys.Date(), "%Y%m%d"),
               ".", export_state$format)
      },
      content = function(file) {
        req(data$obj)
        obj <- data$obj

        keep <- export_state$mask
        if (is.null(keep) || length(keep) != ncol(obj)) {
          keep <- rep(TRUE, ncol(obj))
        }
        if (!all(keep)) {
          obj <- subset_Seurat(obj, cells = colnames(obj)[keep])
        }
        if (isTRUE(export_state$drop_scale)) {
          obj <- drop_scale_data(obj)
        }
        if (isTRUE(export_state$droplevels)) {
          obj@meta.data[] <- lapply(obj@meta.data, function(x) {
            if (is.factor(x)) droplevels(x) else x
          })
        }
        if (isTRUE(export_state$provenance)) {
          if (is.null(obj@misc$SeuratExplorer)) {
            obj@misc$SeuratExplorer <- list()
          }
          obj@misc$SeuratExplorer$export <- list(
            time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            cells_exported = ncol(obj),
            cells_total = export_state$n_total,
            filters = export_state$filters,
            format = export_state$format,
            drop_scale_data = isTRUE(export_state$drop_scale),
            seurat_explorer_version = as.character(utils::packageVersion("SeuratExplorer"))
          )
        }

        if (identical(export_state$format, "rds")) {
          compress <- export_state$rds_compress
          if (identical(compress, "none")) compress <- FALSE
          saveRDS(obj, file = file, compress = compress)
        } else {
          qs2::qs_save(obj, file = file, compress_level = export_state$qs_level)
        }
      }
    )
  }

}


#' Server
#' @import shiny shinydashboard shinyWidgets
#' @import ggplot2 Seurat SeuratObject
#' @importFrom utils write.csv
#' @importFrom shinyjs reset
#' @importFrom methods validObject
#' @param input Input from the UI
#' @param output Output to send back to UI
#' @param session from shiny server function
#'
#' @export
#' @return the server functions of shiny app
#'
server <- function(input, output, session) {
  ## Dataset tab ----
  # reactiveValues: Create an object for storing reactive values,similar to a list,
  # but with special capabilities for reactive programming.
  data = reactiveValues(obj = NULL,
                        loaded = FALSE,
                        Name = NULL,
                        Path = NULL,
                        species = NULL,
                        reduction_options = NULL,
                        reduction_default = NULL,
                        assay_default = 'RNA',
                        cluster_options = NULL,
                        cluster_default = NULL,
                        gene_annotations_list = NULL,
                        assay_slots = c('counts', 'data', 'scale.data'),
                        assays_options = NULL,
                        assays_slots_options = NULL,
                        split_maxlevel = getOption("SeuratExplorerSplitOptionMaxLevel"),
                        split_options = NULL,
                        extra_qc_options = NULL,
                        cluster_colors = list(),
                        crop_backup = NULL,
                        version = 0)

  # reductions_options: xy axis coordinate
  # cluster_options/split_options/extra_qc_options all are column name from seurat object meta.data,
  # which will be used for later plot
  # load data after data selection
  observeEvent(input$dataset_file, {
    ext = tools::file_ext(input$dataset_file$datapath) # file_ext: returns the file (name) extensions
    # validate + need: check file name post-fix, in not rds or qs2, will throw an error
    if (!(tolower(ext) %in% c("qs2",'rds'))) {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Unsupported file"),
        tags$div(
          tags$p("This file does not look like a Seurat object."),
          tags$small(style = "color: #5C636A;", "Choose a file ending in .rds or .qs2.")
        ),
        easyClose = TRUE,
        footer = modalButton("OK"),
        size = "m"
      ))
      shinyjs::reset('dataset_file')
    }else{
      loaded <- load_seurat_object(path = input$dataset_file$datapath,
                                   data = data,
                                   verbose = getOption('SeuratExplorerVerbose'))
      if (!loaded) {
        shinyjs::reset('dataset_file')
      }
    }

  })

  observeEvent(input$demo_data, {
    shinyjs::disable("demo_data")
    on.exit(shinyjs::enable("demo_data"), add = TRUE)
    demo_url <- getOption("SeuratExplorerDemoDataURL")
    demo_md5 <- getOption("SeuratExplorerDemoDataMD5")
    demo_dest <- normalizePath(file.path(demo_cache_dir(), demo_cache_filename(demo_url)),
                               mustWork = FALSE)
    used_cache <- file.exists(demo_dest) && file.size(demo_dest) > 0
    # A cache written for another URL (or a truncated download) must not be
    # treated as the requested demo data.
    if (used_cache && !is.null(demo_md5) && nzchar(demo_md5)) {
      cached_md5 <- tryCatch(tolower(unname(tools::md5sum(demo_dest))),
                             error = function(e) NA_character_)
      if (!identical(cached_md5, tolower(demo_md5))) {
        used_cache <- FALSE
        unlink(demo_dest, force = TRUE)
      }
    }
    if (used_cache) {
      showModal(modalDialog(
        title = "Loading Demo Data",
        tags$div(
          style = "text-align: center; padding: 20px;",
          icon("circle-notch", class = "fa-spin fa-3x", style = "color: #1D4ED8; margin-bottom: 15px;"),
          tags$p("A previously downloaded demo data file was found at:"),
          tags$pre(style = "white-space: pre-wrap; word-break: break-all; margin: 10px 0;", demo_dest),
          tags$p("Loading the data ...", style = "color: #5C636A;")
        ),
        footer = NULL,
        easyClose = FALSE,
        size = "m"
      ))
    }
    ok <- tryCatch({
      if (!used_cache) {
        withProgress(message = "Downloading demo data ...", value = 0, {
          download_demo_data(url = demo_url, dest = demo_dest, session = session, expected_md5 = demo_md5)
        })
      }
      TRUE
    }, error = function(e) {
      if (file.exists(demo_dest)) {
        unlink(demo_dest, force = TRUE)
      }
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Download failed"),
        tags$div(
          tags$p("The demo data could not be downloaded."),
          tags$small(style = "color: #5C636A;", conditionMessage(e))
        ),
        easyClose = TRUE,
        footer = modalButton("OK"),
        size = "m"
      ))
      FALSE
    })
    loaded_ok <- FALSE
    if (ok) {
      loaded_ok <- load_seurat_object(path = demo_dest,
                                      data = data,
                                      verbose = getOption('SeuratExplorerVerbose'))
    }
    if (used_cache && isTRUE(loaded_ok)) {
      removeModal()
    }
  })

  # after data loaded,set loaded to TRUE
  observe({
    req(data$obj)
    data$loaded = !is.null(data$obj)
  })

  # Compact dataset status shown in the dashboard header.
  # Only reads information from the object; it never modifies it.
  output$header_status <- renderUI({
    obj <- data$obj
    if (is.null(obj)) {
      return(explorer_header_status_ui())
    }
    proj <- tryCatch(obj@project.name, error = function(e) NULL)
    if (is.null(proj) || !nzchar(proj)) proj <- "Seurat object"
    assay_name <- tryCatch(SeuratObject::DefaultAssay(obj), error = function(e) "-")
    explorer_header_status_ui(
      label = proj,
      cells = ncol(obj),
      features = nrow(obj),
      assay = assay_name,
      modified = data$version
    )
  })

  # Conditional panel control based on loaded obj, after loaded, show other UIs
  output$file_loaded = reactive({
    return(data$loaded)
  })

  outputOptions(output, 'file_loaded', suspendWhenHidden=FALSE)

  # Seurat Explorer functions
  explorer_server(input = input,
                  output = output,
                  session = session,
                  data = data,
                  verbose = getOption('SeuratExplorerVerbose'))

  # Data Overview Output
  output$dataOverview <- renderUI({
    req(data$obj)

    obj <- data$obj

    # Calculate stats
    total_cells <- ncol(obj)
    total_genes <- nrow(obj)
    n_clusters <- length(unique(Seurat::Idents(obj)))
    n_assays <- length(Seurat::Assays(obj))

    # Simple display with HTML
    HTML(paste0(
      '<div style="padding: 20px; background: #f8f9fa; border-radius: 8px; margin: 20px 0;">',
      '<h4 style="color: #495057; margin-bottom: 15px;"><i class="fa fa-chart-bar" style="margin-right: 5px;"></i> Data Overview</h4>',
      '<div style="display: flex; gap: 30px; flex-wrap: wrap;">',
      '<div><strong style="color: #1D4ED8;">Total Cells:</strong> ', format(total_cells, big.mark = ","), '</div>',
      '<div><strong style="color: #047857;">Total Genes:</strong> ', format(total_genes, big.mark = ","), '</div>',
      '<div><strong style="color: #B45309;">Clusters:</strong> ', n_clusters, '</div>',
      '<div><strong style="color: #06b6d4;">Assays:</strong> ', n_assays, '</div>',
      '</div></div>'
    ))
  })

}
