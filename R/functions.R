prepare_seurat_object <- function(obj, verbose = FALSE){
  requireNamespace("Seurat")
  # trans the none-factor columns in meta.data to factor
  # if the unique counts less than 1/20 of total cells, and not more than 50, in chr or num type columns, will be forced to factor type.
  # possible problem: unique_max_percent = 0.05 may not suitable for a data has 100 cells but more than 5 clusters.
  obj@meta.data <- modify_columns_types(df = obj@meta.data, types_to_check = c("numeric", "character"), unique_max_counts = 200, unique_max_percent = 0.1, verbose = verbose)
  # remove zero count levels
  obj@meta.data[] <- lapply(obj@meta.data, function(x) {
    if (is.factor(x)) droplevels(x) else x
  })
  # for split object, join layers
  if (sum(grepl("^counts",Layers(object = obj))) > 1 | sum(grepl("^data",Layers(object = obj))) > 1) {
    obj <- SeuratObject::JoinLayers(object = obj)
  }
  if (verbose) {message("SeuratExplorer: prepare_seurat_object runs successfully!")}
  return(obj)
}

#' Helper function to join layers for Assay5 objects
#' @param SeuratObj A Seurat object
#' @param assay Assay name
#' @return Seurat object with joined layers
join_layers_if_needed <- function(SeuratObj, assay = 'RNA') {
  assay_obj <- SeuratObj[[assay]]
  if (inherits(assay_obj, "Assay5")) {
    layers <- tryCatch(SeuratObject::Layers(assay_obj), error = function(e) character(0))
    # JoinLayers() copies the whole object, so only pay for it when a split
    # actually left several layers of the same kind (counts.1, counts.2, ...).
    if (any(grepl("^(counts|data|scale\\.data)\\.", layers))) {
      SeuratObj <- JoinLayers(SeuratObj)
    }
  }
  return(SeuratObj)
}

#' Helper function to extract counts matrix with proper handling
#' @param SeuratObj A Seurat object
#' @param assay Assay name
#' @return A counts matrix
get_counts_matrix <- function(SeuratObj, assay = 'RNA') {
  SeuratObj <- join_layers_if_needed(SeuratObj, assay)
  if (inherits(SeuratObj[[assay]], "Assay5")) {
    # counts <- as.matrix(SeuratObj[[assay]]@layers$counts)
    counts <- SeuratObj[[assay]]@layers$counts
  } else {
    # counts <- as.matrix(SeuratObj[[assay]]$counts)
    counts <- SeuratObj[[assay]]$counts
  }
  rownames(counts) <- rownames(SeuratObj[[assay]])
  colnames(counts) <- colnames(SeuratObj)
  return(counts)
}

#' Helper function to extract data matrix with proper handling
#' @param SeuratObj A Seurat object
#' @param assay Assay name
#' @return A data matrix
get_data_matrix <- function(SeuratObj, assay = 'RNA') {
  SeuratObj <- join_layers_if_needed(SeuratObj, assay)
  if (inherits(SeuratObj[[assay]], "Assay5")) {
    # data <- as.matrix(SeuratObj[[assay]]@layers$data)
    data <- SeuratObj[[assay]]@layers$data
  } else {
    # data <- as.matrix(SeuratObj[[assay]]$data)
    data <- SeuratObj[[assay]]$data
  }
  rownames(data) <- rownames(SeuratObj[[assay]])
  colnames(data) <- colnames(SeuratObj)
  return(data)
}


# Sparse-safe row summaries: base apply() densifies the whole matrix first.
row_sums_safe <- function(x) {
  out <- if (inherits(x, "Matrix")) Matrix::rowSums(x) else base::rowSums(x)
  if (is.null(names(out))) names(out) <- rownames(x)   # apply() keeps names
  out
}
row_means_safe <- function(x) {
  out <- if (inherits(x, "Matrix")) Matrix::rowMeans(x) else base::rowMeans(x)
  if (is.null(names(out))) names(out) <- rownames(x)   # apply() keeps names
  out
}

# Converts eligible non-factor columns to factor type, and converts strings that may be numbers to numbers.
modify_columns_types <- function(df, types_to_check = c("numeric", "character"), unique_max_counts = 200, unique_max_percent = 0.1, verbose = FALSE){
  # first, extract all columns in types_to_check types
  candidates.types.logic <- sapply(df, class) %in% types_to_check
  # then, for factor columns, check the levels, level counts should less than (total cells) * 0.1, if not trans to character
  factor_columns_names <- colnames(df)[sapply(df, class) %in% 'factor']
  factor_columns_names_not_ok <- factor_columns_names[sapply(df[,factor_columns_names], function(x)length(levels(x))) > nrow(df) * 0.1]
  if (length(factor_columns_names_not_ok) != 0) {
    df[,factor_columns_names_not_ok] <- lapply(df[,factor_columns_names_not_ok,drop = FALSE], as.character)
  }
  # then for types_to_check types
  # unique values counts should less than (total cells)*0.05, for 100 cells has 5 clusters at most. and for 10000 cells has 50 clusters at most.
  cutoff <- min(unique_max_counts, round(nrow(df) * unique_max_percent))
  candidates.unique.logic <- sapply(df, FUN = function(x)length(unique(x))) <= cutoff
  candidates.logic <- candidates.types.logic & candidates.unique.logic & !sapply(df, is.factor)
  # before trans to factor, trans numeric character vector to numeric vector: c('1','2','1') to c(1,2,1)
  # Convert a character column to numeric only when *every* value is numeric;
  # any() would silently turn c("1", "2", "A") into c(1, 2, NA).
  char2numeric_columns.logic <- suppressWarnings(unlist(lapply(df[candidates.logic], function(x) {
    if (is.numeric(x) || length(x) == 0L) return(FALSE)
    all(!is.na(as.numeric(x)))
  })))
  char2numeric_columns <- names(char2numeric_columns.logic)[char2numeric_columns.logic]
  df[char2numeric_columns] <- lapply(df[char2numeric_columns], as.numeric)
  # finally trans all char and numeric to factor
  df[candidates.logic] <- lapply(df[candidates.logic], as.factor)
  if(verbose){message("SeuratExplorer: modify_columns_types runs successfully!")}
  return(df)
}

# get reduction options by keywords; results are ordered by keyword priority
prepare_reduction_options <- function(obj, keywords = c("umap","tsne"), verbose = FALSE){
  requireNamespace("Seurat")
  reductions <- Seurat::Reductions(obj)
  reduction.choice <- character(0)
  for (keyword in keywords) {
    matched <- reductions[grepl(keyword, reductions, ignore.case = TRUE)]
    reduction.choice <- c(reduction.choice, setdiff(matched, reduction.choice))
  }
  names(reduction.choice) <- toupper(reduction.choice)
  if(verbose){message("SeuratExplorer: prepare_reduction_options runs successfully!")}
  return(reduction.choice)
}

# get assay and slots info
prepare_assays_slots <- function(obj, verbose = FALSE, data_slot =  c('counts', 'data', 'scale.data')){
  requireNamespace("Seurat")
  # assay at least has one slot of counts, data, scale.data
  assay_slot_list <- list()
  for (i in  Seurat::Assays(obj)) {
    slot_names <- slotNames(obj[[i]])
    if ('layers' %in% slot_names) {
      slot_names <- Layers(obj[[i]])
    }
    slot_names <- data_slot[data_slot %in% slot_names]
    if (length(slot_names) != 0) {
      assay_slot_list[[i]] <- slot_names
    }
  }
  # keep the default assay in the first place
  if (!is.null(DefaultAssay(obj)) & DefaultAssay(obj) %in% names(assay_slot_list)) {
    assay_slot_list <- assay_slot_list[c(DefaultAssay(obj), names(assay_slot_list)[names(assay_slot_list) != DefaultAssay(obj)])]
  }
  if(verbose){message("SeuratExplorer: prepare_assays_slots runs successfully!")}
  return(assay_slot_list)
}

prepare_assays_options <-function(Alist, verbose = FALSE){
  assays.choice <- names(Alist)
  names(assays.choice) <- toupper(assays.choice)
  if(verbose){message("SeuratExplorer: prepare_assays_options runs successfully!")}
  return(assays.choice)
}

# get cluster resolution options from all factor type columns in meta.data
prepare_cluster_options <- function(df, verbose = FALSE){
  cluster.options <- colnames(df)[sapply(df, is.factor)]
  names(cluster.options) <- cluster.options
  if(verbose){message("SeuratExplorer: prepare_cluster_options runs successfully!")}
  return(cluster.options)
}

# get all genes or annotation from assays
#' extract the features from row names or annotation slot of assays
#'
#' @param obj a Seurat object
#' @param verbose whether output messages
#'
#' @importFrom methods slotNames is
#' @return a list with data.frames
#'
#' @examples
#' #NULL
prepare_gene_annotations <- function(obj, verbose = FALSE){
  anno_list <- list()
  for (aassay in Assays(obj)) {
    # the annotation in ATAC assay is not the real features of the assay! just annotations from genome.
    # use ClosestFeature to annotate peaks/features from ATAC assay
    if ('annotation' %in% slotNames(obj[[aassay]])) { # if exist annotation slot in assay
      # Check if Signac is available
      if (requireNamespace("Signac", quietly = TRUE)) {
        anno_df <- Signac::ClosestFeature(obj[[aassay]], regions = rownames(obj[[aassay]]))
        anno_list[[aassay]] <- anno_df
      } else {
        # If Signac is not available, fall back to using rownames
        if (verbose) message("Signac package not found. Using rownames instead for assay: ", aassay)
        anno_df <- data.frame(FeatureName = rownames(obj[[aassay]]))
        anno_list[[aassay]] <- anno_df
      }
    }else{ # if not exist annotation slot, use all rownames
      anno_df <- data.frame(FeatureName = rownames(obj[[aassay]]))
      anno_list[[aassay]] <- anno_df
    }
  }
  if(verbose){message("SeuratExplorer: prepare_gene_annotations runs successfully!")}
  return(anno_list)
}


# get split options from eligible factor columns in meta.data which has less levels than max_level
prepare_split_options <- function(df, max.level = 4, verbose = FALSE){
  cluster.options <- colnames(df)[sapply(df, is.factor)]
  leve.counts <- unname(sapply(df[cluster.options],FUN = function(x)length(levels(x))))
  split.options <- cluster.options[leve.counts <= max.level]
  names(split.options) <- split.options
  if(verbose){message("SeuratExplorer: prepare_split_options runs successfully!")}
  return(split.options)
}

# add extra columns from meta.data to qc options
prepare_qc_options <- function(df, types = c("double","integer","numeric"), verbose = FALSE){
  qc_options <- colnames(df)[sapply(df, class) %in% types]
  if(verbose){message("SeuratExplorer: prepare_qc_options runs successfully!")}
  return(qc_options)
}


# Check the input gene, return the revised gene, which can be used for FeaturePlot, Vlnplot ect.
CheckGene <- function(InputGene, GeneLibrary, verbose = FALSE){
  # A gene box is a plain text input, so before the client has sent its initial
  # value - or while the field holds NA - InputGene can still be NULL or NA.
  # Treat that as "no gene typed" instead of letting strsplit() raise the
  # "non-character argument" warning.
  if (is.null(InputGene) || length(InputGene) == 0L || all(is.na(InputGene))) {
    return(NA)
  }
  InputGene <- as.character(InputGene)
  # split by any whitespace (space, tab, newline), comma or semicolon
  InputGenes <- trimws(unlist(strsplit(InputGene, split = "[[:space:],;]+")))
  InputGenes <- InputGenes[InputGenes != ""]
  revised.genes <- sapply(InputGenes, FUN = function(x)ReviseGene(x, GeneLibrary = GeneLibrary))
  revised.genes <- unique(unname(revised.genes[!is.na(revised.genes)]))
  if(verbose){message("SeuratExplorer: CheckGene runs successfully!")}
  ifelse(length(revised.genes) == 0, yes = return(NA), no = return(revised.genes))
}

ReviseGene <- function(Agene, GeneLibrary){
  if (Agene %in% GeneLibrary) { # when input gene is absolutely right
    return(Agene)
  }else if(tolower(Agene) %in% tolower(GeneLibrary)){ # when not case sensitive
    return(GeneLibrary[tolower(GeneLibrary) %in% tolower(Agene)][1]) # gene list length can > 1
  }else{ # when not match
    return(NA)
  }
}


# Categorical palettes offered for cluster colouring. The first entries are
# the colourblind-friendly, smaller palettes; larger sets follow.
color_list_categorical <- list(
  # 8-colour colourblind-safe palette (Okabe & Ito)
  okabeIto = c("#000000", "#E69F00", "#56B4E9", "#009E73",
               "#F0E442", "#0072B2", "#D55E00", "#CC79A7"),

  # Paul Tol's bright and muted colourblind-friendly palettes
  tolBright = c("#4477AA", "#EE6677", "#228833", "#CCBB44",
                "#66CCEE", "#AA3377", "#BBBBBB"),
  tolMuted = c("#332288", "#88CCEE", "#44AA99", "#117733",
               "#999933", "#DDCC77", "#CC6677", "#882255", "#AA4499"),

  tableau10 = c("#4E79A7", "#F28E2B", "#E15759", "#76B7B2", "#59A14F",
                "#EDC948", "#B07AA1", "#FF9DA7", "#9C755F", "#BAB0AC"),

  # Revised stallion: high-contrast colours first; the pale yellow/pink/cyan
  # entries were replaced with darker, more legible alternatives.
  stallion = c("#D51F26","#272E6A","#208A42","#89288F","#F47D2B",
               "#0C727C","#7E1416","#3D3D3D","#3BBCA8","#D24B27",
               "#C06CAB","#6E4B9E","#9983BD","#F37B7D","#8A9FD1",
               "#B8843A","#6FAF3F","#56B4E9","#CC79A7","#D4A017"),

  stallion2 = c("#D51F26","#272E6A","#208A42","#89288F","#F47D2B",
                "#0C727C","#7E1416","#3D3D3D","#3BBCA8","#D24B27",
                "#C06CAB","#6E4B9E","#9983BD","#F37B7D","#8A9FD1",
                "#B8843A","#6FAF3F","#56B4E9","#CC79A7"),

                   calm = c("#7DD06F", "#844081","#688EC1", "#C17E73", "#484125",
                            "#6CD3A7", "#597873","#7B6FD0", "#CF4A31", "#D0CD47",
                            "#722A2D", "#CBC594", "#D19EC4", "#5A7E36", "#D4477D",
                            "#403552", "#76D73C", "#96CED5", "#CE54D1", "#C48736"),

                   kelly = c("#FFB300", "#803E75", "#FF6800", "#A6BDD7", "#C10020",
                             "#CEA262", "#817066", "#007D34", "#F6768E", "#00538A",
                             "#FF7A5C", "#53377A", "#FF8E00", "#B32851", "#F4C800",
                             "#7F180D", "#93AA00", "#593315", "#F13A13", "#232C16"),

                   bear = c("#faa818", "#41a30d","#fbdf72", "#367d7d", "#d33502",
                            "#6ebcbc", "#37526d","#916848", "#f5b390", "#342739",
                            "#bed678","#a6d9ee", "#0d74b6",
                            "#60824f","#725ca5", "#e0598b"),

                   #15-colors
                   ironMan = c('#371377','#7700FF','#9E0142','#FF0080', '#DC494C',
                               "#F88D51","#FAD510","#FFFF5F",'#88CFA4','#238B45',
                               "#02401B", "#0AD7D3","#046C9A", "#A2A475", 'grey35'),

                   circus = c("#D52126","#88CCEE", "#FEE52C", "#117733", "#CC61B0",
                              "#99C945", "#2F8AC4", "#332288","#E68316", "#661101",
                              "#F97B72", "#DDCC77", "#11A579", "#89288F", "#E73F74"),

                   #12-colors
                   paired = c("#A6CDE2","#1E78B4","#74C476","#34A047","#F59899","#E11E26",
                              "#FCBF6E","#F47E1F","#CAB2D6","#6A3E98","#FAF39B","#B15928"),

                   #11-colors
                   grove = c("#1a1334","#01545a","#017351","#03c383","#aad962",
                             "#fbbf45","#ef6a32","#ed0345","#a12a5e","#710162","#3B9AB2"),

                   #7-colors
                   summerNight = c("#2a7185","#a64027","#fbdf72","#60824f","#9cdff0",
                                   "#022336","#725ca5"),

                   #5-colors
                   zissou = c("#3B9AB2", "#78B7C5", "#EBCC2A", "#E1AF00", "#F21A00"),
                   darjeeling = c("#FF0000", "#00A08A", "#F2AD00", "#F98400", "#5BBCD6"),
                   rushmore = c("#E1BD6D", "#EABE94", "#0B775E", "#35274A" , "#F2300F"),
                   captain = c("grey","#A1CDE1","#12477C","#EC9274","#67001E")
)

# Continuous palettes are kept for expression/heatmap use. They are not
# offered in the cluster-colour selector because adjacent levels are hard to
# distinguish for categorical clusters.
color_list_continuous <- list(
                   #10-colors
                   horizon = c('#000075','#2E00FF', '#9408F7', '#C729D6', '#FA4AB5',
                               '#FF6A95', '#FF8B74', '#FFAC53', '#FFCD32', '#FFFF60'),

                   #9-colors
                   horizonExtra =c("#000436","#021EA9","#1632FB","#6E34FC","#C732D5",
                                   "#FD619D","#FF9965","#FFD32B","#FFFC5A"),

                   blueYellow = c("#352A86","#343DAE","#0262E0","#1389D2","#2DB7A3",
                                  "#A5BE6A","#F8BA43","#F6DA23","#F8FA0D"),

                   sambaNight = c('#1873CC','#1798E5','#00BFFF','#4AC596','#00CC00',
                                  '#A2E700','#FFFF00','#FFD200','#FFA500'),

                   solarExtra = c('#3361A5', '#248AF3', '#14B3FF', '#88CEEF', '#C1D5DC',
                                  '#EAD397', '#FDB31A', '#E42A2A', '#A31D1D'),

                   whitePurple = c('#f7fcfd','#e0ecf4','#bfd3e6','#9ebcda','#8c96c6',
                                   '#8c6bb1','#88419d','#810f7c','#4d004b'),

                   whiteBlue = c('#fff7fb','#ece7f2','#d0d1e6','#a6bddb','#74a9cf',
                                 '#3690c0','#0570b0','#045a8d','#023858'),


                   comet = c("#E6E7E8","#3A97FF","#8816A7","black"),

                   #7-colors
                   greenBlue = c('#e0f3db','#ccebc5','#a8ddb5','#4eb3d3','#2b8cbe',
                                 '#0868ac','#084081'),

                   #6-colors
                   beach = c("#87D2DB","#5BB1CB","#4F66AF","#F15F30",
                             "#F7962E","#FCEE2B"),

                   #5-colors
                   coolwarm = c("#4858A7", "#788FC8", "#D6DAE1", "#F49B7C", "#B51F29"),
                   fireworks = c("white","#2488F0","#7F3F98","#E22929","#FCB31A"),
                   greyMagma = c("grey", "#FB8861FF", "#B63679FF", "#51127CFF", "#000004FF"),
                   fireworks2 = c("black", "#2488F0","#7F3F98","#E22929","#FCB31A"),
                   purpleOrange = c("#581845", "#900C3F", "#C70039", "#FF5744", "#FFC30F")
)

# Full lookup, retained for callers that explicitly request a continuous
# palette by name. The UI selector only uses color_list_categorical.
color_list <- c(color_list_categorical, color_list_continuous)

color_choice_vector <- setNames(
  names(color_list_categorical),
  paste0(names(color_list_categorical), "-",
         vapply(color_list_categorical, length, integer(1)))
)
color_choice_vector <- c(c("Default" = "default",
                           "Auto (N-aware)" = "auto"),
                         color_choice_vector)

# Generate n distinguishable colours. Polychrome/pals are optional; base R
# hcl.colors() is the dependency-free fallback.
make_distinct_colors <- function(n, seedcolors = NULL) {
  n <- suppressWarnings(as.integer(n))
  if (length(n) != 1L || is.na(n) || n <= 0) return(character(0))

  if (requireNamespace("Polychrome", quietly = TRUE)) {
    seeds <- seedcolors
    if (is.null(seeds) || length(seeds) == 0) {
      seeds <- c("#D51F26", "#272E6A", "#208A42", "#F47D2B", "#0C727C")
    }
    pal <- tryCatch(unname(Polychrome::createPalette(n, seedcolors = seeds)),
                    error = function(e) NULL)
    if (!is.null(pal) && length(pal) >= n) return(pal[seq_len(n)])
  }

  if (requireNamespace("pals", quietly = TRUE)) {
    pal <- tryCatch(unname(pals::glasbey(n)), error = function(e) NULL)
    if (!is.null(pal) && length(pal) >= n) return(pal[seq_len(n)])
  }

  unname(grDevices::hcl.colors(n, palette = "Dark 3"))
}

#' @title getColors
#'
#' @param color.platte predefined color list
#' @param choice color name
#' @param n how many colors to return
#'
#' @return a color list
#' @export
#'
#' @examples
#' # null
getColors <- function(color.platte = color_list,
                      choice = 'default',
                      n = NULL){
  n <- suppressWarnings(as.integer(n))
  if (length(n) != 1L || is.na(n) || n <= 0) return(character(0))

  if (is.null(choice) || length(choice) != 1L ||
      identical(choice, 'default')) {
    return(scales::hue_pal()(n))
  }
  if (identical(choice, 'auto')) {
    return(make_distinct_colors(n))
  }

  pal <- unname(color.platte[[choice]])
  if (is.null(pal) || length(pal) == 0) {
    return(scales::hue_pal()(n))
  }
  if (n <= length(pal)) {
    return(unname(pal[seq_len(n)]))
  }

  # Palette exhausts before the number of groups. Keep the selected palette
  # colours for the first groups, then append distinct colours for the rest.
  # (Generating n colours from the palette instead would make the applied
  # palette invisible when n > length(pal).)
  extra_n <- n - length(pal)
  extra <- make_distinct_colors(extra_n, seedcolors = pal)
  cols <- c(pal, extra)

  # Never return duplicates or NA.
  cols_lower <- tolower(cols)
  if (anyDuplicated(cols_lower)) {
    seen <- tolower(pal)
    extra <- character(0)
    fallback <- make_distinct_colors(n + extra_n, seedcolors = pal)
    for (col in fallback) {
      key <- tolower(col)
      if (!(key %in% seen)) {
        extra <- c(extra, col)
        seen <- c(seen, key)
      }
      if (length(extra) == extra_n) break
    }
    if (length(extra) < extra_n) {
      extra <- c(extra, grDevices::hcl.colors(extra_n - length(extra),
                                              palette = "Dark 3"))
    }
    cols <- c(pal, extra)
  }
  unname(cols[seq_len(n)])
}

# Relative luminance (WCAG) of hex colours. Used to pick black or white text
# for percentage labels drawn on top of a coloured segment.
color_luminance <- function(hex) {
  if (length(hex) == 0) return(numeric(0))
  rgb <- grDevices::col2rgb(hex) / 255
  lin <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  colSums(lin * c(0.2126, 0.7152, 0.0722))
}

# Resolve one or more metadata filters to the cell names they keep.
#
# Within one filter the values are combined with `%in%` (OR), several filters
# are combined as an intersection (AND). Values are compared as characters so
# factor and character columns behave the same. A filter with an empty value
# vector keeps nothing; callers that treat "nothing selected" as "no filter"
# (the Shiny app does) drop such a filter before calling this function.
#
# @param metadata data.frame of cell metadata, one row per cell
# @param filters named list, e.g. list(celltype = c("T cell", "B cell"),
#   sample = "S1"); names are metadata columns, values are levels to keep
# @return character vector of kept cell names (the row names of `metadata`),
#   or NULL when no filter is supplied
subset_cells_by_filters <- function(metadata, filters = NULL) {
  if (is.null(metadata) || is.null(filters) || length(filters) == 0) return(NULL)
  if (is.null(names(filters))) return(NULL)
  keep <- rep(TRUE, nrow(metadata))
  for (col in names(filters)) {
    if (is.null(col) || is.na(col) || !col %in% colnames(metadata)) next
    vals <- filters[[col]]
    # An empty selection cannot match any cell.
    if (length(vals) == 0) return(character(0))
    keep <- keep & (as.character(metadata[[col]]) %in% as.character(vals))
  }
  rownames(metadata)[keep]
}

globalVariables(c("num"))

# Legend placement shared by both plot styles of cellRatioPlot(): `legend.pos`
# says where the legend sits and, consequently, how it is laid out - top and
# bottom are horizontal rows, right is a vertical column.
cellRatioLegendTheme <- function(legend.pos) {
  horizontal <- legend.pos %in% c("top", "bottom")
  th <- ggplot2::theme(
    legend.position = legend.pos,
    legend.direction = if (horizontal) "horizontal" else "vertical",
    legend.title.position = if (horizontal) "left" else "top"
  )
  if (horizontal) {
    # Default key spacing is 0, which packs the keys of a horizontal legend
    # edge to edge; give them the same breathing room as the grouped style.
    th <- th + ggplot2::theme(
      legend.key.spacing.x = grid::unit(1.8, "mm"),
      legend.spacing.x = grid::unit(3, "mm")
    )
  }
  th
}

# ---------------------------------------------------------------------------
# Grouped-bar style for cellRatioPlot()
#
# Mirrors the reference R script
# `plot_cell_percentage_R_reference_style_gcgplus_only_narrowbars_tightpair.R`:
#   * x axis  = the "X axis (sample)" column (one group of bars per category)
#   * colour  = the "Facet by" column (dodged bars, legend centred on top);
#               a single bar per category when no facet column is selected
#   * height  = the percentage of ONE level of the "Fill by" column
#               (`group.level`), i.e. exactly the number shown for that level in
#               the CellPercentage table
#   * narrow bars in tight pairs, percentage labels above the bars, light
#     horizontal grid lines, no flows and no stacking
# ---------------------------------------------------------------------------
cellRatioGroupedPlot <- function(ratio.info,
                                 sample.name,
                                 celltype.name,
                                 facet.name = NULL,
                                 group.level = NULL,
                                 group.values = NULL,
                                 percent_digits = 1,
                                 percent_size = 4,
                                 show_percent = TRUE,
                                 bar.width = NULL,
                                 bar.gap = NULL,
                                 y.max = NULL,
                                 y.step = 0.25,
                                 axis.text.size = 12.5,
                                 axis.title.size = 14.5,
                                 legend.pos = "top") {
  # Reference styling constants
  col_first <- "#EE9A98"   # WT in the reference figure
  col_second <- "#7FB3F0"  # Peg3_Het in the reference figure
  text_dark <- "#4B5563"
  text_mid <- "#6B7280"
  grid_col <- "#E5E7EB"
  axis_line <- "#9CA3AF"

  # ---- level of the fill column that is drawn ------------------------------
  fill_levels <- levels(ratio.info[[celltype.name]])
  if (is.null(fill_levels)) {
    fill_levels <- unique(as.character(ratio.info[[celltype.name]]))
  }
  fill_levels <- fill_levels[!is.na(fill_levels)]
  present <- as.character(unique(ratio.info[[celltype.name]]))
  present <- present[!is.na(present)]
  if (length(present) == 0) stop("No cells left to plot")
  if (!is.null(group.level) && length(group.level) == 1L &&
      !is.na(group.level) && as.character(group.level) %in% present) {
    fill_level <- as.character(group.level)
  } else {
    hit <- fill_levels[fill_levels %in% present]
    fill_level <- if (length(hit) > 0) as.character(hit[1]) else present[1]
  }

  # ---- x categories (all levels, empty ones keep their slot) ---------------
  x_levels <- levels(ratio.info[[sample.name]])
  if (is.null(x_levels)) {
    x_levels <- unique(as.character(ratio.info[[sample.name]]))
  }
  x_levels <- x_levels[!is.na(x_levels)]

  sub <- ratio.info[as.character(ratio.info[[celltype.name]]) == fill_level, ,
                    drop = FALSE]

  sep_key <- "\u001f"
  if (is.null(facet.name)) {
    g_levels <- "all"
    pd <- data.frame(x = x_levels, g = "all", pct = 0,
                     stringsAsFactors = FALSE)
    hit <- match(as.character(sub[[sample.name]]), x_levels)
  } else {
    g_levels <- levels(ratio.info[[facet.name]])
    if (is.null(g_levels)) {
      g_levels <- unique(as.character(ratio.info[[facet.name]]))
    }
    g_levels <- g_levels[!is.na(g_levels)]
    grid_df <- expand.grid(x = x_levels, g = g_levels,
                           stringsAsFactors = FALSE)
    pd <- data.frame(x = grid_df$x, g = grid_df$g, pct = 0,
                     stringsAsFactors = FALSE)
    key_grid <- paste(pd$x, pd$g, sep = sep_key)
    key_sub <- paste(as.character(sub[[sample.name]]),
                     as.character(sub[[facet.name]]), sep = sep_key)
    hit <- match(key_sub, key_grid)
  }
  ok <- !is.na(hit)
  if (any(ok)) {
    pd$pct[hit[ok]] <- as.numeric(sub$rel_num[ok])
  }
  pd$x <- factor(pd$x, levels = x_levels)
  pd$g <- factor(pd$g, levels = g_levels)

  # ---- geometry: bar width and gap between the bars of one group -----------
  # Defaults reproduce the reference figure: one bar takes 0.2727 of an x-axis
  # slot and the bars of a group are 0.0531 slot apart. Whatever the user
  # picks, a group never takes more than 0.92 slot: it is scaled down instead.
  ng <- length(g_levels)
  bw <- suppressWarnings(as.numeric(bar.width))
  if (length(bw) != 1L || is.na(bw) || !is.finite(bw)) bw <- 0.2727
  bw <- min(max(bw, 0.05), 0.90)
  gap <- suppressWarnings(as.numeric(bar.gap))
  if (length(gap) != 1L || is.na(gap) || !is.finite(gap)) gap <- 0.0531
  gap <- min(max(gap, 0), 0.50)
  span <- ng * bw + (ng - 1) * gap
  k <- if (span > 0.92) 0.92 / span else 1
  bar_w <- bw * k
  bar_sep <- (bw + gap) * k   # centre-to-centre distance inside one group
  # Numeric x positions: the slot centres are 1..nx and the bars of a group are
  # centred on their slot. Working on a continuous x (like the reference script
  # does) keeps the geometry exact and avoids position_dodge() altogether.
  g_idx <- if (is.null(facet.name)) rep(1L, nrow(pd)) else as.integer(pd$g)
  pd$x_num <- as.integer(pd$x) + (g_idx - (ng + 1) / 2) * bar_sep

  # ---- y axis ---------------------------------------------------------------
  # Auto: adaptive, rounded up to a multiple of `y.step` (25% by default) with
  # 8% headroom for the labels and never above 100%. `y.max` (a fraction, 0-1)
  # overrides the limit; it is raised to the next multiple of `y.step` when the
  # data needs more room, and capped at 100%, so no tick above 100% is ever
  # drawn. When the tallest bar ends close to y_upper (capped axis or a tight
  # custom limit) the panel itself extends 8% higher so the label of the
  # tallest bar still fits above the bar.
  y_max <- suppressWarnings(max(pd$pct, na.rm = TRUE))
  if (!is.finite(y_max) || y_max < 0) y_max <- 0
  y_step <- suppressWarnings(as.numeric(y.step))
  if (length(y_step) != 1L || is.na(y_step) || !is.finite(y_step) ||
      y_step <= 0 || y_step > 1) y_step <- 0.25
  y_upper <- min(1, max(y_step, ceiling(y_max * 1.08 / y_step - 1e-9) * y_step))
  y_user <- suppressWarnings(as.numeric(y.max))
  if (length(y_user) == 1L && is.finite(y_user) && y_user > 0) {
    y_user <- min(y_user, 1)
    y_upper <- min(1, max(y_step,
                          ceiling(max(y_user, y_max) / y_step - 1e-9) * y_step))
  }
  need_headroom <- isTRUE(show_percent) && (y_upper < y_max * 1.08 - 1e-9)
  y_panel_top <- y_upper + (if (need_headroom) 0.08 * y_upper else 0)
  label_nudge <- 0.02 * y_upper
  y_breaks <- seq(0, y_upper, by = y_step)
  if (y_upper - max(y_breaks) > 1e-9) y_breaks <- c(y_breaks, y_upper)

  pd_digits <- suppressWarnings(as.integer(percent_digits))
  if (length(pd_digits) != 1L || is.na(pd_digits) || pd_digits < 0) pd_digits <- 1L
  psize <- suppressWarnings(as.numeric(percent_size))
  if (length(psize) != 1L || is.na(psize) || psize <= 0) psize <- 4
  pd$label_text <- sprintf(paste0("%.", pd_digits, "f%%"), pd$pct * 100)

  # Y-axis title: the drawn level goes into the title, as in the reference
  # figure ("Gcg+ cell percentage (%)"). A purely numeric level name ("0", "1")
  # would read like a cell count ("1 cell percentage (%)"), so numeric levels
  # are wrapped as "Level 1: cell percentage (%)".
  y_title <- if (grepl("^[-+]?[0-9]+([.][0-9]+)?$", fill_level)) {
    paste0("Level ", fill_level, ": cell percentage (%)")
  } else {
    paste0(fill_level, " cell percentage (%)")
  }

  # ---- axis text sizes and legend position ---------------------------------
  ax_text <- suppressWarnings(as.numeric(axis.text.size))
  if (length(ax_text) != 1L || is.na(ax_text) || !is.finite(ax_text) ||
      ax_text <= 0) ax_text <- 12.5
  ax_text <- min(max(ax_text, 4), 40)
  ax_title <- suppressWarnings(as.numeric(axis.title.size))
  if (length(ax_title) != 1L || is.na(ax_title) || !is.finite(ax_title) ||
      ax_title <= 0) ax_title <- 14.5
  ax_title <- min(max(ax_title, 4), 40)
  legend_pos <- as.character(legend.pos)[1]
  if (is.na(legend_pos) || !legend_pos %in% c("top", "right", "bottom", "none")) {
    legend_pos <- "top"
  }
  # Top and bottom legends are horizontal rows; right is a vertical column.
  legend_row <- legend_pos %in% c("top", "bottom")

  # ---- bars, colours of the colour groups ----------------------------------
  if (is.null(facet.name)) {
    p <- ggplot2::ggplot(pd, ggplot2::aes(x = .data[["x_num"]], y = .data[["pct"]])) +
      ggplot2::geom_col(width = bar_w, fill = col_first, colour = NA)
  } else {
    # Reference colours first, then a few readable extras, then distinct colours
    reference_ext <- c(col_first, col_second, "#8FD19E", "#F2C14E",
                       "#B39DDB", "#F4A261", "#7EC8C8", "#C084FC")
    fallback <- if (ng <= length(reference_ext)) {
      reference_ext[seq_len(ng)]
    } else {
      c(reference_ext,
        getColors(color.platte = color_list, choice = "auto",
                  n = ng - length(reference_ext)))
    }
    names(fallback) <- g_levels
    cols <- group.values
    if (is.null(cols) || length(cols) == 0) {
      cols <- fallback
    } else {
      if (is.null(names(cols)) && length(cols) == ng) names(cols) <- g_levels
      cols <- cols[!is.na(cols)]
      missing_lv <- setdiff(g_levels, names(cols))
      if (length(missing_lv) > 0) cols <- c(cols, fallback[missing_lv])
      cols <- cols[g_levels]
      names(cols) <- g_levels
    }
    p <- ggplot2::ggplot(pd, ggplot2::aes(x = .data[["x_num"]], y = .data[["pct"]],
                                          fill = .data[["g"]])) +
      ggplot2::geom_col(width = bar_w, colour = NA) +
      ggplot2::scale_fill_manual(values = cols, name = facet.name)
  }

  p <- p +
    ggplot2::scale_x_continuous(
      breaks = seq_along(x_levels),
      labels = x_levels,
      limits = c(0.45, length(x_levels) + 0.55),
      expand = c(0, 0)
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, y_panel_top), expand = c(0, 0),
      breaks = y_breaks,
      labels = scales::percent_format(accuracy = 1)
    ) +
    ggplot2::labs(x = NULL, y = y_title) +
    ggplot2::theme_minimal(base_size = 12.5) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(colour = grid_col, linewidth = 0.35),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      axis.line.x = ggplot2::element_line(colour = axis_line, linewidth = 0.45),
      axis.line.y = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.title.y = ggplot2::element_text(size = ax_title, colour = text_dark,
                                           margin = ggplot2::margin(r = 10)),
      axis.text.y = ggplot2::element_text(size = ax_text, colour = text_mid),
      axis.text.x = ggplot2::element_text(size = ax_text, colour = text_mid,
                                          angle = 0, hjust = 0.5, vjust = 1,
                                          margin = ggplot2::margin(t = 8)),
      legend.position = legend_pos,
      legend.justification = "center",
      legend.direction = if (legend_row) "horizontal" else "vertical",
      legend.title.position = if (legend_row) "left" else "top",
      # Title margin: to the right of the title when it sits left of a
      # horizontal legend (top/bottom); below it when it sits above a vertical
      # legend (right), otherwise the title touches the first key row.
      legend.title = ggplot2::element_text(
        size = 12.5, colour = text_dark,
        margin = if (legend_row) ggplot2::margin(r = 8) else ggplot2::margin(b = 12)
      ),
      legend.text = ggplot2::element_text(size = 12, colour = text_dark),
      legend.key.width = grid::unit(4.8, "mm"),
      legend.key.height = grid::unit(4.8, "mm"),
      legend.key.spacing.x = grid::unit(1.8, "mm"),
      legend.key.spacing.y = grid::unit(1.8, "mm"),
      legend.spacing.x = grid::unit(3, "mm"),
      legend.spacing.y = grid::unit(3, "mm"),
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      legend.box.margin = ggplot2::margin(0, 0, 0, 0),
      legend.box.spacing = grid::unit(7, "mm"),
      plot.margin = ggplot2::margin(12, 16, 8, 10)
    )

  # Percentage labels above the bars; dropped entirely when show_percent is off.
  if (isTRUE(show_percent)) {
    p <- p + ggplot2::geom_text(
      ggplot2::aes(x = .data[["x_num"]],
                   y = .data[["pct"]] + label_nudge,
                   label = .data[["label_text"]]),
      # `size` uses the same units as the flow style (ggplot2 text size, mm),
      # so the existing "Label size" slider behaves identically in both styles.
      vjust = 0, size = psize, colour = text_dark,
      show.legend = FALSE
    )
  }
  p
}

#' @title plot cell percentage barplot
#' @description
#' support facet, codes refer to: https://github.com/junjunlab/scRNAtoolVis/blob/master/R/cellRatioPlot.R, with modification
#'
#' @param object an Seurat object
#' @param idents idents used, default all idents
#' @param sample.name x axis
#' @param sample.order order for x axis
#' @param celltype.name column fill by
#' @param celltype.order order for fill by
#' @param facet.name column name for facet
#' @param facet.order the order for facet
#' @param col.width column width, from 0-1
#' @param flow.alpha transparency for flow
#' @param flow.curve curve for flow
#' @param color.choice color choice for fill
#' @param fill.values optional named vector of fill colours; takes precedence
#'   over \code{color.choice}
#' @param show_percent draw percentage labels: inside the stacked segments for
#'   the flow style, above the bars for the grouped style (there it defaults to
#'   \code{TRUE} when the argument is not supplied)
#' @param percent_cutoff segments smaller than this percentage (0-100) are not
#'   labelled
#' @param percent_size text size of the percentage labels
#' @param percent_digits number of decimals in the percentage labels
#' @param percent_text_color label colour: "auto" picks black or white from the
#'   fill colour, "black"/"white" forces that colour
#' @param list_rare list segments below \code{percent_cutoff} in the plot
#'   caption instead of on the bars
#' @param show_sample_size append the number of cells to the x-axis tick labels,
#'   e.g. "WT (n = 1,234)"; ignored when \code{facet.name} is set because the
#'   panels have different cell counts
#' @param cells optional character vector of cell names to keep before the
#'   percentages are calculated, e.g. a cluster-based subset; \code{NULL}
#'   keeps every cell
#' @param cell.filters optional named list of metadata filters, e.g.
#'   \code{list(celltype = c("T cell", "B cell"), sample = "S1")}; values are
#'   combined with \code{\%in\%} within one filter and the filters are
#'   combined as an intersection. Applied before \code{cells}; \code{NULL}
#'   disables it, so existing calls are unaffected
#' @param style plotting style. \code{"flow"} (default) draws the stacked
#'   percentage bars with alluvial flows; \code{"grouped"} draws dodged bars
#'   (narrow bars in tight groups with the percentages printed above them) where
#'   \code{facet.name} is used as the colour group instead of as a panel facet
#' @param group.level for \code{style = "grouped"}: the level of the
#'   \code{celltype.name} (Fill by) column whose percentage is drawn; default
#'   the first level present in the data
#' @param group.values optional named vector of colours for the levels of
#'   \code{facet.name} when \code{style = "grouped"}; defaults to the reference
#'   palette (light red / light blue first)
#' @param bar.width for \code{style = "grouped"}: width of one bar as a fraction
#'   of an x-axis slot (default 0.2727, the reference figure). A group of bars
#'   is scaled down automatically when it would take more than 0.92 slot
#' @param bar.gap for \code{style = "grouped"}: distance between the bars of one
#'   group, in the same units as \code{bar.width} (default 0.0531)
#' @param y.max for \code{style = "grouped"}: upper limit of the y axis as a
#'   fraction (0-1), e.g. 0.6 for 60%; \code{NULL} (default) picks the limit
#'   from the data. Never above 1, and raised to the next multiple of
#'   \code{y.step} when the data needs more room
#' @param y.step for \code{style = "grouped"}: distance between two y-axis
#'   ticks, as a fraction (default 0.25, i.e. 25%)
#' @param axis.text.size font size of the axis tick labels, used by both styles.
#'   \code{NULL} (default) resolves per style: 13.2 for the flow style (the
#'   \code{rel(1.2)} size of its 11pt theme) and 12.5 for the grouped style
#' @param axis.title.size font size of the axis titles, used by both styles.
#'   \code{NULL} (default) resolves per style: 16.5 for the flow style
#'   (\code{rel(1.5)} of 11pt) and 14.5 for the grouped style
#' @param legend.pos legend position, one of \code{"top"}, \code{"right"},
#'   \code{"bottom"} or \code{"none"}, used by both styles (top and bottom are
#'   laid out horizontally, right vertically). \code{NULL} (default) resolves
#'   per style: \code{"right"} for the flow style, \code{"top"} for the grouped
#'   style
#' @import dplyr
#' @importFrom dplyr %>%
#' @importFrom rlang .data
#' @return a ggplot2 object
#' @export
#'
#' @examples
#' #NULL
cellRatioPlot <- function(object = NULL,
                          idents = NULL,
                          sample.name = NULL,
                          sample.order = NULL,
                          celltype.name = NULL,
                          celltype.order = NULL,
                          facet.name = NULL,
                          facet.order = NULL,
                          col.width = 0.7,
                          flow.alpha = 0.25,
                          flow.curve = 0,
                          color.choice = NULL,
                          fill.values = NULL,
                          show_percent = FALSE,
                          percent_cutoff = 2.5,
                          percent_size = 4,
                          percent_digits = 1,
                          percent_text_color = "auto",
                          list_rare = FALSE,
                          show_sample_size = FALSE,
                          cells = NULL,
                          cell.filters = NULL,
                          style = c("flow", "grouped"),
                          group.level = NULL,
                          group.values = NULL,
                          bar.width = NULL,
                          bar.gap = NULL,
                          y.max = NULL,
                          y.step = 0.25,
                          axis.text.size = NULL,
                          axis.title.size = NULL,
                          legend.pos = NULL) {
  requireNamespace("dplyr")
  # Input validation
  if (is.null(object)) stop("object cannot be NULL")
  if (is.null(idents)) stop("idents cannot be NULL")
  if (is.null(sample.name)) stop("sample.name cannot be NULL")
  if (is.null(celltype.name)) stop("celltype.name cannot be NULL")
  if (!sample.name %in% colnames(object@meta.data)) {
    stop(paste("sample.name", sample.name, "not found in meta.data"))
  }
  if (!celltype.name %in% colnames(object@meta.data)) {
    stop(paste("celltype.name", celltype.name, "not found in meta.data"))
  }

  # get meta info
  meta <- object@meta.data

  # Optional cell subsetting, applied before any counting. `cells` is an
  # explicit vector of cell names; `cell.filters` is a named list such as
  # list(celltype = c("T cell", "B cell"), sample = "S1"). Either one alone,
  # both together (intersected), or neither (the default) is supported, so
  # existing calls are unaffected.
  if (!is.null(cell.filters)) {
    keep_cells <- subset_cells_by_filters(meta, cell.filters)
    if (!is.null(cells)) keep_cells <- intersect(keep_cells, as.character(cells))
    cells <- keep_cells
  }
  if (!is.null(cells)) {
    cells <- as.character(cells)
    meta <- meta[rownames(meta) %in% cells, , drop = FALSE]
  }

  # subset
  meta <- meta[meta[,celltype.name] %in% idents,]

  # Check if we have data left after subsetting
  if (nrow(meta) == 0) {
    stop("No cells match the provided idents")
  }

  # fill order | y order
  if(!is.null(celltype.order)){
    meta[,celltype.name] <- factor(meta[,celltype.name], levels = celltype.order)
  }

  # x order
  if(!is.null(sample.order)){
    meta[,sample.name] <- factor(meta[,sample.name], levels = sample.order)
  }

   # facet order
  if(!is.null(facet.order)){
    meta[,facet.name] <- factor(meta[,facet.name], levels = facet.order)
  }

  # calculate percent ratio
  if (is.null(facet.name)) {
    ratio.info <- meta %>%
      dplyr::group_by(.data[[sample.name]], .data[[celltype.name]]) %>%
      dplyr::summarise(num = dplyr::n()) %>%
      dplyr::mutate(rel_num = num / sum(num))
  }else{
    ratio.info <- meta %>%
      dplyr::group_by(.data[[sample.name]], .data[[facet.name]],.data[[celltype.name]]) %>%
      dplyr::summarise(num = dplyr::n()) %>%
      dplyr::mutate(rel_num = num / sum(num))
  }

  # Shared presentation options of both styles: axis text size, axis title size
  # and legend position. Their defaults differ per style (the flow style keeps
  # the rel(1.2) / rel(1.5) sizes of its 11pt theme, i.e. 13.2 / 16.5 pt, and a
  # right-hand legend; the grouped style uses the reference figure values), so
  # NULL is resolved here according to the chosen style.
  style <- match.arg(style)
  resolve_size <- function(x, default) {
    x <- suppressWarnings(as.numeric(x))
    if (length(x) != 1L || is.na(x) || !is.finite(x) || x <= 0) return(default)
    min(max(x, 4), 40)
  }
  ax_text <- resolve_size(axis.text.size, if (style == "grouped") 12.5 else 13.2)
  ax_title <- resolve_size(axis.title.size, if (style == "grouped") 14.5 else 16.5)
  legend_pos <- as.character(legend.pos)[1]
  if (is.na(legend_pos) || !legend_pos %in% c("top", "right", "bottom", "none")) {
    legend_pos <- if (style == "grouped") "top" else "right"
  }

  # Grouped-bar style: the facet column becomes the colour group and one level
  # of the fill column is drawn (the same percentage as in the exported table).
  if (identical(style, "grouped")) {
    # The grouped look prints the percentages above the bars, so the label
    # switch defaults to TRUE there; an explicit show_percent always wins.
    if (missing(show_percent)) show_percent <- TRUE
    return(cellRatioGroupedPlot(ratio.info = ratio.info,
                                sample.name = sample.name,
                                celltype.name = celltype.name,
                                facet.name = facet.name,
                                group.level = group.level,
                                group.values = group.values,
                                percent_digits = percent_digits,
                                percent_size = percent_size,
                                show_percent = show_percent,
                                bar.width = bar.width,
                                bar.gap = bar.gap,
                                y.max = y.max,
                                y.step = y.step,
                                axis.text.size = ax_text,
                                axis.title.size = ax_title,
                                legend.pos = legend_pos))
  }

  # color
  # fill.col <- getColors(color.platte = color_list, choice = color.choice, n = length(unique(meta[, celltype.name])))
  # `fill.values` (named by cell type) takes precedence over the palette choice.
  fill.col <- if (!is.null(fill.values)) {
    fill.values
  } else {
    # The colour count must match the number of fill levels that actually appear,
    # not length(idents) (which may list groups absent from the filtered data).
    getColors(color.platte = color_list, choice = color.choice,
              n = length(unique(as.character(meta[, celltype.name]))))
  }


  # plot
  p <- ggplot2::ggplot(ratio.info, ggplot2::aes(x = .data[[sample.name]], y = .data[["rel_num"]])) +
    ggplot2::geom_col( ggplot2::aes(fill = .data[[celltype.name]]), width = col.width )
  # geom_flow() needs at least two x positions in every panel; otherwise
  # ggalluvial fails ("arguments imply differing number of rows: 0, 1") and
  # only a warning is shown while the flows are silently dropped, so skip the
  # flow layer in that case (the stacked columns are still drawn).
  flow_axes <- if (is.null(facet.name)) {
    list(as.character(ratio.info[[sample.name]]))
  } else {
    split(as.character(ratio.info[[sample.name]]),
          as.character(ratio.info[[facet.name]]))
  }
  can_flow <- all(vapply(flow_axes, function(v) length(unique(v)) >= 2L, logical(1)))
  if (isTRUE(can_flow)) {
    p <- p + ggalluvial::geom_flow( ggplot2::aes(stratum = .data[[celltype.name]], alluvium = .data[[celltype.name]], fill = .data[[celltype.name]]),
      width = col.width,
      alpha = flow.alpha,
      knot.pos = flow.curve)
  }
  p <- p +
    ggplot2::theme_bw() +
    ggplot2::coord_cartesian(expand = 0) +
    ggplot2::scale_y_continuous(labels = scales::label_percent()) +
    ggplot2::scale_fill_manual(values = fill.col,name = "Cell Type") +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.text = ggplot2::element_text(size = ax_text, color = "black"),
                   axis.title = ggplot2::element_text(size = ax_title, color = "black"),
                   legend.text = ggplot2::element_text(size = ggplot2::rel(1.2), color = "black"),
                   legend.title = ggplot2::element_text(size = ggplot2::rel(1.5), color = "black")) +
    cellRatioLegendTheme(legend_pos) +
    ggplot2::xlab("") +
    ggplot2::ylab("Cell percent ratio")
  if (!is.null(facet.name)) {
    p <- p +
      ggplot2::facet_grid(stats::as.formula(paste0(facet.name, "~ ."))) +
      ggplot2::theme(panel.spacing = grid::unit(0.8, "cm", data = NULL))
  }

  # Cell counts on the x-axis tick labels. Facets are skipped because the x
  # labels are shared by panels whose cell counts differ.
  if (isTRUE(show_sample_size) && is.null(facet.name) &&
      (is.factor(meta[[sample.name]]) || is.character(meta[[sample.name]]))) {
    n_by_sample <- table(meta[[sample.name]])
    n_fmt <- format(as.integer(n_by_sample), big.mark = ",", scientific = FALSE,
                    trim = TRUE)
    names(n_fmt) <- names(n_by_sample)
    p <- p + ggplot2::scale_x_discrete(labels = function(x) {
      n <- n_fmt[as.character(x)]
      ifelse(is.na(n), as.character(x), paste0(as.character(x), " (n = ", n, ")"))
    })
  }

  # Percentage labels inside the bars. Labels are drawn from the full data with
  # position_stack(), so each label sits at the centre of its segment exactly
  # like the bar; segments below `percent_cutoff` get an empty label instead of
  # being dropped (dropping them would shift the remaining labels).
  if (isTRUE(show_percent)) {
    pd <- suppressWarnings(as.integer(percent_digits))
    if (length(pd) != 1L || is.na(pd) || pd < 0) pd <- 1L
    if (length(percent_cutoff) != 1L || is.na(percent_cutoff)) percent_cutoff <- 2.5
    if (length(percent_size) != 1L || is.na(percent_size)) percent_size <- 4

    lab <- ratio.info
    lab$label_text <- ifelse(
      lab$rel_num * 100 >= percent_cutoff,
      sprintf(paste0("%.", pd, "f%%"), lab$rel_num * 100),
      ""
    )

    # Resolve each cell type's fill colour to choose black or white text, or
    # use the colour forced by the user.
    tcol <- percent_text_color[1]
    if (is.na(tcol) || !tcol %in% c("auto", "black", "white")) tcol <- "auto"
    if (identical(tcol, "auto")) {
      fill_lookup <- fill.col
      if (is.null(names(fill_lookup))) {
        lv_fill <- levels(meta[[celltype.name]])
        if (is.null(lv_fill)) lv_fill <- unique(as.character(meta[[celltype.name]]))
        if (length(lv_fill) == length(fill_lookup)) names(fill_lookup) <- lv_fill
      }
      ct_col <- fill_lookup[as.character(lab[[celltype.name]])]
      ct_col[is.na(ct_col)] <- "#000000"
      lab$label_col <- ifelse(color_luminance(ct_col) < 0.35, "white", "black")
    } else {
      lab$label_col <- tcol
    }

    p <- p + ggplot2::geom_text(
      data = lab,
      mapping = ggplot2::aes(x = .data[[sample.name]], y = .data[["rel_num"]],
                             label = .data[["label_text"]],
                             colour = .data[["label_col"]],
                             group = .data[[celltype.name]]),
      position = ggplot2::position_stack(vjust = 0.5),
      size = percent_size, fontface = "bold", show.legend = FALSE,
      inherit.aes = FALSE
    ) +
      ggplot2::scale_colour_identity()

    # List the segments that are too small to be labelled on the bars.
    if (isTRUE(list_rare)) {
      rare <- lab[lab$rel_num * 100 < percent_cutoff, , drop = FALSE]
      if (nrow(rare) > 0) {
        rare$one_label <- sprintf("%s %.2f%%", as.character(rare[[celltype.name]]),
                                  rare$rel_num * 100)
        grp_vars <- c(sample.name, if (!is.null(facet.name)) facet.name)
        grp_key <- do.call(paste, c(lapply(grp_vars, function(v) as.character(rare[[v]])),
                                    sep = " / "))
        rare_lines <- vapply(unique(grp_key), function(k) {
          d <- rare[grp_key == k, , drop = FALSE]
          head_label <- vapply(grp_vars, function(v) as.character(d[[v]][1]),
                               character(1))
          paste0(paste(head_label, collapse = " / "),
                 " - ", paste(d$one_label, collapse = "; "))
        }, character(1))
        caption_text <- paste0(
          sprintf("Percentages are within each group. Segments below %s%% are listed here instead of on the bars:\n",
                  format(percent_cutoff)),
          paste(rare_lines, collapse = "\n")
        )
        p <- p + ggplot2::labs(caption = caption_text) +
          ggplot2::theme(
            plot.caption = ggplot2::element_text(
              hjust = 0, size = ggplot2::rel(0.8), colour = "grey30",
              lineheight = 1.15, margin = ggplot2::margin(t = 6)
            )
          )
      }
    }
  }
  return(p)
}




#' @title Find Top Genes by Cell
#' @description
#'  for each cell, find genes that has high UMI percentage, for example, if a cell has 10000 UMIs, and the UMI percentage cutoff is set to 0.01,
#'  then all genes that has more than 10000 * 0.01 = 100 UMIs is thought to be the highly expressed genes for this cell.summary those genes for each cluster,
#'  firstly get all highly expressed genes in a cluster, some genes may has less cells, then for each gene, count cells in which this genes is highly expressed,
#'  and also calculate the mean and median UMI percentage in those highly expressed cells.
#'
#'
#' @param SeuratObj Seurat object
#' @param percent.cut UMI percentage cutoff, in a cell, if a gene with UMIs ratio more than this cutoff, this gene will be assigned to highly expressed gene for this cell
#' @param group.by how to group cells
#' @param assay which assay used
#' @import dplyr Seurat SeuratObject
#'
#' @return a data frame
#' @export
#'
top_genes <- function(SeuratObj, percent.cut = 0.01, group.by, assay = 'RNA') {
  #> https://stackoverflow.com/questions/76242926/using-data-table-in-package-development-undefined-global-functions-or-variables
  # to block R RMD check note: Undefined global functions or variables:
  Gene <- NULL
  Expr <- NULL
  DefaultAssay(SeuratObj) <- assay

  # Use helper function to get counts matrix
  counts.expr <- get_counts_matrix(SeuratObj, assay)

  if (!is.null(group.by)) {
    # calculate by cell type
    all.cell.types <- unique(SeuratObj@meta.data[,group.by])
    all.cell.types <- all.cell.types[!is.na(all.cell.types)]
    results.statics <- list()
    for (celltype in all.cell.types) {
      cells.sub <- colnames(SeuratObj)[as.character(SeuratObj@meta.data[,group.by]) == as.character(celltype) & !is.na(SeuratObj@meta.data[,group.by])]
      if (length(cells.sub) < 3) {
        next
      }
      results.statics[[celltype]] <- top_genes_core(expr_mat = counts.expr[,cells.sub], cutoff = percent.cut, celltype = celltype)
    }
    results.statics <- Reduce(rbind, results.statics)
  }else{
    results.statics <- top_genes_core(expr_mat = counts.expr, cutoff = percent.cut, celltype = 'AllSelectedCells')
  }
  rownames(results.statics) <- NULL
  return(results.statics)
}

top_genes_core <- function(expr_mat, cutoff = 0.01, celltype){
  top_genes_aggregate(
    gene_list = top_genes_cell_block(expr_mat, cutoff, seq_len(ncol(expr_mat))),
    expr_mat = expr_mat,
    celltype = celltype
  )
}

# Per-cell extraction used by top_genes_core(). `cols` selects a block of cells
# so the loop can be spread over several event-loop ticks (cancellable runs).
top_genes_cell_block <- function(expr_mat, cutoff, cols){
  cell_totals <- colSums(expr_mat[, cols, drop = FALSE])
  gene_list <- vector("list", length(cols))
  for (k in seq_along(cols)) {
    if (cell_totals[k] > 0) {
      rates <- expr_mat[, cols[k]] / cell_totals[k]
      top_genes_idx <- which(rates > cutoff)
      if (length(top_genes_idx) > 0) {
        gene_list[[k]] <- data.frame(
          'Gene' = rownames(expr_mat)[top_genes_idx],
          'Expr' = rates[top_genes_idx],
          stringsAsFactors = FALSE
        )
      }
    }
  }
  gene_list[!vapply(gene_list, is.null, logical(1))]
}

# Aggregate the per-cell gene list of one group into the summary table.
top_genes_aggregate <- function(gene_list, expr_mat, celltype){
  # to block R RMD check note: Undefined global functions or variables:
  Expr <- NULL
  Gene <- NULL

  gene_list <- gene_list[!vapply(gene_list, is.null, logical(1))]

  if (length(gene_list) == 0) {
    # Return empty data frame with correct structure. All columns must be
    # zero-length: mixing scalars with character(0) throws
    # "arguments imply differing number of rows".
    return(data.frame(
      celltype = character(0),
      total.cells = integer(0),
      Gene = character(0),
      total.pos.cells = integer(0),
      total.UMI.pct = numeric(0),
      cut.Cells = integer(0),
      cut.pct.mean = numeric(0),
      cut.pct.median = numeric(0)
    ))
  }

  res_cell_level <- do.call(rbind, gene_list)
  genes.statics <- dplyr::group_by(res_cell_level, Gene) %>%
    dplyr::summarise(cut.pct.mean = round(mean(Expr),digits = 4),
                     cut.pct.median = round(stats::median(Expr),digits = 4),
                     cut.Cells = length(Expr))
  genes.statics$total.pos.cells <- row_sums_safe(expr_mat[genes.statics$Gene,,drop = FALSE] > 0)
  genes.statics$total.UMI.pct <- round(row_sums_safe(expr_mat[genes.statics$Gene,,drop = FALSE])/sum(expr_mat),digits = 4)
  genes.statics$total.cells <- ncol(expr_mat)
  genes.statics$celltype <- celltype
  genes.statics <- genes.statics[,c("celltype", "total.cells", "Gene", "total.pos.cells", "total.UMI.pct", "cut.Cells", "cut.pct.mean", "cut.pct.median")]
  genes.statics <- genes.statics[order(genes.statics$total.UMI.pct, decreasing = TRUE),]
  return(genes.statics)
}


top_accumulated_genes <- function(SeuratObj, top_n = 100, group.by, assay = 'RNA'){
  requireNamespace("dplyr")
  requireNamespace("Seurat")

  # Use helper function to get counts matrix
  counts.expr <- get_counts_matrix(SeuratObj, assay)

  if (!is.null(group.by)) {
    all.cell.types <- unique(SeuratObj@meta.data[,group.by])
    all.cell.types <- all.cell.types[!is.na(all.cell.types)] # in case of some celltype has NA value
    results.statics <- list()
    for (celltype in all.cell.types) {
      cells.sub <- Cells(SeuratObj)[(as.character(SeuratObj@meta.data[, group.by]) == as.character(celltype)) & !is.na(SeuratObj@meta.data[, group.by])] # some celltype has NA value
      if (length(cells.sub) < 3) {
        next
      }
      results.statics[[celltype]] <- top_accumulated_genes_core(expr_mat = counts.expr[,cells.sub,drop = FALSE], top_n = top_n, celltype = celltype)
    }
    results.statics <- Reduce(rbind, results.statics)
  }else{
    results.statics <- top_accumulated_genes_core(expr_mat = counts.expr, top_n = top_n, celltype = 'AllSelectedCells')
  }
  rownames(results.statics) <- NULL
  return(results.statics)
}

top_accumulated_genes_core <- function(expr_mat, top_n, celltype){
  expr_sum <- sort(row_sums_safe(expr_mat),decreasing = TRUE)
  if (length(expr_sum) > top_n) {
    expr_sum <- expr_sum[1:top_n]
  }
  res <- data.frame(Gene = names(expr_sum), MeanUMICounts = round(unname(expr_sum)/ncol(expr_mat),digits = 4), PCT = round(unname(expr_sum)/sum(expr_mat),digits = 4))
  res$total.pos.cells <- unname(row_sums_safe(expr_mat[res$Gene,,drop = FALSE] > 0))
  res$total.cells <- ncol(expr_mat)
  res$celltype <- celltype
  res <- res[,c("celltype", "total.cells", "Gene", "total.pos.cells", "MeanUMICounts", "PCT")]
  res <- res[order(res$MeanUMICounts, decreasing = TRUE),]
  return(res)
}

summary_features <- function(SeuratObj, features, group.by, assay = 'RNA'){
  requireNamespace("dplyr")
  requireNamespace("Seurat")

  # Use helper function to get data matrix
  normalized.expr <- get_data_matrix(SeuratObj, assay)

  if (!is.null(group.by)) {
    all.cell.types <- unique(SeuratObj@meta.data[,group.by])
    all.cell.types <- all.cell.types[!is.na(all.cell.types)]
    res <- list()
    for (celltype in all.cell.types) {
      cells.sub <- colnames(SeuratObj)[as.character(SeuratObj@meta.data[,group.by]) == as.character(celltype) & !is.na(SeuratObj@meta.data[,group.by])]
      if (length(cells.sub) < 3) {
        next
      }
      res[[celltype]] <- summary_features_core(expr_mat=normalized.expr[,cells.sub], features=features, group = celltype)
    }
    res <- Reduce(rbind, res)
    rownames(res) <- NULL
  }else{
    res <- summary_features_core(expr_mat=normalized.expr, features=features, group = 'AllSelectedCells')
  }
  return(res)
}


summary_features_core <- function(expr_mat, features, group = 'merged'){
  features <- features[features %in% rownames(expr_mat)]
  if (length(features) == 0L) {
    return(data.frame(CellType = character(0), TotalCells = integer(0), Gene = character(0),
                      PCT = numeric(0), Expr.mean = numeric(0), Expr.median = numeric(0)))
  }
  mean.expr <- row_means_safe(expr_mat[features,,drop = FALSE])
  # median has no sparse shortcut; the subset here is features x cells (small).
  median.expr <- apply(expr_mat[features,,drop = FALSE], 1, stats::median)
  pct <- row_means_safe(expr_mat[features,,drop = FALSE] > 0)
  single.res <- data.frame(Gene = features, Expr.mean = round(mean.expr,digits = 4), Expr.median = round(median.expr, digits = 4), PCT = round(pct,digits = 4))
  single.res$CellType <- group
  single.res$TotalCells <- ncol(expr_mat)
  single.res <- single.res[,c("CellType", "TotalCells","Gene", "PCT", "Expr.mean", "Expr.median")]
  rownames(single.res) <- NULL
  return(single.res)
}



calculate_top_correlations <- function(SeuratObj, method, top = 1000, assay = 'RNA'){
  # Use helper function to get data matrix
  normalized.expr <- get_data_matrix(SeuratObj, assay)

  # Filter genes with low expression (mean expression > 0.1 across all cells)
  # This is an important filter to reduce computation time
  gene_means <- rowMeans(normalized.expr)
  normalized.expr <- normalized.expr[gene_means > 0.1, , drop = FALSE]
  cor.res = stats::cor(t(as.matrix(normalized.expr)), method = method)
  cor.res[lower.tri(cor.res, diag = TRUE)] <- 0
  cor.res <- reshape2::melt(cor.res)
  colnames(cor.res) <- c("GeneA","GeneB","correlation")
  cor.res <- cor.res[order(abs(cor.res$correlation),decreasing = TRUE),]
  cor.res <- cor.res[cor.res$correlation != 0,,drop = FALSE]
  cor.res$correlation <- round(cor.res$correlation, digits = 4)
  if (nrow(cor.res) > top) {
    cor.res <- cor.res[1:top, ]
  }
  rownames(cor.res) <- NULL
  return(cor.res)
}

calculate_most_correlated <- function(SeuratObj, feature, method, assay = 'RNA'){
  # Use helper function to get data matrix
  normalized.expr <- get_data_matrix(SeuratObj, assay)

  if (!feature %in% rownames(normalized.expr))
    stop(sprintf("feature '%s' is not present in assay '%s'", feature, assay), call. = FALSE)
  x <- normalized.expr[feature, ,drop = FALSE]
  y <- normalized.expr[rownames(normalized.expr)[rownames(normalized.expr) != feature],,drop = FALSE]
  # filter cells: remove genes with low expression, accumulated expression should more than 1/10 cell numbers.
  y <- y[row_sums_safe(y) > 0.1 * ncol(SeuratObj),,drop = FALSE]
  cor.res = stats::cor(x = t(as.matrix(x)), y =  t(as.matrix(y)), method = method)
  cor.res <- reshape2::melt(cor.res)
  colnames(cor.res) <- c("GeneA","GeneB","correlation")
  cor.res <- cor.res[order(abs(cor.res$correlation),decreasing = TRUE),]
  cor.res$correlation <- round(cor.res$correlation, digits = 4)
  rownames(cor.res) <- NULL
  return(cor.res)
}

calculate_correlation <- function(SeuratObj, features, method, assay = 'RNA'){
  # Use helper function to get data matrix
  normalized.expr <- get_data_matrix(SeuratObj, assay)

  normalized.expr <- normalized.expr[rownames(normalized.expr) %in% features,,drop = FALSE]
  if (nrow(normalized.expr) < 2L)
    stop("need at least two of the requested genes in this assay", call. = FALSE)
  # filter cells: remove genes with low expression, accumulated expression should more than 1/10 cell numbers.
  normalized.expr <- normalized.expr[row_sums_safe(normalized.expr) > 0.1 * ncol(SeuratObj),,drop = FALSE]
  cor.res = stats::cor(t(as.matrix(normalized.expr)), method = method)
  cor.res[lower.tri(cor.res, diag = TRUE)] <- 0
  cor.res <- reshape2::melt(cor.res)
  colnames(cor.res) <- c("GeneA","GeneB","correlation")
  cor.res <- cor.res[order(abs(cor.res$correlation),decreasing = TRUE),]
  cor.res <- cor.res[cor.res$correlation != 0, ,drop = FALSE]
  cor.res$correlation <- round(cor.res$correlation, digits = 4)
  rownames(cor.res) <- NULL
  return(cor.res)
}


# --- Feature correlation: blocked (cancelable) top-correlation search --------
# The full gene x gene correlation is O(genes^2 x cells) and can run for a very
# long time. The upper triangle is computed in blocks of genes so the Shiny
# event loop can run between blocks, which makes the run cancelable.
# Each block keeps only its own top `keep` pairs; the global top-N is always a
# subset of that union, so the final table matches the unblocked computation.
# Pearson correlation between two gene blocks without ever materialising a
# dense cells x genes matrix:
#   cor_ij = (t(x)y - n*mx*my) / sqrt((sum x^2 - n*mx^2)(sum y^2 - n*my^2))
# Only the k x m result block is dense, which is the size the caller keeps.
pearson_block_cor <- function(x, y) {
  n <- nrow(x)
  sparse <- inherits(x, "Matrix") || inherits(y, "Matrix")
  cs  <- function(m) if (sparse) Matrix::colSums(m) else base::colSums(m)
  cs2 <- function(m) if (sparse) Matrix::colSums(m * m) else base::colSums(m^2)
  sxy <- if (sparse) as.matrix(Matrix::crossprod(x, y)) else crossprod(x, y)
  mx <- cs(x) / n; my <- cs(y) / n
  vx <- cs2(x) - n * mx^2
  vy <- cs2(y) - n * my^2
  vx[vx <= 0] <- NA_real_      # constant genes -> NA, as stats::cor() does
  vy[vy <= 0] <- NA_real_
  out <- (sxy - n * outer(mx, my)) / sqrt(outer(vx, vy))
  dimnames(out) <- list(colnames(x), colnames(y))
  out
}

calculate_top_correlations_block <- function(expr_t, from, to, method = "pearson",
                                            keep = 1000L) {
  n <- ncol(expr_t)
  if (from > n) return(NULL)
  to <- min(to, n)
  x <- expr_t[, from:to, drop = FALSE]
  y <- expr_t[, from:n, drop = FALSE]
  # Pearson goes through the sparse-safe path; rank-based methods still need a
  # dense slice (unchanged behaviour, and not the large-data path).
  cm <- if (identical(method, "pearson")) {
    pearson_block_cor(x, y)
  } else {
    stats::cor(x = as.matrix(x), y = as.matrix(y), method = method)
  }

  # keep only pairs (i < j): zero the diagonal block's lower triangle + diagonal
  k <- to - from + 1L
  block <- cm[, seq_len(k), drop = FALSE]
  block[lower.tri(block, diag = TRUE)] <- 0
  cm[, seq_len(k)] <- block

  res <- reshape2::melt(cm)
  colnames(res) <- c("GeneA", "GeneB", "correlation")
  res <- res[is.finite(res$correlation) & res$correlation != 0, , drop = FALSE]
  if (nrow(res) == 0) return(NULL)
  res <- res[order(abs(res$correlation), decreasing = TRUE), , drop = FALSE]
  if (nrow(res) > keep) res <- res[seq_len(keep), , drop = FALSE]
  rownames(res) <- NULL
  res
}

# Assemble per-block results into the final table (same as
# calculate_top_correlations()).
finalize_top_correlations <- function(parts, top = 1000) {
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (length(parts) == 0) return(data.frame())
  res <- do.call(rbind, parts)
  res <- res[res$correlation != 0, , drop = FALSE]
  res <- res[order(abs(res$correlation), decreasing = TRUE), , drop = FALSE]
  res$correlation <- round(res$correlation, digits = 4)
  if (nrow(res) > top) res <- res[seq_len(top), , drop = FALSE]
  rownames(res) <- NULL
  res
}


# refer to: https://github.com/junjunlab/scRNAtoolVis/blob/master/R/averageHeatmap.R
AverageHeatmap <- function(
    object = NULL,
    markerGene = NULL,
    group.by = "ident",
    assays = "RNA",
    slot = "data",
    htCol = c("#0099CC", "white", "#CC0033"),
    colseed = 666,
    htRange = c(-2, 0, 2),
    annoCol = FALSE,
    myanCol = NULL,
    annoColType = "light",
    annoColTypeAlpha = 0,
    clusterAnnoName = TRUE,
    showRowNames = TRUE,
    row_names_side = "left",
    markGenes = NULL,
    border = FALSE,
    cluster.fontsize = 12,
    feature.fontsize = 10,
    column_names_rot = 45,
    width = NULL,
    height = NULL,
    cluster.order = NULL,
    cluster_columns = FALSE,
    cluster_rows = FALSE,
    gene.order = NULL,
    ...) {
  requireNamespace("ComplexHeatmap")

  # Input validation
  if (is.null(object)) stop("object cannot be NULL")
  if (is.null(markerGene)) stop("markerGene cannot be NULL")

  # get cells mean gene expression
  # check Seurat version first
  mean_gene_exp <- as.matrix(
      data.frame(
        Seurat::AverageExpression(object,
                                  features = markerGene,
                                  group.by = group.by,
                                  assays = assays,
                                  layer = slot
      )
    )
  )
  # `AverageExpression()` returns one column per group that actually has cells.
  # Name them after the groups present in `group.by` (which may differ from the
  # active ident), and never error when an empty factor level was dropped.
  grp_vec <- if (identical(group.by, "ident")) Seurat::Idents(object)
             else object@meta.data[[group.by]]
  grp_levels <- if (is.factor(grp_vec)) levels(grp_vec) else sort(unique(as.character(grp_vec)))
  grp_present <- grp_levels[grp_levels %in% unique(as.character(grp_vec))]
  if (length(grp_present) == ncol(mean_gene_exp)) {
    colnames(mean_gene_exp) <- grp_present
  }

  # Z-score. A gene that is flat across the selected groups has sd = 0; scale()
  # would return NaN for the whole row and ComplexHeatmap() would then error out.
  # Such rows are centred to 0 instead.
  mean_gene_exp <- as.matrix(mean_gene_exp)
  gene_mean <- rowMeans(mean_gene_exp)
  gene_sd <- apply(mean_gene_exp, 1, stats::sd)
  gene_sd[!is.finite(gene_sd) | gene_sd == 0] <- 1
  htdf <- (mean_gene_exp - gene_mean) / gene_sd

  # cluster order
  if (!is.null(cluster.order)) {
    cluster.order <- cluster.order[cluster.order %in% colnames(htdf)]
    if (length(cluster.order) > 0L) htdf <- htdf[, cluster.order, drop = FALSE]
  }

  # gene order
  if (!is.null(gene.order)) {
    gene.order <- gene.order[gene.order %in% rownames(htdf)]
    if (length(gene.order) > 0L) htdf <- htdf[gene.order, , drop = FALSE]
  }

  # color
  col_fun <- circlize::colorRamp2(htRange, htCol)

  # anno color
  if (annoCol == FALSE) {
    set.seed(colseed)
    anno_col <- circlize::rand_color(
      ncol(htdf),
      luminosity = annoColType,
      transparency = annoColTypeAlpha
    )
    # print(c("Your cluster annotation color is:", anno_col))
  } else if (annoCol == TRUE) {
    # give your own color vectors
    anno_col <- myanCol
  } else {
    stop("Give TRUE or FALSE paramters!")
  }
  names(anno_col) <- colnames(htdf)

  # top annotation
  column_ha <- ComplexHeatmap::HeatmapAnnotation(
    cluster = colnames(htdf),
    show_legend = FALSE,
    show_annotation_name = clusterAnnoName,
    col = list(cluster = anno_col)
  )

  # whether mark your genes on plot
  if (!is.null(markGenes)) {
    # all genes
    rowGene <- rownames(htdf)

    # target gene
    annoGene <- markGenes

    # get target gene index; genes missing from the averaged matrix cannot be marked
    index <- match(annoGene, rowGene)
    keep_index <- !is.na(index)
    annoGene <- annoGene[keep_index]
    index <- index[keep_index]

    # some genes annotation
    if (length(index) > 0) {
      geneMark <- ComplexHeatmap::rowAnnotation(
        gene = ComplexHeatmap::anno_mark(
          at = index,
          labels = annoGene,
          labels_gp = grid::gpar(
            fontface = "italic",
            fontsize = feature.fontsize
          )
        ),
        ...
      )
      right_annotation <- geneMark
    } else {
      right_annotation <- NULL
    }
  } else {
    right_annotation <- NULL
  }

  # control heatmap width and height
  if (is.null(width) || is.null(height)) {
    # plot
    ComplexHeatmap::Heatmap(
      htdf,
      show_row_dend = TRUE,
      show_column_dend = TRUE,
      name = "Z-score",
      cluster_columns = cluster_columns,
      cluster_rows = cluster_rows,
      # column_title = "Clusters",
      right_annotation = right_annotation,
      show_row_names = showRowNames,
      column_names_gp = grid::gpar(fontsize = cluster.fontsize),
      row_names_gp = grid::gpar(
        fontface = "italic",
        fontsize = feature.fontsize
      ),
      row_names_side = row_names_side,
      border = border,
      column_names_side = "top",
      column_names_rot = column_names_rot,
      top_annotation = column_ha,
      col = col_fun,
      ...
    )
  } else {
    # plot
    ComplexHeatmap::Heatmap(
      htdf,
      show_row_dend = TRUE,
      show_column_dend = TRUE,
      name = "Z-score",
      cluster_columns = cluster_columns,
      cluster_rows = cluster_rows,
      # column_title = "Clusters",
      right_annotation = right_annotation,
      show_row_names = showRowNames,
      column_names_gp = grid::gpar(fontsize = cluster.fontsize),
      row_names_gp = grid::gpar(
        fontface = "italic",
        fontsize = feature.fontsize
      ),
      row_names_side = row_names_side,
      border = border,
      column_names_side = "top",
      column_names_rot = column_names_rot,
      top_annotation = column_ha,
      col = col_fun,
      width = ggplot2::unit(width, "cm"),
      height = ggplot2::unit(height, "cm"),
      ...
    )
  }
}

readSeurat <- function(path, verbose = FALSE){
  if(verbose){message("SeuratExplorer: Reading in data...")}
  # read data
  if (tolower(tools::file_ext(path)) == 'qs2') {
    obj <- qs2::qs_read(path)
  }else{
    obj <- readRDS(path)
  }
  return(obj)
}

updateSeurat <- function(obj, verbose = FALSE){
  # update Seurat object
  if (inherits(obj, 'seurat')) { # for very old version: seurat object
    if(verbose){message('SeuratExplorer: Update Seurat Object for very old versions!')}
    obj <- suppressMessages(SeuratObject::UpdateSeuratObject(obj))
  }else if(SeuratObject::Version(obj) < utils::packageVersion('SeuratObject')) {
    if(verbose){message('SeuratExplorer: Update Seurat Object for old versions!')}
    obj <- suppressMessages(SeuratObject::UpdateSeuratObject(obj))
  }else{
    if(verbose){message('SeuratExplorer: Update Seurat Object escaped for it has been the latest version!')}
  }
  return(obj)
}

load_seurat_object <- function(path, data, verbose = FALSE){
  obj <- tryCatch({
    updateSeurat(readSeurat(path = path, verbose = verbose),
                 verbose = verbose)
  }, error = function(e) {
    return(FALSE)
  })
  if (is.logical(obj) && obj == FALSE) {
    showModal(modalDialog(
      title = tagList(icon("exclamation-triangle"), "Error"),
      tags$div(
        tags$p("Read file failed!"),
        tags$small(style = "color: #6c757d;", "Please check the file format and try again.")
      ),
      easyClose = TRUE,
      footer = modalButton("OK"),
      size = "m"
    ))
    return(FALSE)
  }
  if (!all(validObject(obj), inherits(obj, "Seurat"))) {
    showModal(modalDialog(
      title = tagList(icon("exclamation-triangle"), "Error"),
      tags$div(
        tags$p("Invalid object type."),
        tags$small(style = "color: #6c757d;", paste0("The submitted data is a ", class(obj)[[1]], " object, not a Seurat object!"))
      ),
      easyClose = TRUE,
      footer = modalButton("OK"),
      size = "m"
    ))
    return(FALSE)
  }
  data$Path <- path

  data$obj <- prepare_seurat_object(obj = obj,
                                    verbose = verbose)

  # Restore custom colours from an object that was exported by this app.
  data$cluster_colors <- tryCatch(data$obj@misc$SeuratExplorer$cluster_colors,
                                  error = function(e) NULL)
  if (is.null(data$cluster_colors) || !is.list(data$cluster_colors)) {
    data$cluster_colors <- list()
  }

  data$reduction_options <- prepare_reduction_options(obj = data$obj,
                                                      keywords = getOption("SeuratExplorerReductionKeyWords"),
                                                      verbose = verbose)

  data$reduction_default <- if (length(data$reduction_options) > 0) unname(data$reduction_options[1]) else NULL

  data$assays_slots_options <- prepare_assays_slots(obj = data$obj,
                                                    data_slot = data$assay_slots,
                                                    verbose = verbose)

  data$assays_options <- prepare_assays_options(Alist = data$assays_slots_options,
                                                verbose = verbose)

  data$assay_default <- ifelse(is.null(DefaultAssay(data$obj)), data$assays_options[1],
                               DefaultAssay(data$obj))

  data$cluster_options <- prepare_cluster_options(df = data$obj@meta.data,
                                                  verbose = verbose)

  data$gene_annotations_list <- prepare_gene_annotations(obj = data$obj,
                                                         verbose = verbose)

  data$split_options <- prepare_split_options(df = data$obj@meta.data,
                                              max.level = data$split_maxlevel,
                                              verbose = verbose)

  data$extra_qc_options <- prepare_qc_options(df = data$obj@meta.data,
                                              types = c("double","integer","numeric"),
                                              verbose = verbose)

  # A freshly loaded object always starts uncropped.
  data$crop_backup <- NULL

  check_data(data = data)
  return(TRUE)
}

is_writable_dir <- function(path){
  tryCatch({
    created <- dir.create(path, recursive = TRUE, showWarnings = FALSE)
    if (!created && !dir.exists(path)) {
      return(FALSE)
    }
    probe <- file.path(path, paste0(".SeuratExplorer_write_test_", Sys.getpid()))
    file.create(probe, showWarnings = FALSE)
    was_created <- file.exists(probe)
    if (was_created) {
      unlink(probe, force = TRUE)
    }
    isTRUE(was_created)
  }, error = function(e) FALSE)
}

# Cache file name derived from the configured demo data URL, so that changing
# `DemoDataURL` can never silently reuse an unrelated file already in the cache.
# For the built-in default URL this returns exactly the historical file name,
# so existing caches keep working.
demo_cache_filename <- function(url) {
  urls <- as.character(url)
  urls <- urls[!is.na(urls) & nzchar(urls)]
  if (length(urls) == 0) return("demo-data.rds")
  path_part <- sub("[?#].*$", "", urls[1])   # drop query string / fragment
  base <- basename(path_part)
  base <- gsub("[^A-Za-z0-9._-]", "_", base)
  if (!nzchar(base) || base %in% c(".", "..")) base <- "demo-data"
  # keep the per-URL stem even without an .rds extension, otherwise any two
  # extension-less URLs would collapse onto the same cache entry
  if (!grepl("\\.rds$", base, ignore.case = TRUE)) base <- paste0(base, ".rds")
  base
}

demo_cache_dir <- function(){
  candidates <- c(
    getOption("SeuratExplorerDemoDataCacheDir"),
    Sys.getenv("SEURATEXPLORER_CACHE_DIR", unset = NA_character_),
    tryCatch(tools::R_user_dir("SeuratExplorer", which = "cache"), error = function(e) NA_character_)
  )
  candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
  for (candidate in candidates) {
    if (is_writable_dir(candidate)) {
      return(candidate)
    }
  }
  fallback <- file.path(tempdir(), "SeuratExplorer-cache")
  dir.create(fallback, recursive = TRUE, showWarnings = FALSE)
  fallback
}

update_demo_progress <- function(session, offset, total){
  tryCatch(
    shiny::setProgress(
      value = offset / total,
      detail = paste0(round(offset / 1048576, 1), " / ", round(total / 1048576, 1), " MB"),
      session = session
    ),
    error = function(e) NULL
  )
}

demo_fetch_range <- function(url, start, end, connecttimeout = 60){
  handle <- curl::new_handle()
  curl::handle_setopt(
    handle,
    followlocation = TRUE,
    failonerror = TRUE,
    connecttimeout = connecttimeout,
    low_speed_limit = 1,
    low_speed_time = 120,
    accept_encoding = "",
    range = paste0(start, "-", end)
  )
  response <- curl::curl_fetch_memory(url = url, handle = handle)
  if (response$status_code >= 400) {
    stop("Failed to download the demo data (HTTP ", response$status_code, ").")
  }
  total <- NULL
  header_lines <- strsplit(rawToChar(response$headers), "\r\n")[[1]]
  content_range <- grep("^content-range:", header_lines, ignore.case = TRUE, value = TRUE)
  if (length(content_range) > 0) {
    matched <- regmatches(content_range[1], regexec("/([0-9]+)[[:space:]]*$", trimws(content_range[1])))[[1]]
    if (length(matched) >= 2) {
      total <- suppressWarnings(as.numeric(matched[2]))
    }
  } else if (start == 0) {
    total <- length(response$content)
  }
  list(content = response$content, total = total)
}

download_demo_data <- function(url, dest, session = shiny::getDefaultReactiveDomain(), expected_md5 = NULL, chunk_size = 4 * 1024^2){
  urls <- as.character(url)
  urls <- urls[!is.na(urls) & nzchar(urls)]
  if (length(urls) == 0) {
    stop("No demo data URL is configured.")
  }
  last_error <- NULL
  for (i in seq_along(urls)) {
    ok <- tryCatch({
      download_demo_data_from_url(urls[i], dest = dest, session = session,
                                  expected_md5 = expected_md5, chunk_size = chunk_size)
      TRUE
    }, error = function(e) {
      last_error <<- e
      FALSE
    })
    if (isTRUE(ok)) {
      return(invisible(dest))
    }
    if (i < length(urls)) {
      tryCatch(
        shiny::setProgress(session = session, value = 0,
                           detail = "Primary source failed, trying a backup source ..."),
        error = function(e) NULL
      )
    }
  }
  stop(conditionMessage(last_error))
}

download_demo_data_from_url <- function(url, dest, session = shiny::getDefaultReactiveDomain(), expected_md5 = NULL, chunk_size = 4 * 1024^2){
  if (!dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE) && !dir.exists(dirname(dest))) {
    stop("Cannot create the demo data cache directory.")
  }
  tmp <- paste0(dest, ".part")
  if (file.exists(tmp)) unlink(tmp, force = TRUE)

  first <- demo_fetch_range(url, start = 0, end = chunk_size - 1)
  if (length(first$content) == 0) {
    stop("The downloaded demo data file is empty.")
  }
  total <- first$total

  con <- file(tmp, "wb")
  con_open <- TRUE
  on.exit({
    if (con_open) try(close(con), silent = TRUE)
    if (file.exists(tmp)) unlink(tmp, force = TRUE)
  }, add = TRUE)

  writeBin(first$content, con)
  offset <- length(first$content)

  if (!is.null(total) && is.finite(total) && total > offset) {
    update_demo_progress(session, offset, total)
    while (offset < total) {
      end <- min(offset + chunk_size - 1, total - 1)
      chunk <- demo_fetch_range(url, start = offset, end = end)
      if (length(chunk$content) == 0) {
        stop("The demo data download stalled before completion.")
      }
      writeBin(chunk$content, con)
      offset <- offset + length(chunk$content)
      update_demo_progress(session, offset, total)
      Sys.sleep(0.02)
    }
  } else {
    update_demo_progress(session, offset, max(offset, 1))
    Sys.sleep(0.02)
  }

  close(con)
  con_open <- FALSE
  if (!file.exists(tmp) || file.size(tmp) == 0) {
    stop("The downloaded demo data file is empty.")
  }
  if (!is.null(total) && is.finite(total) && file.size(tmp) != total) {
    stop("The downloaded demo data is incomplete.")
  }
  if (!is.null(expected_md5) && nzchar(expected_md5)) {
    actual_md5 <- unname(tools::md5sum(tmp))
    if (!identical(tolower(actual_md5), tolower(expected_md5))) {
      stop("The downloaded demo data failed the integrity check (md5 mismatch).")
    }
  }
  file.rename(tmp, dest)
  invisible(dest)
}

resolve_plot_inputs <- function(data, cluster = NULL, assay = NULL, idents = NULL){
  cluster_column <- cluster
  if (is.null(cluster_column) || !(cluster_column %in% colnames(data$obj@meta.data))) {
    cluster_column <- data$cluster_default
  }
  if (is.null(cluster_column) || !(cluster_column %in% colnames(data$obj@meta.data))) {
    cluster_column <- data$cluster_options[1]
  }
  level_values <- levels(data$obj@meta.data[, cluster_column])
  if (is.null(level_values)) {
    level_values <- unique(as.character(data$obj@meta.data[, cluster_column]))
  }
  # Keep the factor level order (set by Reorder Cluster Levels); only filter
  # by the selected clusters.
  idents_used <- if (is.null(idents)) level_values else
    level_values[level_values %in% as.character(idents)]
  if (length(idents_used) == 0) {
    idents_used <- level_values
  }
  assay_name <- assay
  if (is.null(assay_name) || !(assay_name %in% Seurat::Assays(data$obj))) {
    assay_name <- data$assay_default
  }
  if (is.null(assay_name) || !(assay_name %in% Seurat::Assays(data$obj))) {
    assay_name <- data$assays_options[1]
  }
  list(cluster = cluster_column, levels = level_values, idents = idents_used,
       order = idents_used, assay = assay_name)
}

check_data <- function(data, key_paramaters = c('reduction_options', 'cluster_options', 'assays_options', 'assays_slots_options', 'split_options')){
  zero_length_parameters <- names(data)[unname(unlist(lapply(data, function(x){length(x) == 0})))]
  zero_length_parameters <- zero_length_parameters[zero_length_parameters %in% key_paramaters]
  if (length(zero_length_parameters) != 0) {
    # give a specific, actionable message when the object has no qualifying dimensionality reduction
    if ('reduction_options' %in% zero_length_parameters) {
      reduction_keywords <- getOption("SeuratExplorerReductionKeyWords", default = c("umap", "tsne"))
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "No Dimensionality Reduction Found"),
        tags$div(
          tags$p("This Seurat object has no dimensionality reduction matching the keywords:"),
          tags$pre(paste(reduction_keywords, collapse = ", ")),
          tags$p("Dim Reduction Plot, Feature Plot and Rename Clusters will not work. Please provide a Seurat object with reductions (e.g. 'umap', 'tsne', 'pca'), or adjust the 'ReductionKeyWords' argument of launchSeuratExplorer() to match your data.")
        ),
        easyClose = TRUE,
        footer = modalButton("OK"),
        size = "m"
      ))
      zero_length_parameters <- setdiff(zero_length_parameters, 'reduction_options')
    }
    if (length(zero_length_parameters) != 0) {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Warning"),
        tags$div(
          tags$p(paste0("Key parameters found with zero length: ", paste0(zero_length_parameters, collapse = ', '), '.')),
          tags$small(style = "color: #6c757d;", "Related functions will not work properly!")
        ),
        easyClose = TRUE,
        footer = modalButton("OK"),
        size = "m"
      ))
    }
  }
}


# > SCT assay related bug:
# https://github.com/satijalab/seurat/issues/8235; 2025.03.26, may be Seurat Package will solve this bug in future.
# and: https://github.com/satijalab/seurat/pull/8203
# this bug can affect 'FindAllMarkers' function.
check_SCT_assay <- function(seu_obj){
  if (length(seu_obj@assays$SCT@SCTModel.list) > 1) {
    SCT_first_umiassay <- seu_obj@assays$SCT@SCTModel.list[[1]]@umi.assay
    for (i in 2:length(seu_obj@assays$SCT@SCTModel.list)) {
      methods::slot(object = seu_obj@assays$SCT@SCTModel.list[[i]], name="umi.assay") <- SCT_first_umiassay
    }
    seu_obj <- Seurat::PrepSCTFindMarkers(object = seu_obj)
  }
  return(seu_obj)
}

check_genes_error <- "None of the input genes can be found!"

# for plot features related functions when none of the input features can be recognized
empty_plot <- ggplot2::ggplot() +
  ggplot2::annotate('text', x = 0, y = 0, label = 'Please input correct features!\n Unrecognized features will be removed automatically.\n You can check the features in "Search Features" page.\n Or at least select one cluster.', color = 'darkgrey', size = 6)  +
  ggplot2::theme_bw() +
  ggplot2::geom_blank() +
  ggplot2::theme(axis.title = ggplot2::element_blank(),
                 axis.text = ggplot2::element_blank(),
                 axis.ticks = ggplot2::element_blank())


# for dimension-reduction related plots when the Seurat object has no reductions matching the keywords
empty_plot_no_reduction <- ggplot2::ggplot() +
  ggplot2::annotate('text', x = 0, y = 0,
                    label = 'No dimensionality reduction found!\nThis Seurat object has no reduction matching the configured keywords.\nPlease use an object with "umap" / "tsne" / "pca" reductions,\nor adjust the ReductionKeyWords argument of launchSeuratExplorer().',
                    color = 'darkgrey', size = 5) +
  ggplot2::theme_bw() +
  ggplot2::geom_blank() +
  ggplot2::theme(axis.title = ggplot2::element_blank(),
                 axis.text = ggplot2::element_blank(),
                 axis.ticks = ggplot2::element_blank())


# Extract values for the "Gene Based Cluster" module.
# `name` is either a gene/feature of `assay` or a numeric column of the cell metadata
# (e.g. a module score added by AddModuleScore). Returns a named numeric vector
# (names = cell names, NA preserved), or NULL when `name` matches neither.
get_genecluster_values <- function(obj, name, assay, layer, meta_numeric_columns) {
  if (name %in% rownames(obj@assays[[assay]])) {
    expr_df <- Seurat::FetchData(obj, vars = name, assay = assay, layer = layer)
    vals <- expr_df[[1]]
    names(vals) <- rownames(expr_df)
    return(vals)
  }
  if (name %in% meta_numeric_columns) {
    vals <- obj@meta.data[[name]]
    names(vals) <- rownames(obj@meta.data)
    return(vals)
  }
  return(NULL)
}



check_allowed_chars <- function(text_string, allowed_characters = "[^a-z A-Z0-9_+-]") {
  # Returns TRUE if NO forbidden characters are found (meaning only allowed chars are present)
  # allows for letters, numbers, whitespace, -, +, and _
  !grepl(allowed_characters, text_string)
}



############################## Gene set scoring (AddModuleScore / AUCell)
# Single entry point used by the "Module Score" tab.
# Every method returns the Seurat object with exactly one new numeric metadata
# column called `name`, plus an `info` list that the UI reports to the user.

# One explicit width for the two Module Score action buttons: "Check Genes" in
# the tab UI and "Compute Module Score" rendered after the gene check. Left to
# its own devices the submit button stretched across the whole card, which made
# the pair look unrelated; a shared width makes them read as one column, left
# aligned with the rest of the controls. .btn-action already supplies padding,
# radius and font weight, so only the width is fixed here. min-width (rather
# than width) keeps a longer label or a wider font from clipping the text.
modulescore_action_button_style <- "min-width: 260px;"

score_gene_set_addmodulescore <- function(obj, genes, name, assay = NULL, seed = 1) {
  if (is.null(assay) || !nzchar(assay)) {
    assay <- SeuratObject::DefaultAssay(obj)
  }
  if (name %in% colnames(obj@meta.data)) {
    stop("Column '", name, "' already exists in the metadata.", call. = FALSE)
  }
  # AddModuleScore writes '<name>1', so that column must be free as well,
  # otherwise an existing metadata column would be silently overwritten.
  tmp_name <- name
  while (paste0(tmp_name, "1") %in% colnames(obj@meta.data)) {
    tmp_name <- paste0(tmp_name, "_")
  }
  full_col_name <- paste0(tmp_name, "1")
  obj <- Seurat::AddModuleScore(object = obj, features = list(genes),
                                name = tmp_name, assay = assay, seed = seed)
  colnames(obj@meta.data)[colnames(obj@meta.data) == full_col_name] <- name
  list(
    obj = obj,
    info = list(method = "addmodulescore", assay = assay,
                n_genes = length(genes), note = NULL)
  )
}


# Build AUCell rankings for an assay, reusing a cached copy while the matrix is
# unchanged. `cache` is an environment owned by the Shiny session: rankings are
# deliberately kept OUT of the Seurat object because they are large and the app
# copies the object on every `obj <- ...` assignment.
get_aucell_rankings <- function(obj, assay, cache = NULL, layer_slot = "data",
                                splitByBlocks = TRUE) {
  if (!requireNamespace("AUCell", quietly = TRUE)) {
    stop("Package 'AUCell' is required. Install it with BiocManager::install(\"AUCell\").",
         call. = FALSE)
  }

  note <- NULL
  layers_available <- tryCatch(SeuratObject::Layers(obj[[assay]]),
                               error = function(e) character(0))
  if (identical(layer_slot, "data") && !("data" %in% layers_available)) {
    layer_slot <- "counts"
    note <- "This assay has no 'data' layer; AUCell ranked the raw counts instead."
  }

  mat <- if (identical(layer_slot, "counts")) {
    get_counts_matrix(obj, assay = assay)
  } else {
    get_data_matrix(obj, assay = assay)
  }
  if (is.null(mat) || nrow(mat) == 0 || ncol(mat) == 0) {
    stop("Cannot extract the expression matrix of assay '", assay, "'.", call. = FALSE)
  }

  cell_names <- colnames(mat)
  key <- paste(assay, layer_slot, nrow(mat), ncol(mat),
               cell_names[1], cell_names[length(cell_names)], sep = "|")
  if (!is.null(cache) && exists(key, envir = cache, inherits = FALSE)) {
    return(list(rankings = get(key, envir = cache, inherits = FALSE),
                n_genes = nrow(mat), layer_slot = layer_slot,
                note = note, cached = TRUE))
  }

  rankings <- AUCell::AUCell_buildRankings(exprMat = mat, plotStats = FALSE,
                                           splitByBlocks = splitByBlocks)
  if (!is.null(cache)) {
    assign(key, rankings, envir = cache)
  }
  list(rankings = rankings, n_genes = nrow(mat), layer_slot = layer_slot,
       note = note, cached = FALSE)
}


score_gene_set_aucell <- function(obj, genes, name, assay = NULL, auc_pct = 5,
                                  auc_max_rank = NULL, cache = NULL, seed = 1) {
  if (is.null(assay) || !nzchar(assay)) {
    assay <- SeuratObject::DefaultAssay(obj)
  }
  if (name %in% colnames(obj@meta.data)) {
    stop("Column '", name, "' already exists in the metadata.", call. = FALSE)
  }
  if (length(genes) == 0) {
    stop("The gene set is empty after matching against the assay.", call. = FALSE)
  }

  rk <- get_aucell_rankings(obj = obj, assay = assay, cache = cache,
                            layer_slot = "data")

  auc_max_rank <- if (is.null(auc_max_rank) || !is.finite(auc_max_rank)) {
    ceiling((auc_pct / 100) * rk$n_genes)
  } else {
    as.integer(auc_max_rank)
  }
  auc_max_rank <- as.integer(max(1, min(auc_max_rank, rk$n_genes)))

  # AUCell requires a NAMED list of gene sets: the name becomes the row name
  # of getAUC(), so reuse the metadata column name.
  gene_sets <- stats::setNames(list(genes), name)
  auc <- AUCell::AUCell_calcAUC(geneSets = gene_sets, rankings = rk$rankings,
                                normAUC = TRUE, aucMaxRank = auc_max_rank)
  auc_mat <- AUCell::getAUC(auc)
  # AUCell returns gene sets in rows and cells in columns; stay tolerant about
  # the orientation instead of silently binding scores to the wrong cells.
  if (nrow(auc_mat) == 1 && all(colnames(obj) %in% colnames(auc_mat))) {
    scores <- as.numeric(auc_mat[1, colnames(obj)])
  } else if (ncol(auc_mat) == 1 && all(colnames(obj) %in% rownames(auc_mat))) {
    scores <- as.numeric(auc_mat[colnames(obj), 1])
  } else {
    stop("Unexpected AUCell result shape (", nrow(auc_mat), " x ", ncol(auc_mat),
         ") or cell names do not match the object.", call. = FALSE)
  }
  if (length(scores) != ncol(obj) || anyNA(scores)) {
    stop("AUCell did not return a score for every cell.", call. = FALSE)
  }

  obj@meta.data[[name]] <- scores
  if (is.null(obj@misc$gene_set_scores)) {
    obj@misc$gene_set_scores <- list()
  }
  obj@misc$gene_set_scores[[name]] <- list(
    method = "aucell", assay = assay, layer = rk$layer_slot,
    n_genes = length(genes), genes = genes, auc_max_rank = auc_max_rank,
    normAUC = TRUE
  )

  note <- rk$note
  if (is.null(note) && length(genes) < 30) {
    note <- "The gene set has fewer than 30 genes; AUCell scores may be noisy."
  }
  list(
    obj = obj,
    info = list(method = "aucell", assay = assay, n_genes = length(genes),
                layer = rk$layer_slot, auc_max_rank = auc_max_rank,
                cached = rk$cached, note = note)
  )
}


compute_gene_set_score <- function(obj, genes, name,
                                   method = c("addmodulescore", "aucell"),
                                   assay = NULL, auc_pct = 5,
                                   auc_max_rank = NULL, cache = NULL, seed = 1) {
  method <- match.arg(method)
  if (identical(method, "aucell")) {
    score_gene_set_aucell(obj = obj, genes = genes, name = name, assay = assay,
                          auc_pct = auc_pct, auc_max_rank = auc_max_rank,
                          cache = cache, seed = seed)
  } else {
    score_gene_set_addmodulescore(obj = obj, genes = genes, name = name,
                                  assay = assay, seed = seed)
  }
}


# --- cancellable, chunked long-running computations ----------------------
# Seurat::FindAllMarkers is a loop of FindMarkers() calls, one per cluster.
# Doing that loop here - one cluster per event-loop tick - keeps the Shiny app
# responsive so the Cancel button can interrupt a long run. The assembled table
# is identical to FindAllMarkers(only.pos = TRUE).

find_markers_one_cluster <- function(object, cluster, cluster_col, assay = NULL,
                                     test.use = "wilcox", logfc.threshold = 0.1,
                                     min.pct = 0.01, min.diff.pct = -Inf,
                                     only.pos = TRUE, return.thresh = 0.01) {
  genes.de <- Seurat::FindMarkers(object = object, assay = assay,
                                  ident.1 = cluster, ident.2 = NULL,
                                  group.by = cluster_col, test.use = test.use,
                                  logfc.threshold = logfc.threshold,
                                  min.pct = min.pct, min.diff.pct = min.diff.pct,
                                  only.pos = only.pos, verbose = FALSE)
  if (is.null(genes.de) || nrow(genes.de) == 0) {
    return(NULL)
  }
  if (identical(test.use, "roc")) {
    genes.de <- genes.de[genes.de$myAUC > return.thresh |
                           genes.de$myAUC < (1 - return.thresh), , drop = FALSE]
  } else {
    genes.de <- genes.de[order(genes.de$p_val,
                               -abs(genes.de$pct.1 - genes.de$pct.2)), , drop = FALSE]
    genes.de <- genes.de[genes.de$p_val < return.thresh, , drop = FALSE]
  }
  if (nrow(genes.de) == 0) {
    return(NULL)
  }
  genes.de$cluster <- cluster
  genes.de$gene <- rownames(genes.de)
  genes.de
}

# Same final assembly as Seurat::FindAllMarkers(only.pos = TRUE).
finalize_find_all_markers <- function(parts) {
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (length(parts) == 0) {
    return(data.frame())
  }
  gde.all <- do.call(rbind, parts)
  gde.all[gde.all[[2]] > 0, , drop = FALSE]
}


# Static note for long-running DEG dialogs. Seurat emits a one-time console
# message when presto is missing; that message used to be picked up by the
# progress handler and corrupted the progress bar. Show it as a fixed block
# (below the wait text, above the progress bar) for the whole computation.
presto_missing_ui <- function() {
  if (requireNamespace("presto", quietly = TRUE)) {
    return(NULL)
  }
  div(
    style = paste0("background: #fff3cd; border-left: 4px solid #ffc107; ",
                   "padding: 8px 10px; margin: 10px 0; font-size: 12px; ",
                   "line-height: 1.4; color: #856404;"),
    icon("info-circle", style = "margin-right: 5px;"),
    tags$strong("presto is not installed."),
    " The Wilcoxon rank sum test will use Seurat's slower implementation, so this step may take much longer.",
    tags$br(),
    tags$code(style = "font-size: 11px;", "install.packages('presto')"),
    " and restart the app to enable the fast version."
  )
}


# Consistent "working" modal for long-running analyses.
# A progress bar and a Cancel button are added only when their ids are supplied.
# The progress bar is created as `progress_id`; the text line that the update
# helpers write to is `progress_id` + "_text", so wait_modal() can replace the
# hand-written dialogs without touching the step functions.
wait_modal <- function(title, detail = NULL, extra = NULL, note = NULL,
                       progress_id = NULL, cancel_id = NULL, total = 100) {
  if (is.null(detail)) detail <- "Please wait, this may take a while..."
  showModal(modalDialog(
    title = tagList(icon("hourglass-start", class = "fa-spin"), " ", title),
    tags$p(detail),
    extra,
    if (!is.null(progress_id)) {
      shinyWidgets::progressBar(id = progress_id, value = 0, total = total,
                                status = "success", striped = TRUE)
    },
    if (!is.null(progress_id)) {
      tags$p(id = paste0(progress_id, "_text"), align = "center",
             style = "margin-top: 10px;")
    },
    if (!is.null(note)) {
      tags$small(note, style = "color: #6c757d; display: block; margin-top: 8px;")
    },
    footer = if (is.null(cancel_id)) {
      NULL
    } else {
      tagList(actionButton(cancel_id, "Cancel", class = "btn-danger btn-action"))
    },
    size = "m"
  ))
}

# Consistent error dialog: the footer is always "OK", and a raw error message
# goes into <pre> instead of being pasted into a <p>.
show_error <- function(title, detail, subtitle = NULL, code = NULL, size = "m") {
  showModal(modalDialog(
    title = tagList(icon("exclamation-triangle"), " ", title),
    tags$div(
      tags$p(detail),
      if (!is.null(code)) {
        tags$pre(style = "color: #dc3545; white-space: pre-wrap;", code)
      },
      if (!is.null(subtitle)) {
        tags$small(style = "color: #6c757d;", subtitle)
      }
    ),
    easyClose = TRUE,
    footer = modalButton("OK"),
    size = size
  ))
}


# Provenance shown above every result table, so a result can always be traced
# back to the object it was computed from, the analysis and its main parameters.
# Two lines: when + which dataset first, the parameters indented underneath.
#   line 1: "2026-10-28 14:05 \u00b7 10X_G101"
#   line 2: "Cluster markers \u00b7 1234 markers \u00b7 test: wilcox \u00b7 assay: RNA"
run_info_line <- function(..., dataset = NULL, obj = NULL) {
  parts <- as.character(unlist(list(...), use.names = FALSE))
  parts <- parts[!is.na(parts) & nzchar(parts)]
  if (is.null(dataset) && !is.null(obj)) dataset <- dataset_label(obj)
  dataset <- as.character(dataset)
  dataset <- dataset[!is.na(dataset) & nzchar(dataset)]
  list(time = format(Sys.time(), "%Y-%m-%d %H:%M"),
       dataset = if (length(dataset) > 0) dataset[1] else NULL,
       params = parts)
}


# Identity of the object a result came from: the Seurat project name (for a 10X
# load this is the sample folder name), with a neutral fallback so the first
# line of the provenance block is never empty.
dataset_label <- function(obj) {
  if (is.null(obj)) return(NULL)
  nm <- tryCatch(obj@project.name, error = function(e) NULL)
  if (is.null(nm) || length(nm) == 0 || is.na(nm[1]) || !nzchar(nm[1])) {
    nm <- "Seurat object"
  }
  nm[1]
}


# The assay an analysis really used: the selector value when there is one,
# otherwise the object's default assay, which is what Seurat falls back to when
# the parameter is NULL (a run can start before the selector sends a value).
assay_label <- function(assay, obj) {
  if (!is.null(assay) && length(assay) > 0 && !is.na(assay[1]) && nzchar(assay[1])) {
    return(assay[1])
  }
  tryCatch(SeuratObject::DefaultAssay(obj), error = function(e) "-")
}


# Rendering of run_info_line() for a result card. Two lines by default: the data
# identity on top, the parameters indented under it, so a long parameter list
# can wrap without being read as part of the heading. `one_line = TRUE` puts the
# time, the dataset and every parameter on a single row that wraps between
# parameters, for a card whose tab already names the analysis.
run_info_ui <- function(info, one_line = FALSE) {
  if (is.null(info)) return(NULL)
  # Tolerate the single-line form still held by an older session.
  if (is.character(info)) {
    return(tags$div(style = "color: #5C636A; font-size: 12px; margin-bottom: 6px;",
                    icon("clock-rotate-left"), " ", info))
  }
  time_chip <- tagList(
    icon("clock-rotate-left"),
    tags$span(style = "font-weight: 600; color: #374151;", info$time)
  )
  dataset_chip <- if (!is.null(info$dataset)) {
    tagList(tags$span("\u00b7"),
            tags$span(style = "font-weight: 600; color: #1F2937;", info$dataset))
  }
  if (isTRUE(one_line)) {
    return(tags$div(
      style = "margin-bottom: 6px; font-size: 12px; color: #5C636A;",
      tags$div(
        style = "display: flex; align-items: center; gap: 6px; flex-wrap: wrap;",
        time_chip,
        dataset_chip,
        lapply(info$params, function(p) tags$span(paste0("\u00b7 ", p)))
      )
    ))
  }
  tags$div(style = "margin-bottom: 6px; font-size: 12px; color: #5C636A;",
    tags$div(style = "display: flex; align-items: center; gap: 6px; flex-wrap: wrap;",
      time_chip,
      dataset_chip
    ),
    if (length(info$params) > 0) {
      tags$div(style = "padding-left: 22px; margin-top: 2px; line-height: 1.5;",
               paste(info$params, collapse = " \u00b7 "))
    }
  )
}

############################## Pseudobulk (sample-level) differential expression
# Cells from one biological sample are summed into a single expression profile,
# so the sample - not the cell - is the unit of testing. Testing individual
# cells as independent replicates ignores the variance between samples and
# inflates the number of "significant" genes for cross-condition questions
# (see Seurat's DE vignette; Squair et al. 2021, Zimmerman et al. 2021).

# Is a package installed? system.file() is a plain library-path lookup and never
# loads the namespace, unlike requireNamespace() (AUCell took ~7 s to load on
# Windows and used to stall a whole renderUI).
pkg_installed <- function(pkg) nzchar(system.file(package = pkg))


# Does this assay carry raw counts? Only counts should be summed and handed to
# DESeq2: the normalised 'data' layer is fine for wilcox/t on pseudobulk, but
# DESeq2 expects integer-like values.
assay_has_counts <- function(obj, assay = NULL) {
  if (is.null(obj)) return(FALSE)
  if (is.null(assay) || !nzchar(assay)) {
    assay <- tryCatch(SeuratObject::DefaultAssay(obj), error = function(e) NULL)
  }
  if (is.null(assay) || !assay %in% Seurat::Assays(obj)) return(FALSE)
  layers <- tryCatch(SeuratObject::Layers(obj[[assay]]), error = function(e) character(0))
  # Seurat v5 keeps one counts layer per sample ("counts.Ileum-WT", ...) until
  # JoinLayers() is called, so a literal "counts" is not the only valid shape.
  any(layers == "counts" | startsWith(layers, "counts."))
}


# Check a pseudobulk design and describe what would be tested. Returns the hard
# blockers, the notes worth showing, the profile table and the feasible
# comparisons, so the UI can explain itself before anything runs.
pseudobulk_plan <- function(meta, sample_col, group_col, cluster_col = NULL,
                            min_cells = 10, test = "DESeq2", has_counts = TRUE,
                            reference = NULL, cluster_only = NULL) {
  plan <- list(ok = FALSE, blockers = character(0), notes = character(0),
               profiles = NULL, dropped = NULL, comparisons = NULL,
               samples_per_group = NULL, group_levels = character(0))
  fail <- function(msg) { plan$blockers <- c(plan$blockers, msg); plan }

  if (is.null(meta) || !is.data.frame(meta)) return(fail("No cell metadata available."))
  if (is.null(sample_col) || !nzchar(sample_col) || !sample_col %in% names(meta)) {
    return(fail("Choose a biological sample column."))
  }
  if (is.null(group_col) || !nzchar(group_col) || !group_col %in% names(meta)) {
    return(fail("Choose a condition column."))
  }

  use_cluster <- !is.null(cluster_col) && nzchar(cluster_col) && cluster_col %in% names(meta)
  sm <- as.character(meta[[sample_col]])
  gp <- as.character(meta[[group_col]])
  cl <- if (use_cluster) as.character(meta[[cluster_col]]) else rep("All cells", nrow(meta))
  keep <- !is.na(sm) & !is.na(gp) & !is.na(cl) & nzchar(sm) & nzchar(gp)
  if (!any(keep)) return(fail("No cell carries both a sample and a condition label."))

  # Restrict the design to one cell group: only that group is counted and
  # tested, and every other group is left out of the comparisons.
  if (!is.null(cluster_only) && nzchar(cluster_only)) {
    if (!use_cluster) {
      return(fail("A cell group was requested without a cell group column."))
    }
    if (!cluster_only %in% cl[keep]) {
      return(fail(paste0("Cell group '", cluster_only, "' has no cells in column '",
                         cluster_col, "'.")))
    }
    keep <- keep & cl == cluster_only
  }

  # Keep the factor order when the column is a factor, otherwise sort.
  group_levels <- if (is.factor(meta[[group_col]])) {
    levels(droplevels(meta[[group_col]]))
  } else {
    sort(unique(gp[keep]))
  }
  group_levels <- group_levels[group_levels %in% gp[keep]]
  # Seurat writes identity names with "_" rewritten to "-", so labels such as
  # "Peg3_Het" and "Peg3-Het" would end up as the same profile. Say so before the
  # run instead of letting the aggregation merge two distinct groups.
  for (col in c(sample_col, group_col, if (use_cluster) cluster_col)) {
    raw_lv <- unique(as.character(meta[[col]][keep]))
    san_lv <- gsub("_", "-", raw_lv)
    clash  <- unique(san_lv[duplicated(san_lv)])
    if (length(clash) > 0) {
      plan <- fail(paste0(
        "Column '", col, "' has labels that differ only by '_' vs '-' (",
        paste(clash, collapse = ", "), "). Seurat's identity names replace '_' with ",
        "'-', so these labels cannot be profiled as separate groups; rename them first."))
    }
  }
  plan$group_levels <- group_levels
  if (length(group_levels) < 2) {
    return(fail(paste0("The condition column '", group_col, "' has fewer than two levels.")))
  }

  tab <- as.data.frame(table(sample = sm[keep], group = gp[keep], cluster = cl[keep]),
                       stringsAsFactors = FALSE)
  names(tab)[names(tab) == "Freq"] <- "n_cells"
  tab <- tab[tab$n_cells > 0, , drop = FALSE]

  spg <- tapply(tab$sample, tab$group, function(x) length(unique(x)))
  spg <- data.frame(group = names(spg), n_samples = as.integer(spg), stringsAsFactors = FALSE)
  plan$samples_per_group <- spg[match(group_levels, spg$group), , drop = FALSE]

  # A condition with a single sample cannot be tested (no within-group variance),
  # so it is reported and skipped rather than blocking the whole run.
  thin <- plan$samples_per_group$group[
    is.na(plan$samples_per_group$n_samples) | plan$samples_per_group$n_samples < 2]
  if (length(thin) > 0) {
    plan$notes <- c(plan$notes, paste0(
      "Group(s) ", paste(thin, collapse = ", "), " have fewer than 2 biological samples ",
      "and are not tested. Add samples, or use the cell-level tests on the other tabs."))
  }
  testable_levels <- group_levels[!group_levels %in% thin]
  if (length(testable_levels) < 2) {
    return(fail(paste0(
      "Fewer than two condition levels have at least 2 biological samples. ",
      "The sample is the unit of testing, so two samples per group are required.")))
  }
  if (identical(test, "DESeq2") && !isTRUE(has_counts)) {
    plan <- fail(paste0(
      "DESeq2 needs raw counts, but this assay has no 'counts' layer. ",
      "Choose an assay that carries counts, or switch the test to wilcox/t."))
  }
  if (identical(test, "DESeq2") && !pkg_installed("DESeq2")) {
    plan <- fail(paste0(
      "Package 'DESeq2' is not installed. Install it from Bioconductor, ",
      "or switch the test to wilcox/t."))
  }

  min_cells <- suppressWarnings(as.integer(min_cells))
  if (is.na(min_cells) || min_cells < 1) min_cells <- 1L
  profiles <- tab[tab$n_cells >= min_cells, , drop = FALSE]
  dropped  <- tab[tab$n_cells <  min_cells, , drop = FALSE]
  plan$profiles <- profiles
  plan$dropped  <- dropped
  if (nrow(dropped) > 0) {
    plan$notes <- c(plan$notes, paste0(
      nrow(dropped), " sample x group combination(s) have fewer than ", min_cells,
      " cells and are not profiled (largest omitted: ", max(dropped$n_cells), " cells)."))
  }
  if (nrow(profiles) == 0) {
    return(fail(paste0(
      "No sample x group combination has at least ", min_cells,
      " cells. Lower the minimum cells per profile, or check the sample column.")))
  }

  # Which conditions to compare: all pairs, or everything against one reference.
  pairs <- if (!is.null(reference) && nzchar(reference) && !identical(reference, "__all__") &&
               reference %in% testable_levels) {
    data.frame(case = setdiff(testable_levels, reference), control = reference,
               stringsAsFactors = FALSE)
  } else {
    cmb <- utils::combn(testable_levels, 2)
    data.frame(case = cmb[1, ], control = cmb[2, ], stringsAsFactors = FALSE)
  }

  rows <- list()
  skipped <- character(0)
  for (k in unique(profiles$cluster)) {
    sub <- profiles[profiles$cluster == k, , drop = FALSE]
    for (i in seq_len(nrow(pairs))) {
      a <- pairs$case[i]; b <- pairs$control[i]
      sa <- sub[sub$group == a, , drop = FALSE]
      sb <- sub[sub$group == b, , drop = FALSE]
      if (nrow(sa) >= 2 && nrow(sb) >= 2) {
        rows[[length(rows) + 1L]] <- data.frame(
          cluster = k, case = a, control = b,
          n_cells_case = sum(sa$n_cells), n_cells_control = sum(sb$n_cells),
          n_sample_case = nrow(sa), n_sample_control = nrow(sb),
          stringsAsFactors = FALSE)
      } else {
        skipped <- c(skipped, paste0(a, " vs ", b, if (nzchar(k)) paste0(" in ", k)))
      }
    }
  }
  if (length(skipped) > 0) {
    plan$notes <- c(plan$notes, paste0(
      "Skipped ", length(skipped), " comparison(s) without 2 profiled samples on both sides: ",
      paste(utils::head(skipped, 5), collapse = "; "),
      if (length(skipped) > 5) " ..." else ""))
  }
  if (length(rows) == 0) {
    return(fail(paste0(
      "No comparison has at least two profiled samples per group. ",
      "Raise the number of samples, or lower the minimum cells per profile.")))
  }

  plan$comparisons <- do.call(rbind, rows)
  plan$comparisons$label <- paste0(plan$comparisons$case, " vs ", plan$comparisons$control,
                                   if (use_cluster) paste0("  [", plan$comparisons$cluster, "]") else "")
  plan$ok <- length(plan$blockers) == 0
  plan
}


# Sum counts into one profile per sample x condition x cell group and return a
# Seurat object whose "cells" are those profiles. Idents are "<condition> | <group>"
# so one comparison addresses every sample of a condition at once.
pseudobulk_build <- function(obj, assay, sample_col, group_col, cluster_col = NULL,
                             covariate_col = NULL, min_cells = 1, verbose = FALSE,
                             cluster_only = NULL) {
  use_cluster <- !is.null(cluster_col) && nzchar(cluster_col)
  use_cov     <- !is.null(covariate_col) && nzchar(covariate_col)
  # Profiles built from a handful of cells are not sample-level replicates, so
  # the same threshold the plan uses also drops them here. Without this the
  # minimum only affected the plan and every profile entered the test.
  min_cells <- suppressWarnings(as.integer(min_cells))
  if (is.na(min_cells) || min_cells < 1) min_cells <- 1L
  meta <- obj@meta.data
  # AggregateExpression() rebuilds the object, and orig.ident on the result is the
  # joined profile name - so the sample column has to travel under a temporary
  # name, otherwise the per-sample values are lost.
  work <- obj
  tmp_sample <- ".se_pb_sample"
  work[[tmp_sample]] <- as.character(obj[[sample_col]][[1]])
  group_by <- c(tmp_sample, group_col, if (use_cluster) cluster_col)
  pb <- Seurat::AggregateExpression(object = work, assays = assay, group.by = group_by,
                                    return.seurat = TRUE, verbose = verbose)
  keys <- colnames(pb)
  pb[["pb_sample"]]  <- stats::setNames(as.character(pb[[tmp_sample]][[1]]), keys)
  pb[[tmp_sample]] <- NULL
  pb[["pb_group"]]   <- stats::setNames(as.character(pb[[group_col]][[1]]), keys)
  pb[["pb_cluster"]] <- if (use_cluster) {
    stats::setNames(as.character(pb[[cluster_col]][[1]]), keys)
  } else {
    stats::setNames(rep("All cells", length(keys)), keys)
  }
  # Seurat labels each profile through CreateCategoryMatrix(), which rewrites
  # every "_" in the grouping values to "-" (identity names may not contain
  # underscores). A condition stored as "Peg3_Het" therefore reaches the
  # pseudobulk metadata as "Peg3-Het", and a lookup built from the raw metadata
  # values misses it - the 3-D table subscript then stops with "subscript out of
  # bounds". Both sides of every lookup below use pb_key(), so they always agree.
  pb_key <- function(x) gsub("_", "-", as.character(x))
  # A covariate must be a property of the sample (one value per sample), so it is
  # looked up by sample rather than by profile.
  if (use_cov) {
    map <- tapply(as.character(meta[[covariate_col]]), pb_key(meta[[sample_col]]),
                  function(x) unique(x)[1])
    pb[["pb_cov"]] <- stats::setNames(
      as.character(map[pb_key(pb[["pb_sample"]][[1]])]), keys)
  }
  pb[["pb_id"]] <- stats::setNames(
    paste(pb[["pb_group"]][[1]], pb[["pb_cluster"]][[1]], sep = " | "), keys)
  Seurat::Idents(pb) <- "pb_id"
  if (min_cells > 1) {
    # Count cells per profile through one string key: a named vector returns NA
    # for an entry it does not hold, whereas character subscripting of a
    # multi-dimensional table raises an error instead of reporting the mismatch.
    cell_key <- paste(pb_key(meta[[sample_col]]),
                      pb_key(meta[[group_col]]),
                      if (use_cluster) pb_key(meta[[cluster_col]]) else "All cells",
                      sep = "\r")
    n_by_key <- table(cell_key)
    prof_key <- paste(pb[["pb_sample"]][[1]], pb[["pb_group"]][[1]],
                      pb[["pb_cluster"]][[1]], sep = "\r")
    n_cells <- as.integer(n_by_key[prof_key])
    n_cells[is.na(n_cells)] <- 0L
    keep_prof <- keys[n_cells >= min_cells]
    if (length(keep_prof) == 0) {
      stop(paste0("No profile has at least ", min_cells,
                  " cells. Lower the minimum cells per profile."), call. = FALSE)
    }
    if (length(keep_prof) < length(keys)) {
      pb <- pb[, keep_prof]
    }
  }
  # One cell group only: every other group's profiles are dropped after the
  # minimum-cell filter, so the object handed to the test holds just that group.
  if (!is.null(cluster_only) && nzchar(cluster_only)) {
    keep_cl <- as.character(pb[["pb_cluster"]][[1]]) == cluster_only
    if (!any(keep_cl)) {
      stop(paste0("Cell group '", cluster_only, "' has no profile in this object."),
           call. = FALSE)
    }
    if (!all(keep_cl)) pb <- pb[, keep_cl]
  }
  pb
}


# One sample-level comparison. Returns a data.frame with a `gene` column in
# front. Thresholds default to 0 because a pseudobulk "cell" is a sample, so the
# usual per-cell percentages are not on the same scale.
# Resolve the identity level that actually exists on the pseudobulk object.
# AggregateExpression()/Idents<- sanitise identity names (underscores become
# dashes), so a group such as "Peg3_Het" can come back as "Peg3-Het"; matching
# the raw metadata value would silently fail on such datasets.
pseudobulk_ident <- function(pb, group, cluster = NULL) {
  want <- paste(group, if (is.null(cluster) || is.na(cluster)) "All cells" else cluster, sep = " | ")
  lv <- levels(Seurat::Idents(pb))
  if (want %in% lv) return(want)
  alt <- gsub("_", "-", want)
  if (alt %in% lv) return(alt)
  norm <- function(x) tolower(gsub("[^a-z0-9]", "", x))
  hit <- lv[norm(lv) == norm(want)]
  if (length(hit) == 1) return(hit)
  stop(sprintf("No pseudobulk profile matches '%s' (available: %s).",
               want, paste(utils::head(lv, 5), collapse = ", ")), call. = FALSE)
}


# One sample-level comparison. Returns a data.frame with a `gene` column in
# front. Thresholds default to 0 because a pseudobulk "cell" is a sample, so the
# usual per-cell percentages are not on the same scale.
pseudobulk_test <- function(pb, case, control, cluster = NULL, test = "DESeq2",
                            logfc = 0, min_pct = 0, min_diff_pct = 0) {
  id_case <- pseudobulk_ident(pb, case, cluster)
  id_ctrl <- pseudobulk_ident(pb, control, cluster)
  res <- Seurat::FindMarkers(pb, ident.1 = id_case, ident.2 = id_ctrl,
                             test.use = test, logfc.threshold = logfc,
                             min.pct = min_pct, min.diff.pct = min_diff_pct,
                             verbose = FALSE)
  res <- as.data.frame(res, stringsAsFactors = FALSE)
  res$gene <- rownames(res)
  rownames(res) <- NULL
  res[, c("gene", setdiff(names(res), "gene")), drop = FALSE]
}

# A covariate must be constant within a sample: only then can it be attached to
# the sample-level profiles.
pseudobulk_covariate_check <- function(meta, sample_col, covariate_col) {
  if (is.null(meta) || is.null(covariate_col) || !nzchar(covariate_col) ||
      !covariate_col %in% names(meta)) {
    return(list(ok = TRUE, msg = NULL))
  }
  per <- tapply(as.character(meta[[covariate_col]]), as.character(meta[[sample_col]]),
                function(x) length(unique(x[!is.na(x)])))
  bad <- names(per)[per > 1]
  if (length(bad) > 0) {
    return(list(ok = FALSE, msg = paste0(
      "Covariate '", covariate_col, "' varies within sample(s) ",
      paste(utils::head(bad, 3), collapse = ", "),
      ". Only sample-level variables (batch, organ, sex, ...) can be used as a covariate.")))
  }
  list(ok = TRUE, msg = NULL)
}


# DESeq2 with a covariate. FindMarkers() only accepts a test name, so the model
# is fitted directly; the returned columns match pseudobulk_test().
pseudobulk_test_covariate <- function(pb, case, control, cluster = NULL,
                                      covariate = NULL, logfc = 0, min_pct = 0,
                                      min_diff_pct = 0, condition_label = "condition") {
  if (!pkg_installed("DESeq2")) stop("Package 'DESeq2' is not installed.", call. = FALSE)
  # Name that stands for the condition term in user-facing messages.
  cond_lb <- condition_label
  if (is.null(cond_lb) || length(cond_lb) == 0 || is.na(cond_lb) || !nzchar(cond_lb)) {
    cond_lb <- "condition"
  }
  id_case <- pseudobulk_ident(pb, case, cluster)
  id_ctrl <- pseudobulk_ident(pb, control, cluster)
  ids  <- as.character(Seurat::Idents(pb))
  keep <- ids %in% c(id_case, id_ctrl)
  if (sum(ids == id_case) < 2 || sum(ids == id_ctrl) < 2) {
    stop("Each side of the comparison needs at least two profiles.", call. = FALSE)
  }
  assay  <- Seurat::DefaultAssay(pb)
  counts <- round(SeuratObject::LayerData(pb, assay = assay, layer = "counts")[, keep, drop = FALSE])
  grp  <- factor(ifelse(ids[keep] == id_case, "case", "control"), levels = c("control", "case"))
  coldata <- data.frame(group = grp, row.names = colnames(counts))
  df_res <- NA_integer_
  form <- ~ group
  if (!is.null(covariate) && nzchar(covariate)) {
    cov <- factor(as.character(pb[["pb_cov"]][[1]])[keep])
    if (nlevels(cov) < 2) {
      stop(paste0("Covariate '", covariate, "' has a single level in this comparison."), call. = FALSE)
    }
    if (any(table(cov, grp) == 0)) {
      stop(paste0("Covariate '", covariate,
                  "' is completely confounded with ", cond_lb, " in this comparison."), call. = FALSE)
    }
    coldata$cov <- cov
    # ~ cov + group costs one parameter per extra covariate level plus one for the
    # group; with too few profiles DESeq2 cannot estimate dispersion at all.
    n_par <- (nlevels(cov) - 1) + 2
    df_res <- nrow(coldata) - n_par
    if (nrow(coldata) - n_par < 1) {
      stop(paste0("The model ~ ", covariate, " + ", cond_lb, " needs more samples: ",
                  nrow(coldata), " profiles for ", n_par, " parameters. ",
                  "Drop the covariate, or add samples per condition."), call. = FALSE)
    }
    form <- ~ cov + group
  }
  keep_gene <- Matrix::rowSums(counts) > 0
  counts <- counts[keep_gene, , drop = FALSE]
  if (nrow(counts) < 2) stop("No gene has counts in these profiles.", call. = FALSE)
  dds <- DESeq2::DESeqDataSetFromMatrix(countData = counts, colData = coldata, design = form)
  dds <- DESeq2::DESeq(dds, quiet = TRUE)
  res <- DESeq2::results(dds, contrast = c("group", "case", "control"))
  out <- data.frame(
    gene = rownames(res),
    p_val = res$pvalue,
    avg_log2FC = res$log2FoldChange,
    pct.1 = rowMeans(counts[, grp == "case", drop = FALSE] > 0),
    pct.2 = rowMeans(counts[, grp == "control", drop = FALSE] > 0),
    p_val_adj = res$padj,
    stringsAsFactors = FALSE)
  ok <- !is.na(out$p_val) & !is.na(out$avg_log2FC)
  if (logfc > 0) ok <- ok & abs(out$avg_log2FC) >= logfc
  if (min_pct > 0) ok <- ok & pmax(out$pct.1, out$pct.2) >= min_pct
  if (min_diff_pct > 0) ok <- ok & abs(out$pct.1 - out$pct.2) >= min_diff_pct
  out <- out[ok, , drop = FALSE]
  out <- out[order(out$p_val), , drop = FALSE]
  # Fewer than two residual degrees of freedom still runs, but the dispersion -
  # and with it every p-value - is essentially unidentifiable. Say so instead of
  # letting the table look authoritative.
  if (exists("df_res") && !is.na(df_res) && df_res < 2) {
    attr(out, "df_note") <- paste0(
      "only ", df_res, " residual degree(s) of freedom for ~ ", covariate,
      " + ", cond_lb, "; p-values from this model are unreliable. Drop the covariate, ",
      "or add samples per condition.")
  }
  out
}
# Remove the scale.data layer from every assay, used by the "Export Data" page
# to produce a much smaller file when scaled data is not needed downstream.
# Failures are ignored per assay: an untouched assay only makes the file bigger,
# it never corrupts the export.
drop_scale_data <- function(obj) {
  for (assay_name in Seurat::Assays(obj)) {
    obj[[assay_name]] <- tryCatch({
      assay <- obj[[assay_name]]
      if (inherits(assay, "Assay5")) {
        layers <- tryCatch(SeuratObject::Layers(assay),
                           error = function(e) character(0))
        if ("scale.data" %in% layers) {
          assay@layers[["scale.data"]] <- NULL
        }
      } else if (is(assay, "Assay")) {
        assay@scale.data <- matrix(numeric(0), nrow = 0, ncol = 0)
      }
      assay
    }, error = function(e) obj[[assay_name]])
  }
  obj
}

# Saved custom colours for one cluster column (named: level -> hex), or NULL.
get_cluster_color_map <- function(data, col) {
  if (is.null(col) || is.null(data$cluster_colors)) return(NULL)
  map <- data$cluster_colors[[col]]
  if (is.null(map) || length(map) == 0) return(NULL)
  map
}

# Expand a partial colour map to every level. Groups without a custom colour
# keep the default ggplot hue colour for their position, so partial palettes
# look exactly like the default plot for the untouched groups. The result is
# ordered like `levels`.
complete_cluster_colors <- function(map, levels) {
  n <- length(levels)
  if (n == 0) return(character(0))
  defaults <- scales::hue_pal()(n)
  names(defaults) <- levels
  if (!is.null(map) && length(map) > 0) {
    hit <- intersect(names(map), levels)
    if (length(hit) > 0) defaults[hit] <- unname(map[hit])
  }
  defaults
}

# TRUE for "#RRGGBB" or "#RRGGBBAA".
is_hex_color <- function(x) {
  grepl("^#([0-9A-Fa-f]{6}|[0-9A-Fa-f]{8})$", x)
}

# NULL / non-finite / non-positive safe numeric accessor for plot dimensions.
num_or <- function(x, default) {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) || !is.finite(x) || x <= 0) {
    default
  } else {
    x
  }
}

# Keep the last rendered plot plus the exact pixel size it was drawn at, so the
# download handler can write the PDF on demand instead of every render paying
# for a second full plot build (ggsave re-runs the whole ggplot build).
store_plot <- function(cache, key, plot, width, height) {
  cache[[key]] <- list(plot = plot, width = width, height = height)
  invisible(NULL)
}

# Write a cached ggplot to `file`. Returns FALSE when nothing has been rendered
# yet, which mirrors the previous "no file to copy" behaviour.
#
# ggsave lays the plot out at the page size it is given, so dpi decides whether
# the page or the content matches the browser:
#   dpi = 72  -> page is W/72 in: same text/point proportions as the on-screen
#                plot (Shiny renders at 72 dpi), page 1.33x the screen size.
#   dpi = 96  -> page is W/96 in: same page size as the screen, but text and
#                points look 1.33x larger relative to the figure.
# The mismatch is inherent (72 dpi device shown on a 96 dpi screen); the option
# lets the user pick which side to match. Default: content, i.e. dpi = 72.
save_cached_plot <- function(cache, key, file, dpi = getOption("SeuratExplorerPdfDpi", 72)) {
  cached <- cache[[key]]
  if (is.null(cached) || is.null(cached$plot)) {
    return(FALSE)
  }
  ggplot2::ggsave(file, cached$plot,
                  width = num_or(cached$width, 800),
                  height = num_or(cached$height, 720),
                  units = "px", dpi = dpi, limitsize = FALSE)
  TRUE
}


#' Compute the padded axis range for the minimal arrow-axis styles
#'
#' @description Starts from Seurat FeaturePlot's axis limits
#'   (`c(floor(min), ceiling(max))` of the full embedding) and pads each side
#'   by `pad` of the resulting span, mirroring ggplot2's default 5% expansion
#'   used by Seurat DimPlot. The padded range is used for the arrow geometry
#'   and for the panel scale limits so the arrows sit slightly outside the
#'   plotted cells instead of touching the outermost points.
#'
#' @param x,y Numeric vectors with the full-embedding coordinates of all cells
#'   (never a single split subset, so all panels share the same range).
#' @param pad Fraction of the floored/ceiled span added on each side (0.05).
#' @return For a single vector, a numeric vector of length 2; when both `x` and
#'   `y` are given, a list with elements `x` and `y`.
#' @noRd
arrowAxisRange <- function(x, y = NULL, pad = 0.05) {
  one <- function(v) {
    r <- range(v, na.rm = TRUE)
    if (!all(is.finite(r))) return(c(NA_real_, NA_real_))
    r <- c(floor(r[1]), ceiling(r[2]))
    span <- diff(r)
    c(r[1] - pad * span, r[2] + pad * span)
  }
  if (is.null(y)) return(one(x))
  list(x = one(x), y = one(y))
}

#' Add the minimal arrow-axis look to a DimPlot (plot style "arrows")
#'
#' @description
#' Replaces the standard axes of a `Seurat::DimPlot()` ggplot with a
#' `theme_void()` panel carrying two arrow segments (and their axis labels)
#' in the bottom-left corner, drawn in data coordinates. The arrow length is
#' a fraction of the axis range of the plotted data.
#'
#' @param p A `ggplot` object returned by
#'   `Seurat::DimPlot(..., combine = FALSE)[[1]]`.
#' @param axis_labels Character vector of length 2 with the axis labels
#'   (e.g. `c("UMAP 1", "UMAP 2")`).
#' @param split_var Optional column name of the split (facet) variable. When
#'   given, the arrows are attached to the panel levels selected through
#'   `split_levels` / `all_panels`.
#' @param split_levels Levels of the split variable, in plotting order.
#' @param arrow_frac Length of each arrow as a fraction of that axis' range
#'   (0.382 = 1 - 0.618, the default).
#' @param line_width,head_size Arrow line width and head length (cm).
#' @param text_size Font size of the axis labels (ggplot2 `size` units).
#' @param show_labels Logical; print the axis labels next to the arrows.
#' @param all_panels Logical; draw the arrows on every split panel instead
#'   of only on the first one.
#' @param strip_size Font size of the facet strip titles.
#' @param x_range,y_range Optional numeric vectors of length 2 overriding the
#'   x / y range used for the arrow geometry (defaults to the range of the
#'   plotted data). Both arrow-axis styles pass the padded global range from
#'   `arrowAxisRange()` (floor/ceil of the full embedding plus 5% of the span
#'   on each side), computed from all cells so every split panel shares it.
#' @param title_size Optional font size for a centred bold plot title. When
#'   NULL the title is left untouched (DimPlot hides it in the arrows style;
#'   FeaturePlot keeps the gene / split-level titles and passes a size).
#' @param draw_arrows When FALSE only the theme (and title styling) is applied,
#'   without the arrow layers (used for the non-first FeaturePlot panels).
#' @return The `ggplot` object with the arrow-axis theme and layers added.
#' @import ggplot2
#' @noRd
dimPlotArrowAxes <- function(p,
                             axis_labels,
                             split_var = NULL,
                             split_levels = NULL,
                             arrow_frac = 0.382,
                             line_width = 0.6,
                             head_size = 0.3,
                             text_size = 4,
                             show_labels = TRUE,
                             all_panels = FALSE,
                             strip_size = 14,
                             x_range = NULL,
                             y_range = NULL,
                             title_size = NULL,
                             draw_arrows = TRUE) {
  xr <- if (is.null(x_range)) range(p$data[[1]], na.rm = TRUE) else x_range
  yr <- if (is.null(y_range)) range(p$data[[2]], na.rm = TRUE) else y_range
  x_len <- diff(xr) * arrow_frac
  y_len <- diff(yr) * arrow_frac

  th_args <- list(
    strip.text = ggplot2::element_text(
      face = "bold", size = strip_size,
      margin = ggplot2::margin(b = 10)
    ),
    panel.spacing = grid::unit(1, "lines"),
    plot.margin = ggplot2::margin(15, 15, 25, 25)
  )
  if (!is.null(title_size)) {
    th_args$plot.title <- ggplot2::element_text(
      hjust = 0.5, face = "bold", size = title_size,
      margin = ggplot2::margin(b = 8)
    )
  }
  p <- p + ggplot2::theme_void() + do.call(ggplot2::theme, th_args)

  if (!isTRUE(draw_arrows)) {
    return(p)
  }

  # Degenerate embedding (all cells on one spot): keep the theme, skip arrows.
  if (!is.finite(x_len) || !is.finite(y_len) || x_len <= 0 || y_len <= 0) {
    return(p + ggplot2::coord_cartesian(clip = "off"))
  }

  seg <- data.frame(
    x = c(xr[1], xr[1]),
    xend = c(xr[1] + x_len, xr[1]),
    y = c(yr[1], yr[1]),
    yend = c(yr[1], yr[1] + y_len)
  )
  lab <- data.frame(
    x = c(xr[1] + x_len / 2, xr[1] - 0.15 * x_len),
    y = c(yr[1] - 0.15 * y_len, yr[1] + y_len / 2),
    label = as.character(axis_labels)[1:2],
    angle = c(0, 90),
    stringsAsFactors = FALSE
  )

  if (!is.null(split_var) && length(split_levels) > 0) {
    panel_levels <- if (isTRUE(all_panels)) split_levels else split_levels[1]
    seg <- do.call(rbind, lapply(panel_levels, function(lv) {
      d <- seg
      d[[split_var]] <- factor(lv, levels = split_levels)
      d
    }))
    lab <- do.call(rbind, lapply(panel_levels, function(lv) {
      d <- lab
      d[[split_var]] <- factor(lv, levels = split_levels)
      d
    }))
    rownames(seg) <- NULL
    rownames(lab) <- NULL
  }

  p <- p + ggplot2::geom_segment(
    data = seg,
    ggplot2::aes(x = .data[["x"]], xend = .data[["xend"]],
                 y = .data[["y"]], yend = .data[["yend"]]),
    inherit.aes = FALSE,
    arrow = grid::arrow(length = grid::unit(head_size, "cm"), type = "closed"),
    linewidth = line_width
  )
  if (isTRUE(show_labels)) {
    p <- p + ggplot2::geom_text(
      data = lab,
      ggplot2::aes(x = .data[["x"]], y = .data[["y"]],
                   label = .data[["label"]], angle = .data[["angle"]]),
      inherit.aes = FALSE,
      size = text_size
    )
  }
  p + ggplot2::coord_cartesian(clip = "off")
}


# create_resizable_plot_ui is a function created by Claude code
#' Create a collapsible parameter group for Plot Settings
#'
#' @description
#' Creates a styled, collapsible parameter group for the Plot Settings sidebar.
#' Clicking the header toggles visibility of the content area.
#' The group preserves the existing color-coded left border styling.
#'
#' @param id A unique identifier for the collapse target (rendered as the
#'   `<details>` element ID so the card can be addressed from the client).
#' @param title Character string for the group header title.
#' @param icon_name Character string passed to `shiny::icon()`.
#' @param color Hex color string for the left border and title accent. Default: "#3b82f6".
#' @param subtitle Optional one-line explanation shown under the group header.
#' @param ... UI elements to place inside the collapsible content area. Pass
#'   them unnamed, after the named arguments.
#' @param collapse_all Logical. When `TRUE`, the card gets a compact icon
#'   button in its header row (between the title and the chevron) that folds
#'   every `param_subgroup()` inside it, and expands them again when they are
#'   all folded. Sub-menus still start expanded, so the button opens as
#'   "Collapse all". Default: `FALSE`. Declared after `...` on purpose: it can
#'   only be passed by its full name, so it can never capture an unnamed child
#'   element positionally.
#'
#' @import shiny
#' @return A `shiny.tag` div representing the collapsible parameter group.
#' @export
# NOTE: collapse_all must stay AFTER `...`. Callers pass the card content as
# unnamed arguments after the named ones; a formal declared before `...` would
# be filled positionally by the first unnamed child (R matches unnamed
# arguments against every leftover formal), swallowing that control. Arguments
# after `...` can only be matched by their exact name.
param_group_collapse <- function(id, title, icon_name, color = "#3b82f6", subtitle = NULL, ..., collapse_all = FALSE) {
  # Keep the accent border, but use an AA-contrast text tone on the pale panel.
  text_color <- switch(
    tolower(color),
    "#3b82f6" = "#1D4ED8",
    "#10b981" = "#047857",
    "#f59e0b" = "#B45309",
    "#ec4899" = "#BE185D",
    "#8b5cf6" = "#6D28D9",
    color
  )
  # Pre-compute style strings
  border_css <- sprintf("background: #f8f9fa; border: 1px solid %s; border-left: 4px solid %s; padding: 12px; border-radius: 6px; margin-bottom: 15px;", color, color)
  summary_css <- sprintf("list-style: none; cursor: pointer; display: flex; align-items: center; justify-content: space-between; color: %s;", text_color)
  title_css <- sprintf("color: %s; font-size: 14px; font-weight: 600;", text_color)

  details_args <- list(
    id = id,
    open = "open",
    style = border_css,
    tags$summary(
      class = "param-group-summary",
      style = summary_css,
      tags$span(
        style = "display: flex; align-items: center; gap: 8px;",
        icon(icon_name),
        tags$span(title, style = title_css)
      ),
      # Header tools on the right: the optional "Collapse all" button sits
      # between the title and the chevron.
      tags$span(
        class = "param-group-tools",
        style = "display: inline-flex; align-items: center; gap: 6px;",
        if (isTRUE(collapse_all)) {
          param_collapse_all_button(id, text_color)
        },
        tags$span(
          class = "param-group-chevron",
          icon("chevron-down"),
          style = "transition: transform 0.18s ease; display: inline-block;"
        )
      )
    ),
    tags$div(
      style = "margin-top: 10px;",
      if (!is.null(subtitle)) {
        tags$p(subtitle, style = "font-size: 12px; line-height: 1.5; color: #5C636A; margin: 0 0 10px 0;")
      },
      ...
    )
  )
  do.call(tags$details, details_args)
}

# Icon-only "Collapse all" / "Expand all" button rendered by
# param_group_collapse(collapse_all = TRUE) inside the card's <summary>,
# between the title and the chevron. The id of the card travels in
# data-se-collapse-all; the handler installed by explorer_global_scripts()
# cancels the click (so the card itself does not fold), toggles the `open`
# attribute of every details.param-subgroup inside that card and keeps the
# icon (CSS swap on [data-state]) and the tooltip / aria-label in sync.
# Nothing is sent to the Shiny server, so folding the sub-menus never
# invalidates an input or re-renders a plot.
param_collapse_all_button <- function(target_id, text_color = "#1D4ED8") {
  tags$button(
    type = "button",
    class = "se-collapse-all",
    style = sprintf("color: %s;", text_color),
    `data-se-collapse-all` = target_id,
    `data-state` = "expanded",
    title = "Collapse all sub-menus",
    `aria-label` = "Collapse all sub-menus",
    tags$span(class = "se-ca-icon se-ca-icon-collapse", icon("angles-up")),
    tags$span(class = "se-ca-icon se-ca-icon-expand", icon("angles-down"))
  )
}

# Collapsible sub-group used inside a param_group_collapse() card (e.g. "Bars",
# "Legend", "Canvas"): a <details open> whose <summary> is a small uppercase
# sub-heading with a chevron, so every group of controls can be folded away
# while it is expanded by default.
param_subgroup <- function(title, ...) {
  tags$details(
    open = "open",
    class = "param-subgroup",
    style = "margin: 12px 0 0 0;",
    tags$summary(
      style = paste0("list-style: none; cursor: pointer; display: flex; ",
                     "align-items: center; justify-content: space-between; ",
                     "min-height: 0; padding: 8px 0 4px 0; ",
                     "border-top: 1px solid #e5e7eb; ",
                     "font-size: 11px; font-weight: 600; letter-spacing: 0.04em; ",
                     "text-transform: uppercase; color: #6b7280;"),
      tags$span(title),
      tags$span(
        class = "param-group-chevron",
        icon("chevron-down"),
        style = "transition: transform 0.18s ease; display: inline-block; font-size: 10px;"
      )
    ),
    tags$div(style = "margin-top: 4px;", ...)
  )
}

create_resizable_plot_ui <- function(plot_id, initial_width = 800, initial_height = 720) {
  div(
    id = paste0(plot_id, "_wrapper"),
    style = "
        background-color: #f8f9fa;
        /* One hairline dashed edge marks the resize area; a 2px dashes read
           as a second frame around the plot. */
        border: 1px dashed #cbd5e1;
        border-radius: 8px;
        padding: 20px;
        position: relative;
        max-width: 100%;
        /* A fixed-width plot (800 px by default) must scroll inside its box
           instead of widening the page on a narrow screen. The resize handles
           sit within the 20 px padding, so they are not clipped. */
        overflow: auto;
      ",
    shinyjqui::jqui_resizable(
      div(
        id = paste0(plot_id, "_inner"),
        style = paste0("
            width: ", initial_width, "px;
            height: ", initial_height, "px;
            overflow: hidden;
            position: relative;
          "),
        plotOutput(plot_id, width = "100%", height = "100%")
      ),
      options = list(
        minWidth = 100,
        maxWidth = 2000,
        minHeight = 100,
        maxHeight = 6000,
        handles = "s, e, se"  # Only enable south, east, and south-east handles
      )
    ),
    # Add visual indicators for the resizable handle
    tags$style(HTML(paste0("
        /* Ensure resizable container works properly */
        #", plot_id, "_inner.ui-resizable {
          position: relative !important;
        }

        /* Base handle styles - always visible */
        .ui-resizable-handle {
          position: absolute;
          z-index: 9999 !important;
          font-size: 0.1px;
          display: block;
        }

        /* Bottom edge handle */
        .ui-resizable-s {
          height: 20px !important;
          bottom: -10px !important;
          left: 0 !important;
          width: 100% !important;
          cursor: s-resize;
          background: rgba(0, 123, 255, 0.1) !important;
          border-bottom: 4px solid #007bff !important;
        }

        .ui-resizable-s:hover {
          background: rgba(0, 123, 255, 0.2) !important;
          border-bottom: 5px solid #0056b3 !important;
        }

        /* Right edge handle */
        .ui-resizable-e {
          width: 20px !important;
          right: -10px !important;
          top: 0 !important;
          height: 100% !important;
          cursor: e-resize;
          background: rgba(0, 123, 255, 0.1) !important;
          border-right: 4px solid #007bff !important;
        }

        .ui-resizable-e:hover {
          background: rgba(0, 123, 255, 0.2) !important;
          border-right: 5px solid #0056b3 !important;
        }

        /* Bottom-right corner handle */
        .ui-resizable-se {
          bottom: -10px !important;
          right: -10px !important;
          width: 30px !important;
          height: 30px !important;
          cursor: se-resize;
          background: conic-gradient(from 225deg, transparent 0deg, transparent 90deg, #007bff 90deg, #007bff 180deg, transparent 180deg) !important;
          border: 3px solid #007bff !important;
          border-radius: 4px !important;
        }

        .ui-resizable-se:hover {
          background: conic-gradient(from 225deg, transparent 0deg, transparent 90deg, #0056b3 90deg, #0056b3 180deg, transparent 180deg) !important;
          transform: scale(1.15);
        }

        /* Make plot canvas visible */
        #", plot_id," {
          display: block !important;
        }
      ")
      )
    ),
    # JavaScript to sync plot dimensions with the resizable container.
    # Shiny re-renders a plot whenever the element that hosts it changes size,
    # so growing that element during a drag re-runs renderPlot() on every drag
    # step no matter what the app sends. The plot element is therefore frozen
    # at its current pixel size while the handle is being dragged, and the
    # final size is applied exactly once when the mouse is released.
    tags$script(HTML(paste0("
        $(function() {
          var inner  = $('#", plot_id, "_inner');
          var plotEl = $('#", plot_id, "');
          var lastW = -1, lastH = -1;

          var applySize = function(width, height) {
            if (width === lastW && height === lastH) { return; }
            lastW = width; lastH = height;
            plotEl.css({ width: width + 'px', height: height + 'px' });
            Shiny.setInputValue('", plot_id, "_width', width, {priority: 'event'});
            Shiny.setInputValue('", plot_id, "_height', height, {priority: 'event'});
          };

          // Initial size: pin the plot element once, so its size is known.
          // Skip it when the container is not laid out yet (width/height 0),
          // otherwise the plot would be pinned to a zero-sized box.
          var initW = Math.round(inner.width()), initH = Math.round(inner.height());
          if (initW > 0 && initH > 0) {
            plotEl.css({ width: initW + 'px', height: initH + 'px' });
            lastW = initW; lastH = initH;
            Shiny.setInputValue('", plot_id, "_width', initW, {priority: 'event'});
            Shiny.setInputValue('", plot_id, "_height', initH, {priority: 'event'});
          }

          // Freeze while dragging: the box grows, the plot does not
          inner.on('resizestart', function() {
            var w = plotEl.width(), h = plotEl.height();
            if (w > 0 && h > 0) {
              plotEl.css({ width: w + 'px', height: h + 'px' });
            }
          });

          // Apply the final size once, after the handle is released
          var resizeTimer;
          inner.on('resizestop', function() {
            clearTimeout(resizeTimer);
            resizeTimer = setTimeout(function() {
              applySize(Math.round(inner.width()), Math.round(inner.height()));
            }, 50);
          });
        });
      "))
    )
  )
}


############################## Conserved markers (M2)
# Seurat::FindConservedMarkers() runs one "cluster vs the rest of the condition"
# test per condition and keeps the genes that pass in every condition. The
# helpers below cover everything that can be decided - and tested - without that
# call: which clusters can be tested at all, how the per-cluster tables are
# stitched together, and how the result is described to the user.

# Cell counts per cluster x condition, plus the clusters that can carry a test.
# A cluster needs at least `min_cells_group` cells in at least two conditions:
# Seurat skips a condition below that floor, warns "Only a single group was
# tested" when only one is left (and returns no combined p-value), and fails
# internally when none is left.
conserved_check <- function(meta, cluster_col, group_col, idents = NULL,
                            min_cells_group = 3L) {
  out <- list(ok = FALSE, blockers = character(0), notes = character(0),
              counts = NULL, clusters = NULL, testable = character(0),
              skipped = NULL)
  fail <- function(msg) {
    out$blockers <- c(out$blockers, msg)
    out$ok <- FALSE
    out
  }
  if (is.null(meta) || !is.data.frame(meta)) return(fail("No cell metadata available."))
  if (is.null(cluster_col) || !nzchar(cluster_col) || !cluster_col %in% names(meta)) {
    return(fail("Choose a cluster column."))
  }
  if (is.null(group_col) || !nzchar(group_col) || !group_col %in% names(meta)) {
    return(fail("Choose a condition column."))
  }
  if (identical(cluster_col, group_col)) {
    return(fail("The cluster and condition columns are the same; every condition would hold a single cluster."))
  }
  min_cells_group <- suppressWarnings(as.integer(min_cells_group))
  if (is.na(min_cells_group) || min_cells_group < 1) min_cells_group <- 3L
  cl <- as.character(meta[[cluster_col]])
  gp <- as.character(meta[[group_col]])
  keep <- !is.na(cl) & !is.na(gp) & nzchar(cl) & nzchar(gp)
  if (!any(keep)) return(fail("No cell carries both a cluster and a condition label."))
  lv <- sort(unique(cl[keep]))
  if (!is.null(idents) && length(idents) > 0) {
    lv <- intersect(as.character(idents), lv)
    if (length(lv) == 0) return(fail("None of the selected clusters exists in this column."))
  }
  counts <- as.data.frame(table(cluster = cl[keep], group = gp[keep]),
                           stringsAsFactors = FALSE)
  names(counts)[names(counts) == "Freq"] <- "n_cells"
  counts <- counts[counts$n_cells > 0, , drop = FALSE]
  out$counts <- counts
  groups <- sort(unique(counts$group))
  if (length(groups) < 2) {
    return(fail(paste0("The condition column '", group_col,
                       "' has fewer than two levels; conserved markers need at least two conditions.")))
  }
  per <- do.call(rbind, lapply(lv, function(k) {
    n <- counts$n_cells[counts$cluster == k]
    data.frame(cluster = k,
               n_groups = sum(n >= min_cells_group),
               n_cells = sum(n),
               stringsAsFactors = FALSE)
  }))
  per$testable <- per$n_groups >= 2
  out$clusters <- per
  out$testable <- per$cluster[per$testable]
  skipped <- per[!per$testable, , drop = FALSE]
  if (nrow(skipped) > 0) {
    out$skipped <- skipped
    out$notes <- c(out$notes, paste0(
      nrow(skipped), " cluster(s) have fewer than ", min_cells_group,
      " cells in two or more conditions and are not tested (",
      paste(utils::head(skipped$cluster, 8), collapse = ", "),
      if (nrow(skipped) > 8) ", ..." else "", ")."))
  }
  if (length(out$testable) == 0) {
    return(fail(paste0("No selected cluster has at least ", min_cells_group,
                       " cells in two conditions. Split the conditions differently, or pick other clusters.")))
  }
  out$ok <- length(out$blockers) == 0
  out
}

# Names of the conditions behind a FindConservedMarkers() table. Read from the
# column names instead of assuming an order: Seurat orders the conditions by
# cell count, not alphabetically. "minimump_p_val" also ends in "_p_val" and has
# to be excluded explicitly.
conserved_groups <- function(df) {
  if (is.null(df) || length(names(df)) == 0) return(character(0))
  cols <- setdiff(grep("_p_val$", names(df), value = TRUE), "minimump_p_val")
  sub("_p_val$", "", cols)
}

# Stitch the per-cluster results into one table. Clusters can come back with
# different condition columns (a condition Seurat skipped for that cluster), so
# the union of the columns is taken and the gaps stay NA instead of dropping the
# row - a gene conserved in the remaining conditions is still informative.
conserved_bind <- function(parts) {
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (length(parts) == 0) return(data.frame())
  add <- lapply(names(parts), function(cl) {
    df <- as.data.frame(parts[[cl]], stringsAsFactors = FALSE, check.names = FALSE)
    if (nrow(df) == 0) return(NULL)
    data.frame(gene = rownames(df), cluster = cl, df,
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  add <- add[!vapply(add, is.null, logical(1))]
  if (length(add) == 0) return(data.frame())
  cols <- unique(unlist(lapply(add, names), use.names = FALSE))
  add <- lapply(add, function(d) {
    for (miss in setdiff(cols, names(d))) d[[miss]] <- NA
    d[, cols, drop = FALSE]
  })
  out <- do.call(rbind, add)
  rownames(out) <- NULL
  ord <- if ("minimump_p_val" %in% names(out)) {
    order(out$minimump_p_val, as.character(out$cluster), na.last = TRUE)
  } else {
    order(as.character(out$cluster))
  }
  out <- out[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# One block of five statistics per condition, then the two combined columns; the
# number of rows is 5 * length(groups) + 4 and matches the table column for
# column.
conserved_column_dict <- function(groups) {
  groups <- as.character(groups)
  base <- data.frame(
    column = c("gene", "cluster"),
    label = c("Gene", "Cluster"),
    help = c("Gene symbol", "Cluster these conserved markers belong to"),
    full = c("Gene symbol.",
             "The cluster whose markers were tested separately in every condition."),
    stringsAsFactors = FALSE)
  per <- lapply(groups, function(g) {
    data.frame(
      column = c(paste0(g, "_p_val"), paste0(g, "_avg_log2FC"),
                 paste0(g, "_pct.1"), paste0(g, "_pct.2"), paste0(g, "_p_val_adj")),
      label = c(paste0("p-value (", g, ")"),
                paste0("log2 FC (", g, ")"),
                paste0("Expressing in cluster (", g, ")"),
                paste0("Expressing elsewhere (", g, ")"),
                paste0("Adj. p-value (", g, ")")),
      help = c(paste0("Cluster vs the rest of ", g),
               paste0("Average log2 fold change within ", g),
               paste0("Fractions of cluster cells expressing the gene in ", g),
               paste0("Fractions of the other cells expressing the gene in ", g),
               paste0("p-value adjusted within the ", g, " test")),
      full = c(paste0("p-value of the cluster against the remaining cells of condition ", g, "."),
               paste0("Average log2 fold change of the cluster against the remaining cells of condition ", g, "."),
               paste0("Fraction of cells in this cluster expressing the gene, within condition ", g, "."),
               paste0("Fraction of the other cells of condition ", g, " expressing the gene."),
               paste0("p-value adjusted within the ", g, " test; it is not corrected across conditions or genes.")),
      stringsAsFactors = FALSE)
  })
  combined <- data.frame(
    column = c("max_pval", "minimump_p_val"),
    label = c("Worst condition p-value", "Combined p-value"),
    help = c("Largest of the per-condition p-values",
             "metap::minimump combination across conditions"),
    full = c("The weakest of the per-condition p-values: a marker that is only significant in one condition still has to pass here.",
             "Combined per-condition p-value computed by metap::minimump (minimum p-value times the number of conditions). It is a combination across conditions, not an FDR correction across genes."),
    stringsAsFactors = FALSE)
  do.call(rbind, c(list(base), per, list(combined)))
}

# Display view for designs with many conditions: per gene, keep the statistics of
# the condition with the largest log2 fold change, plus the two combined columns.
conserved_summary_table <- function(df, groups) {
  if (is.null(df) || nrow(df) == 0) return(df)
  groups <- as.character(groups)
  fc_cols <- paste0(groups, "_avg_log2FC")
  fc_cols <- fc_cols[fc_cols %in% names(df)]
  if (length(fc_cols) == 0) return(df)
  # map back through the columns that actually exist: a cluster can miss a
  # condition that Seurat skipped, so `groups` may be longer than `fc_cols`.
  fc_groups <- sub("_avg_log2FC$", "", fc_cols)
  fc <- as.matrix(df[, fc_cols, drop = FALSE])
  # max.col() has no na.rm in this R version, and a row can be all-NA when a
  # cluster only has statistics for a skipped condition.
  best <- vapply(seq_len(nrow(df)), function(i) {
    vals <- fc[i, ]
    if (all(is.na(vals))) return(NA_character_)
    idx <- which.max(replace(vals, is.na(vals), -Inf))
    fc_groups[idx]
  }, character(1))
  out <- data.frame(gene = as.character(df$gene),
                    cluster = as.character(df$cluster),
                    best_group = best,
                    stringsAsFactors = FALSE)
  pick <- function(suffix) {
    vapply(seq_len(nrow(df)), function(i) {
      col <- paste0(best[i], suffix)
      if (!col %in% names(df)) return(NA_real_)
      as.numeric(df[[col]][i])
    }, numeric(1))
  }
  out$best_p_val <- pick("_p_val")
  out$best_avg_log2FC <- pick("_avg_log2FC")
  out$best_pct.1 <- pick("_pct.1")
  out$best_pct.2 <- pick("_pct.2")
  out$best_p_val_adj <- pick("_p_val_adj")
  if ("max_pval" %in% names(df)) out$max_pval <- df$max_pval
  if ("minimump_p_val" %in% names(df)) out$minimump_p_val <- df$minimump_p_val
  out
}

# Column dictionary for the "summary only" view (10 columns).
conserved_summary_column_dict <- function() {
  data.frame(
    column = c("gene", "cluster", "best_group", "best_p_val", "best_avg_log2FC",
               "best_pct.1", "best_pct.2", "best_p_val_adj", "max_pval", "minimump_p_val"),
    label = c("Gene", "Cluster", "Condition shown", "p-value (best condition)",
              "log2 FC (best condition)", "Expressing in cluster (best condition)",
              "Expressing elsewhere (best condition)", "Adj. p-value (best condition)",
              "Worst condition p-value", "Combined p-value"),
    help = c("Gene symbol", "Cluster these conserved markers belong to",
             "Condition with the largest log2 fold change for this gene",
             "p-value in that condition", "Average log2 fold change in that condition",
             "Fraction of cluster cells expressing the gene in that condition",
             "Fraction of the other cells expressing the gene in that condition",
             "Adjusted p-value in that condition",
             "Largest of all per-condition p-values",
             "metap::minimump combination across conditions"),
    full = c("Gene symbol.",
             "The cluster whose markers were tested separately in every condition.",
             "Condition whose statistics are shown; the other conditions are still tested and exported in the full table.",
             "p-value of the cluster against the remaining cells of the shown condition.",
             "Average log2 fold change in the shown condition.",
             "Fraction of cells in this cluster expressing the gene in the shown condition.",
             "Fraction of the other cells of the shown condition expressing the gene.",
             "p-value adjusted within the shown condition's test; not corrected across conditions.",
             "The weakest per-condition p-value across all conditions.",
             "metap::minimump combination; a combination across conditions, not an FDR correction across genes."),
    stringsAsFactors = FALSE)
}

# The one-line parameter echo shown above every run button of Find Markers or
# DEGs. Kept in a single helper so the four panels cannot drift apart in wording,
# markup or placement.
# What each DE test actually fits. The Test use dropdown, its one-line summary,
# the comparison table and the covariate gate all read from this one place, so
# the text and the behaviour cannot drift apart.
deg_test_catalog <- function() {
  data.frame(
    test = c("wilcox", "wilcox_limma", "t", "negbinom", "poisson", "LR", "MAST", "DESeq2"),
    model = c(
      "Wilcoxon rank-sum on log-normalised expression",
      "Wilcoxon rank-sum, p-values moderated across genes by limma",
      "Student t-test on log-normalised expression",
      "Negative binomial GLM on counts",
      "Poisson GLM on counts",
      "Logistic regression on detected / not detected (likelihood-ratio test)",
      "Hurdle model (MAST::zlm) on log-normalised expression",
      "Negative binomial GLM on counts (DESeq2)"),
    when = c(
      "Default for marker discovery; makes no distributional assumption",
      "Like wilcox, but steadier p-values when a group is small",
      "Quick look when groups are balanced and roughly normal",
      "Counts that are clearly overdispersed",
      "Counts whose variance is close to the mean",
      "A presence/absence question, or when you need to adjust for covariates",
      "Zero-inflated droplet data, adjusting for cellular detection rate",
      "Sample-level counts; at cell level it treats cells as replicates"),
    pros = c(
      "Robust and fast (presto); works at any cell number",
      "A little more power than wilcox on small groups",
      "Very fast and familiar",
      "Models overdispersion; accepts covariates",
      "Simpler than the negative binomial; accepts covariates",
      "Proper nested-model test; accepts covariates",
      "Built for scRNA-seq; accounts for detection rate",
      "Well-tested model with size factors"
    ),
    cons = c(
      "Cannot adjust covariates; p-values inflated by pseudoreplication",
      "Same limits as wilcox; moderation assumes genes are exchangeable",
      "Sensitive to outliers and unequal variances; no covariates",
      "Needs counts; roughly 10x slower than wilcox",
      "Often too strict for UMI data; slower than wilcox",
      "Ignores effect size; separation with tiny groups; slower",
      "Slowest; covariate fitting not offered here (see the note below)",
      "Cell-level use ignores pseudoreplication; no covariates here; very slow"),
    covariates = c("No", "No", "No", "Yes", "Yes", "Yes", "Not in this app", "No"),
    speed = c("fast", "fast", "fast", "slow", "slow", "slow", "very slow", "very slow"),
    # Milliseconds per feature per test, measured on a 240-cell synthetic object
    # (400 features) and rounded up, so the cost note never under-promises. NA =
    # not measured; DESeq2 at cell level usually fails before it gets that far.
    ms_per_gene = c(2, 2, 1, 15, 12, 8, 245, NA),
    stringsAsFactors = FALSE)
}

# Check the covariates a cell-level test is about to adjust for. Returns
# `blockers` (stop and explain) and `notes` (run anyway, but say what is weak).
# Written like pseudobulk_covariate_check(): every message says why and what to
# do next.
deg_covariate_check <- function(meta, covariates, group_col) {
  blockers <- character(0)
  notes <- character(0)
  covariates <- as.character(covariates)
  covariates <- covariates[!is.na(covariates) & nzchar(covariates)]
  if (length(covariates) == 0) {
    return(list(ok = TRUE, blockers = blockers, notes = notes))
  }
  miss <- setdiff(covariates, colnames(meta))
  if (length(miss) > 0) {
    blockers <- c(blockers, paste0("Not a metadata column: ", paste(miss, collapse = ", "), "."))
  }
  if (group_col %in% covariates) {
    blockers <- c(blockers, paste0("The grouping column (", group_col,
                                   ") cannot also be a covariate; the model cannot separate them."))
  }
  for (v in intersect(covariates, colnames(meta))) {
    x <- meta[[v]]
    n_na <- sum(is.na(x))
    if (n_na > 0) {
      blockers <- c(blockers, paste0(v, " has ", n_na,
                                     " missing value(s); the model would drop those cells silently.",
                                     " Fill or exclude them first."))
    }
    if (length(unique(as.character(x[!is.na(x)]))) < 2) {
      blockers <- c(blockers, paste0(v, " is constant in these cells, so it explains nothing."))
    }
  }
  # Exact collinearity: a covariate that is a function of the group (or of the
  # other covariates) makes the model unidentifiable. LR then returns p = 1 for
  # every gene without any error, so this has to be caught here.
  if (length(blockers) == 0) {
    df <- data.frame(.group = factor(meta[[group_col]]), check.names = FALSE)
    for (v in covariates) df[[v]] <- meta[[v]]
    mm <- tryCatch(stats::model.matrix(~ ., data = df), error = function(e) NULL)
    if (!is.null(mm) && qr(mm)$rank < ncol(mm)) {
      blockers <- c(blockers, paste0("The covariates are collinear with the grouping column ",
                                     "(", group_col, "), so the group effect cannot be estimated. ",
                                     "Drop ", paste(covariates, collapse = ", "),
                                     " or group the cells differently."))
    }
  }
  # Sparse levels: a level with one or two cells in a group makes the fit, and
  # the p-value, unstable. Not fatal, so it is a note.
  for (v in intersect(covariates, colnames(meta))) {
    x <- meta[[v]]
    if (is.numeric(x) && length(unique(x)) > 10) next
    tb <- table(as.character(meta[[group_col]]), as.character(x))
    if (any(tb > 0 & tb < 3)) {
      notes <- c(notes, paste0("Some levels of ", v,
                               " have fewer than 3 cells in one group; their fit may be unstable."))
    }
  }
  list(ok = length(blockers) == 0, blockers = blockers, notes = notes)
}

deg_params_line <- function(assay, test, logfc, min_pct, min_diff) {
  div(style = "margin: 0 15px 15px 15px; color: #5C636A; font-size: 12px;",
      icon("sliders"), " Assay and thresholds come from the Custom Parameters tab: ",
      tags$b(paste0("assay = ", assay)), ", ",
      tags$b(paste0("test = ", test)), ", ",
      tags$b(paste0("logFC >= ", logfc)), ", ",
      tags$b(paste0("min expressing fraction = ", min_pct)), ", ",
      tags$b(paste0("min fraction difference = ", min_diff)), ".")
}

############################## Spatial Plot (BETA)

# Names of the images stored in the object (character(0) for dissociated data).
spatial_images <- function(obj) {
  if (is.null(obj)) return(character(0))
  tryCatch(SeuratObject::Images(obj), error = function(e) character(0))
}

# Which plotting family an image needs: FOV-based imaging data (Xenium,
# MERSCOPE, CosMx, CODEX, Atera) use ImageDimPlot/ImageFeaturePlot; Visium (V1,
# V2, HD), Slide-seq and STARmap use SpatialDimPlot/SpatialFeaturePlot.
# Note: in Seurat 6 VisiumV2 inherits from FOV, so check the Visium / sequencing
# classes before FOV.
spatial_image_kind <- function(img) {
  if (inherits(img, c("VisiumV1", "VisiumV2", "SlideSeq", "STARmap"))) return("spatial")
  if (inherits(img, "FOV")) return("fov")
  "unknown"
}

# TRUE when the object carries at least one spatial image the spatial pages
# can display (Visium / Visium HD / Slide-seq / STARmap or a FOV-based imaging
# image). Pure scRNA-seq objects have no images and return FALSE; objects whose
# only images are of an unsupported class also return FALSE.
object_has_spatial_data <- function(obj) {
  if (is.null(obj)) return(FALSE)
  imgs <- spatial_images(obj)
  if (!length(imgs)) return(FALSE)
  any(vapply(imgs, function(nm) {
    img <- tryCatch(obj[[nm]], error = function(e) NULL)
    !is.null(img) && spatial_image_kind(img) %in% c("spatial", "fov")
  }, logical(1)))
}

# Image scale factors that can be passed to image.scale: Seurat's SpatialPlot
# only accepts "lowres" / "hires", and each must be a single finite number.
# Polygon images of a Visium HD object store `spot = numeric(0)`, so length()
# must be checked as well.
spatial_scale_options <- function(img) {
  sf <- tryCatch(Seurat::ScaleFactors(img), error = function(e) NULL)
  if (is.null(sf)) return(character(0))
  keep <- intersect(c("lowres", "hires"), names(sf))
  keep[vapply(sf[keep], function(x) is.numeric(x) && length(x) == 1L && is.finite(x), logical(1))]
}

# Default image: FOV objects use DefaultFOV(); otherwise the images belonging
# to the default assay (Images(obj, assay = DefaultAssay(obj)), the same rule
# SpatialPlot uses), and finally the first image.
spatial_default_image <- function(obj) {
  imgs <- spatial_images(obj)
  if (!length(imgs)) return(NULL)
  is_fov <- vapply(imgs, function(nm) {
    img <- tryCatch(obj[[nm]], error = function(e) NULL)
    !is.null(img) && identical(spatial_image_kind(img), "fov")
  }, logical(1))
  if (any(is_fov)) {
    fov_names <- imgs[is_fov]
    # DefaultFOV(obj) warns ("No FOV associated with assay ...") when the
    # default assay has no FOV (e.g. an SCT assay added to a Xenium object).
    # Pick the FOV attached to the default assay directly when possible.
    da <- tryCatch(SeuratObject::DefaultAssay(obj), error = function(e) NULL)
    if (!is.null(da) && length(da) == 1L && nzchar(da)) {
      assoc <- vapply(fov_names, function(nm) {
        a <- tryCatch(SeuratObject::DefaultAssay(obj[[nm]]), error = function(e) NULL)
        if (is.null(a) || !length(a)) NA_character_ else as.character(a)[1]
      }, character(1))
      hit <- fov_names[!is.na(assoc) & assoc == da]
      if (length(hit)) return(hit[1])
    }
    d <- tryCatch(suppressWarnings(SeuratObject::DefaultFOV(obj)), error = function(e) NULL)
    if (!is.null(d) && length(d) && as.character(d)[1] %in% imgs) return(as.character(d)[1])
    return(fov_names[1])
  }
  da <- tryCatch(SeuratObject::DefaultAssay(obj), error = function(e) NULL)
  if (!is.null(da) && length(da) == 1L && nzchar(da)) {
    cand <- tryCatch(SeuratObject::Images(obj, assay = da), error = function(e) NULL)
    cand <- intersect(as.character(cand), imgs)
    if (length(cand)) return(cand[1])
  }
  imgs[1]
}

# Coordinates as a numeric x/y matrix. VisiumV1 returns imagecol / imagerow
# while VisiumV2 and FOV return x / y, so both layouts are accepted.
spatial_coords_xy <- function(co) {
  if (is.null(co) || !is.data.frame(co)) return(NULL)
  if (all(c("x", "y") %in% colnames(co))) {
    xy <- cbind(as.numeric(co$x), as.numeric(co$y))
  } else if (all(c("imagecol", "imagerow") %in% colnames(co))) {
    xy <- cbind(as.numeric(co$imagecol), as.numeric(co$imagerow))
  } else if (ncol(co) >= 2L) {
    xy <- cbind(as.numeric(co[[1]]), as.numeric(co[[2]]))
  } else {
    return(NULL)
  }
  xy[stats::complete.cases(xy), , drop = FALSE]
}

# Check the spot diameter stored in a Visium image's scale factors.
# Seurat's Radius.VisiumV1/V2 computes (spot * image.scale) / max(dim(image)),
# expecting `spot` to be the Space Ranger `spot_diameter_fullres` (full
# resolution pixels, typically tens to hundreds). Some legacy VisiumV1 objects
# store the `hires`/`lowres` scale factor there instead (e.g. 0.146), which
# makes the computed radius ~600x too small so pt.size.factor cannot enlarge
# the spots. Returns a list describing the problem and a geometry-derived
# correction value, or NULL when the stored spot looks valid.
spatial_spot_fix_info <- function(img) {
  if (!inherits(img, c("VisiumV1", "VisiumV2"))) return(NULL)
  sf <- tryCatch(Seurat::ScaleFactors(img), error = function(e) NULL)
  if (is.null(sf)) return(NULL)
  num1 <- function(x) {
    if (is.null(x) || length(x) != 1L || !is.numeric(x) || !is.finite(x)) NA_real_ else as.numeric(x)
  }
  spot <- num1(sf[["spot"]])
  hires <- num1(sf[["hires"]])
  lowres <- num1(sf[["lowres"]])
  same_num <- function(a, b) is.finite(a) && is.finite(b) &&
    isTRUE(all.equal(a, b, tolerance = 1e-3))
  reason <- NULL
  if (is.na(spot) || spot <= 0) {
    reason <- "missing"
  } else if (same_num(spot, hires) || same_num(spot, lowres)) {
    reason <- "equals_scale_factor"
  } else if (spot < 1) {
    reason <- "too_small"
  }
  if (is.null(reason)) return(NULL)

  expected <- NA_real_
  dims <- tryCatch(as.numeric(dim(img)), error = function(e) NA_real_)
  max_dim <- if (length(dims) >= 2L && all(is.finite(dims[1:2]))) max(dims[1:2]) else NA_real_

  # Geometry-based estimate: Visium spots are 55 um across on a 100 um
  # centre-to-centre grid, so spot_diameter_fullres ~= 0.55 * spacing.
  # Only used for reasonably sized images (the distance matrix grows O(n^2)).
  co <- tryCatch(SeuratObject::GetTissueCoordinates(img, scale = "lowres"),
                 error = function(e) NULL)
  xy <- spatial_coords_xy(co)
  if (!is.null(xy) && nrow(xy) >= 3L && nrow(xy) <= 20000L &&
      is.finite(lowres) && lowres > 0) {
    d <- tryCatch(as.matrix(stats::dist(xy)), error = function(e) NULL)
    if (!is.null(d)) {
      diag(d) <- Inf
      nn <- suppressWarnings(apply(d, 1, min, na.rm = TRUE))
      nn <- nn[is.finite(nn) & nn > 0]
      if (length(nn)) {
        expected <- 0.55 * stats::median(nn) / lowres
      }
    }
  }
  # Fallbacks: the legacy spot.radius slot, then the fiducial diameter.
  if (!is.finite(expected)) {
    sr <- tryCatch(num1(methods::slot(img, "spot.radius")), error = function(e) NA_real_)
    if (is.finite(sr) && sr > 0 && is.finite(max_dim) && is.finite(lowres) && lowres > 0) {
      expected <- sr * max_dim / lowres
    }
  }
  if (!is.finite(expected)) {
    fid <- num1(sf[["fiducial"]])
    if (is.finite(fid) && fid > 1) expected <- fid
  }
  ratio <- if (is.finite(expected) && is.finite(spot) && spot > 0) expected / spot else NA_real_
  list(reason = reason, current = spot, expected = expected, ratio = ratio)
}

# Everything the UI and the dispatcher need to know about one image.
spatial_image_info <- function(obj, image) {
  img <- tryCatch(obj[[image]], error = function(e) NULL)
  if (is.null(img)) return(NULL)
  kind <- spatial_image_kind(img)
  boundaries <- tryCatch(as.character(SeuratObject::Boundaries(img)),
                         error = function(e) character(0))
  db <- tryCatch(as.character(SeuratObject::DefaultBoundary(img)),
                 error = function(e) character(0))
  n_coords <- tryCatch({
    if (identical(kind, "fov")) {
      # GetTissueCoordinates() follows DefaultBoundary for FOV images, which
      # returns polygon vertices for a segmentation boundary; ask for centroids.
      nrow(SeuratObject::GetTissueCoordinates(img, which = "centroids"))
    } else {
      nrow(SeuratObject::GetTissueCoordinates(img))
    }
  }, error = function(e) NA_integer_)
  img_dim <- tryCatch(as.numeric(dim(img)), error = function(e) c(NA_real_, NA_real_))
  assay <- tryCatch({
    v <- methods::slot(img, "assay")
    if (length(v)) as.character(v)[1] else NA_character_
  }, error = function(e) NA_character_)
  # Molecule overlay is only available for true FOV images that store a
  # molecules layer (Xenium, MERSCOPE, ...). VisiumV2 inherits from FOV, so the
  # kind check matters.
  molecules <- if (identical(kind, "fov")) {
    tryCatch(SeuratObject::Molecules(img), error = function(e) character(0))
  } else character(0)
  molecule_features <- if (identical(kind, "fov") && length(molecules) > 0) {
    tryCatch(as.character(SeuratObject::Features(img, set = NA)),
             error = function(e) character(0))
  } else character(0)
  spot_fix <- spatial_spot_fix_info(img)
  list(
    name = image,
    class = class(img),
    kind = kind,
    assay = assay,
    n_coords = as.integer(n_coords),
    img_dim = img_dim,
    scales = spatial_scale_options(img),
    boundaries = boundaries,
    default_boundary = if (length(db)) db[1] else NA_character_,
    has_segmentations = inherits(img, "VisiumV2") && "segmentations" %in% boundaries,
    orientation = tryCatch({
      v <- methods::slot(img, "coords_x_orientation")
      if (length(v)) as.character(v)[1] else NA_character_
    }, error = function(e) NA_character_),
    molecules = molecules,
    molecule_features = molecule_features,
    has_molecules = identical(kind, "fov") && length(molecules) > 0 &&
      length(molecule_features) > 0,
    spot_issue = if (is.null(spot_fix)) NULL else spot_fix$reason,
    spot_current = if (is.null(spot_fix)) NA_real_ else spot_fix$current,
    spot_expected = if (is.null(spot_fix)) NA_real_ else spot_fix$expected,
    spot_fix_ratio = if (is.null(spot_fix)) NA_real_ else spot_fix$ratio
  )
}

# Split a free-text gene / molecule list (whitespace, comma or semicolon
# separated) and match it case-insensitively against a feature library. Returns
# the matched names in library spelling plus the tokens that were not found.
spatial_match_names <- function(text, library) {
  library <- as.character(library)
  tokens <- if (is.null(text)) character(0) else {
    trimws(unlist(strsplit(as.character(text), split = "[[:space:],;]+")))
  }
  tokens <- tokens[nzchar(tokens)]
  if (!length(tokens)) return(list(valid = character(0), missing = character(0)))
  if (!length(library)) return(list(valid = character(0), missing = unique(tokens)))
  idx <- match(tolower(tokens), tolower(library))
  list(valid = unique(library[idx[!is.na(idx)]]),
       missing = unique(tokens[is.na(idx)]))
}

# Pick the image scale whose scaled coordinates match the stored tissue image.
# A Visium HD object loaded with image.name = "tissue_hires_image.png" stores a
# 6000 x 4456 image; using image.scale = "lowres" shrinks the spots into a
# corner of the image. The stored image does not record which scale was used,
# so compare each candidate's scaled coordinate extent with dim(img)
# (c(nrow, ncol): x runs along columns, y along rows).
spatial_guess_scale <- function(obj, info) {
  scales <- info$scales
  if (!length(scales)) return(NA_character_)
  if (length(scales) == 1L) return(scales[1])
  img_dim <- info$img_dim
  if (length(img_dim) == 2L && all(is.finite(img_dim)) && all(img_dim > 0)) {
    img <- tryCatch(obj[[info$name]], error = function(e) NULL)
    if (!is.null(img)) {
      scores <- vapply(scales, function(sc) {
        co <- tryCatch(SeuratObject::GetTissueCoordinates(img, scale = sc),
                       error = function(e) NULL)
        xy <- spatial_coords_xy(co)
        if (is.null(xy) || !nrow(xy)) return(NA_real_)
        max(max(xy[, 1], na.rm = TRUE) / img_dim[2],
            max(xy[, 2], na.rm = TRUE) / img_dim[1])
      }, numeric(1))
      scores <- scores[is.finite(scores)]
      if (length(scores)) {
        fits <- scores[scores > 0 & scores <= 1.05]
        if (length(fits)) return(names(fits)[which.max(fits)])
        return(names(scores)[which.min(abs(scores - 1))])
      }
    }
  }
  if ("lowres" %in% scales) "lowres" else scales[1]
}

# Unique cell / spot names whose plot coordinates fall inside the rectangle
# [xmin, xmax] x [ymin, ymax]. `df` carries the plot-space numeric columns
# `px`, `py` and a character `cell` column. The two x (and y) bounds are sorted
# internally because a brush dragged right-to-left or bottom-to-top reports
# them swapped. Returns character(0) when the rectangle is not usable.
spatial_region_cells <- function(df, xmin, xmax, ymin, ymax) {
  if (is.null(df) || !nrow(df)) return(character(0))
  if (is.null(df$px) || is.null(df$py) || is.null(df$cell)) return(character(0))
  xr <- sort(as.numeric(c(xmin, xmax)))
  yr <- sort(as.numeric(c(ymin, ymax)))
  if (length(xr) != 2L || length(yr) != 2L || any(!is.finite(c(xr, yr)))) {
    return(character(0))
  }
  keep <- !is.na(df$px) & !is.na(df$py) &
    df$px >= xr[1] & df$px <= xr[2] & df$py >= yr[1] & df$py <= yr[2]
  unique(as.character(df$cell[keep]))
}

# Record a crop in obj@misc$SeuratExplorer$crop. Records are appended to a list
# so several successive crops stay traceable in the exported object.
seurat_crop_record_add <- function(obj, record) {
  misc <- tryCatch(obj@misc, error = function(e) NULL)
  if (is.null(misc) || !is.list(misc)) return(obj)
  se <- misc$SeuratExplorer
  if (is.null(se) || !is.list(se)) se <- list()
  se$crop <- c(as.list(se$crop), list(record))
  obj@misc$SeuratExplorer <- se
  obj
}

# Remove the crop records (used when the loaded object is restored).
seurat_crop_record_clear <- function(obj) {
  misc <- tryCatch(obj@misc, error = function(e) NULL)
  if (is.null(misc) || !is.list(misc)) return(obj)
  se <- misc$SeuratExplorer
  if (is.null(se) || !is.list(se) || is.null(se$crop)) return(obj)
  se$crop <- NULL
  obj@misc$SeuratExplorer <- if (length(se)) se else NULL
  obj
}

# 0-safe numeric helpers for the spatial options: num_or() treats <= 0 as
# missing, but image.alpha = 0 (hide the tissue image) and border.size = 0 are
# meaningful values.
spatial_clamp01 <- function(x, default = 1) {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) || is.na(x) || !is.finite(x)) return(default)
  min(max(x, 0), 1)
}
spatial_num <- function(x, default) {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) || is.na(x) || !is.finite(x)) return(default)
  x
}

# Build a temporary metadata column for highlighting selected cluster groups:
# selected groups keep their own colours and every other cell/spot becomes
# "Other" (light grey). Works for both SpatialDimPlot and ImageDimPlot, avoids
# Seurat's SpatialDimPlot cells.highlight + group.by bug and its single-colour
# limit for several highlighted groups. The object passed in is a local copy
# in the dispatcher; the stored Seurat object is never modified.
spatial_highlight_prepare <- function(cds, info, opts) {
  hl <- if (is.null(opts$highlight_groups)) character(0) else as.character(opts$highlight_groups)
  hl <- hl[!is.na(hl) & nzchar(hl)]
  if (!length(hl)) return(NULL)
  group_col <- opts$group
  if (is.null(group_col) || length(group_col) != 1L || is.na(group_col) || !nzchar(group_col)) {
    group_col <- "ident"
  }
  vals <- if (identical(group_col, "ident")) {
    as.character(SeuratObject::Idents(cds))
  } else if (group_col %in% colnames(cds@meta.data)) {
    as.character(cds@meta.data[[group_col]])
  } else {
    return(NULL)
  }
  if (length(vals) != ncol(cds)) return(NULL)
  names(vals) <- colnames(cds)

  # Cells that this image can actually draw (plus an optional FOV cell filter).
  universe <- colnames(cds)
  img <- tryCatch(cds[[info$name]], error = function(e) NULL)
  if (!is.null(img)) {
    co <- tryCatch({
      if (identical(info$kind, "fov")) {
        SeuratObject::GetTissueCoordinates(img, which = "centroids")
      } else {
        SeuratObject::GetTissueCoordinates(img)
      }
    }, error = function(e) NULL)
    if (!is.null(co)) {
      cell_ids <- if ("cell" %in% colnames(co)) as.character(co$cell) else rownames(co)
      if (length(cell_ids)) universe <- intersect(universe, cell_ids)
    }
  }
  if (!is.null(opts$cells) && length(opts$cells)) {
    universe <- intersect(universe, as.character(opts$cells))
  }
  if (!length(universe)) return(NULL)

  vals_u <- vals[universe]
  pal <- opts$highlight_palette
  lv_all <- if (!is.null(pal) && length(pal)) names(pal) else unique(vals_u[!is.na(vals_u)])
  if (!length(lv_all)) lv_all <- unique(vals_u[!is.na(vals_u)])
  # Only highlight groups that are actually present on this image / cell filter
  hl_present <- lv_all[lv_all %in% hl & lv_all %in% unique(vals_u)]
  if (!length(hl_present)) return(NULL)
  cols_hl <- rep("red", length(hl_present))
  if (!is.null(pal) && length(pal) && all(hl_present %in% names(pal))) {
    cols_hl <- unname(pal[hl_present])
  }
  keep <- ifelse(!is.na(vals_u) & vals_u %in% hl_present, vals_u, "Other")
  has_other <- any(!(keep %in% hl_present))
  levels_new <- c(hl_present, if (has_other) "Other")
  default_val <- if (has_other) "Other" else hl_present[1]
  vals_new <- rep(default_val, length(vals))
  names(vals_new) <- names(vals)
  vals_new[universe] <- keep
  tmp_col <- ".se_spatial_highlight"
  while (tmp_col %in% colnames(cds@meta.data)) tmp_col <- paste0(tmp_col, "_")
  cds@meta.data[[tmp_col]] <- factor(vals_new, levels = levels_new)
  cols_new <- c(cols_hl, if (has_other) "grey80")
  list(cds = cds, group_col = tmp_col, cols = cols_new)
}

spatial_set_fill_label <- function(p, label) {
  tryCatch({
    if (inherits(p, "patchwork")) p & ggplot2::labs(fill = label) else p + ggplot2::labs(fill = label)
  }, error = function(e) p)
}

# Seurat < 6.0.0's ImageDimPlot recovers each panel's image / boundary name by
# splitting the panel name on "_". With overlap = TRUE the panel name is the
# bare FOV name (e.g. "fov"), so the image part becomes "" and Seurat fails
# with "'' not found in this Seurat object". ImageFeaturePlot has a
# single-token fallback for this case, ImageDimPlot does not; Seurat 6.0.0 no
# longer splits panel names on "_". Returns TRUE when the old parsing is
# detected so the FOV cluster plot can avoid overlap = TRUE where it is not
# needed. `src` is only for tests (deparsed ImageDimPlot source).
spatial_imagedimplot_overlap_broken <- function(src = NULL) {
  if (is.null(src)) {
    src <- tryCatch(paste(deparse(Seurat::ImageDimPlot), collapse = "\n"),
                    error = function(e) character(0))
  }
  if (!length(src) || !nzchar(src)) return(FALSE)
  flat <- gsub("[[:space:]]+", "", src)
  has_split <- grepl('split="_"', flat, fixed = TRUE) || grepl("split='_'", flat, fixed = TRUE)
  has_split && grepl("strsplit", flat, fixed = TRUE) && !grepl("length(ul)==1", flat, fixed = TRUE)
}

# Draw one spatial plot. `opts` is a plain list built by the server:
#   crop, alpha, pt_size, size, stroke, image_alpha, label, label_size, repel,
#   plot_segmentations, dark_background, axes, coord_fixed, flip_xy, boundary,
#   border_color, border_size, image_scale, cols, features, group, slot,
#   min_cutoff, max_cutoff.
# Expression plots read from DefaultAssay(), so for feature mode the assay that
# belongs to the image is set on a local copy of the object first.
spatial_plot_dispatch <- function(obj, info, mode = c("cluster", "feature"), opts = list(), assay = NULL) {
  mode <- match.arg(mode)
  if (is.null(info)) stop("No spatial image is selected.")
  cds <- obj
  if (identical(mode, "feature")) {
    if (is.null(assay) || length(assay) != 1L || is.na(assay) || !nzchar(assay)) assay <- info$assay
    if (!is.null(assay) && length(assay) == 1L && !is.na(assay) && nzchar(assay) &&
        assay %in% SeuratObject::Assays(cds)) {
      if (!identical(SeuratObject::DefaultAssay(cds), assay)) {
        SeuratObject::DefaultAssay(cds) <- assay
      }
    }
  }

  # Highlight clusters: rebuild the grouping on a local copy so selected
  # groups keep their own colours and every other cell/spot becomes light
  # grey ("Other"); the stored object is never modified.
  hl <- NULL
  if (identical(mode, "cluster") && !isTRUE(opts$group_off)) {
    hl <- spatial_highlight_prepare(cds, info, opts)
    if (!is.null(hl)) cds <- hl$cds
  }

  if (identical(info$kind, "fov")) {
    fml <- if (identical(mode, "cluster")) {
      names(formals(Seurat::ImageDimPlot))
    } else {
      names(formals(Seurat::ImageFeaturePlot))
    }
    args <- list(object = cds)
    if (identical(mode, "cluster")) {
      args$group.by <- if (!is.null(hl)) hl$group_col else opts$group
      args$size <- num_or(opts$size, 0.5)
    } else {
      args$features <- opts$features
      args$size <- num_or(opts$size, 0.5)
    }
    args$fov <- info$name
    args$alpha <- spatial_clamp01(opts$alpha, 1)
    args$crop <- isTRUE(opts$crop)
    args$dark.background <- isTRUE(opts$dark_background)
    args$axes <- isTRUE(opts$axes)
    args$coord.fixed <- isTRUE(opts$coord_fixed)

    # Boundary layers: one name or several; the sentinel "__default__" means
    # "use the image's DefaultBoundary".
    boundaries <- opts$boundary
    boundaries <- if (is.null(boundaries)) character(0) else as.character(boundaries)
    boundaries <- boundaries[!is.na(boundaries) & nzchar(boundaries)]
    use_default <- !length(boundaries) || "__default__" %in% boundaries
    if (!use_default && "boundaries" %in% fml) {
      args$boundaries <- boundaries
    }
    eff_boundary <- if (use_default) info$default_boundary else boundaries
    eff_boundary <- eff_boundary[!is.na(eff_boundary) & nzchar(eff_boundary)]
    if (length(eff_boundary) && any(eff_boundary != "centroids")) {
      # Border controls only apply to polygon boundaries; centroids are drawn
      # without borders by default.
      args$border.color <- if (!is.null(opts$border_color) && nzchar(opts$border_color)) opts$border_color else "white"
      args$border.size <- max(spatial_num(opts$border_size, 0.3), 0)
    }
    if ("overlap" %in% fml) {
      overlap_arg <- isTRUE(opts$overlap)
      if (identical(mode, "feature") && isTRUE(opts$blend)) overlap_arg <- TRUE
      if (identical(mode, "cluster") && overlap_arg &&
          spatial_imagedimplot_overlap_broken()) {
        # Seurat < 6.0.0 ImageDimPlot: overlap = TRUE builds panel names from
        # the bare FOV name, which its own underscore parsing turns into an
        # empty image name ("'' not found in this Seurat object"). One boundary
        # layer gives the same plot with overlap = FALSE; overlaying several
        # layers is not possible with that Seurat version.
        n_layers <- length(eff_boundary)
        if (n_layers == 0L && use_default && length(info$boundaries)) n_layers <- 1L
        if (n_layers <= 1L) {
          overlap_arg <- FALSE
        } else {
          stop(paste0(
            "Overlaying multiple FOV boundary layers requires Seurat >= 6.0.0. ",
            "This Seurat version fails with \"'' not found in this Seurat object\" ",
            "when overlap = TRUE. Untick 'Overlay multiple boundaries into one plot (overlap)' ",
            "to draw each boundary in its own panel, or upgrade Seurat."),
            call. = FALSE)
        }
      }
      args$overlap <- overlap_arg
    }
    if (!is.null(opts$flip_xy) && !identical(opts$flip_xy, "default") &&
        "flip_xy" %in% fml) {
      args$flip_xy <- identical(opts$flip_xy, "true") || isTRUE(opts$flip_xy)
    }
    if (!is.null(opts$cells) && length(opts$cells) && "cells" %in% fml) {
      cells <- as.character(opts$cells)
      cells <- cells[!is.na(cells) & nzchar(cells)]
      if (length(cells)) args$cells <- cells
    }

    if (identical(mode, "cluster")) {
      # Molecule overlay (ImageDimPlot only; ImageFeaturePlot has no mols.alpha)
      mols <- if (is.null(opts$molecules)) character(0) else as.character(opts$molecules)
      mols <- mols[!is.na(mols) & nzchar(mols)]
      if (length(mols) && "molecules" %in% fml) {
        args$molecules <- mols
        if ("nmols" %in% fml) args$nmols <- max(1, round(spatial_num(opts$nmols, 1000)))
        if ("mols.size" %in% fml) args$mols.size <- max(0.001, spatial_num(opts$mols_size, 0.1))
        if ("mols.alpha" %in% fml) args$mols.alpha <- spatial_clamp01(opts$mols_alpha, 1)
        if (!is.null(opts$mols_cols) && length(opts$mols_cols) == length(mols)) {
          args$mols.cols <- unname(opts$mols_cols)
        }
        if (isTRUE(opts$group_off)) {
          args$group.by <- NA
        }
      }
      if (!is.null(hl)) {
        args$cols <- hl$cols
      } else if (!isTRUE(opts$group_off) && !is.null(opts$cols)) {
        args$cols <- opts$cols
      }
      p <- do.call(Seurat::ImageDimPlot, args)
    } else {
      if (!is.null(opts$cols)) args$cols <- opts$cols
      if (!is.null(opts$min_cutoff) && !is.na(opts$min_cutoff)) args$min.cutoff <- opts$min_cutoff
      if (!is.null(opts$max_cutoff) && !is.na(opts$max_cutoff)) args$max.cutoff <- opts$max_cutoff
      if (isTRUE(opts$blend) && "blend" %in% fml) {
        args$blend <- TRUE
        if ("blend.threshold" %in% fml) {
          args$blend.threshold <- spatial_clamp01(opts$blend_threshold, 0.5)
        }
      }
      p <- do.call(Seurat::ImageFeaturePlot, args)
    }
  } else if (identical(info$kind, "spatial")) {
    args <- list(object = cds, images = info$name)
    args$crop <- isTRUE(opts$crop)
    pt_factor <- num_or(opts$pt_size, 1.6)
    # Legacy VisiumV1 objects can store the hires/lowres scale factor in
    # scale.factors$spot, making Radius() ~600x too small. Apply a display-only
    # correction to pt.size.factor using the geometry-derived spot diameter
    # (the object itself is never modified).
    if (!is.null(info$spot_fix_ratio) && length(info$spot_fix_ratio) == 1L &&
        is.finite(info$spot_fix_ratio) && info$spot_fix_ratio > 0) {
      pt_factor <- pt_factor * info$spot_fix_ratio
    }
    args$pt.size.factor <- pt_factor
    args$alpha <- spatial_clamp01(opts$alpha, 1)
    args$image.alpha <- spatial_clamp01(opts$image_alpha, 1)
    args$shape <- 21
    args$stroke <- if (is.null(opts$stroke)) 0 else num_or(opts$stroke, 0)
    args$plot_segmentations <- isTRUE(opts$plot_segmentations) && isTRUE(info$has_segmentations)
    if (!is.null(opts$image_scale) && length(info$scales) && opts$image_scale %in% info$scales) {
      args$image.scale <- opts$image_scale
    }
    if (identical(mode, "cluster")) {
      args$group.by <- if (!is.null(hl)) hl$group_col else opts$group
      args$label <- isTRUE(opts$label)
      args$label.size <- num_or(opts$label_size, 5)
      args$repel <- isTRUE(opts$repel)
      if (!is.null(hl)) {
        args$cols <- hl$cols
      } else if (!is.null(opts$cols)) {
        args$cols <- opts$cols
      }
      p <- do.call(Seurat::SpatialDimPlot, args)
    } else {
      args$features <- opts$features
      # SpatialFeaturePlot alpha is a min/max ramp: low-expression spots use
      # the first value, the highest-expression spots stay opaque.
      args$alpha <- c(spatial_clamp01(opts$alpha, 1), 1)
      if (!is.null(opts$slot) && length(opts$slot) == 1L && !is.na(opts$slot) && nzchar(opts$slot)) {
        args$slot <- opts$slot
      }
      if (!is.null(opts$min_cutoff) && !is.na(opts$min_cutoff)) args$min.cutoff <- opts$min_cutoff
      if (!is.null(opts$max_cutoff) && !is.na(opts$max_cutoff)) args$max.cutoff <- opts$max_cutoff
      p <- do.call(Seurat::SpatialFeaturePlot, args)
    }
  } else {
    stop("Unsupported image class: ", paste(info$class, collapse = "/"),
         ". This viewer supports Visium, Visium HD, Slide-seq and FOV-based imaging objects.")
  }
  if (!is.null(hl)) p <- spatial_set_fill_label(p, "Highlighted clusters")
  p
}

# Turn Seurat's error messages into "what happened + what to do next".
spatial_error_message <- function(e, info, mode = "cluster", assay = NULL, slot = NULL) {
  msg <- conditionMessage(e)
  hint_assay <- if (!is.null(info$assay) && length(info$assay) == 1L &&
                     !is.na(info$assay) && nzchar(info$assay)) info$assay else NULL
  if (grepl("Overlaying multiple FOV boundary layers requires Seurat", msg, fixed = TRUE)) {
    return(msg)
  }
  if (grepl("not found in this Seurat object", msg, fixed = TRUE)) {
    return(paste0(
      "Seurat could not find a component of this spatial plot (", msg, "). ",
      "With Seurat < 6.0.0, ImageDimPlot gives this error for FOV images when ",
      "'Overlay multiple boundaries into one plot (overlap)' is ticked; untick it or upgrade Seurat to >= 6.0.0."))
  }
  if (grepl("None of the cells requested found in this assay", msg, fixed = TRUE)) {
    return(paste0(
      "The selected assay does not contain the cells of image '", info$name, "'.",
      if (!is.null(hint_assay)) paste0(" Choose the assay the image belongs to (", hint_assay, ") in the Assay selector.") else " Choose the assay the image belongs to.",
      " (", msg, ")"))
  }
  if (grepl("layer .* is not found", msg)) {
    return(paste0(
      "The selected assay has no '", if (!is.null(slot) && !is.na(slot)) slot else "data",
      "' layer. Pick an existing Slot (the selector lists the layers the assay actually has) or normalize the data first. (", msg, ")"))
  }
  if (grepl("None of the requested variables were found", msg, fixed = TRUE)) {
    return(paste0("None of the entered genes were found in the selected assay. Check the gene names in Search Features or switch the assay. (", msg, ")"))
  }
  if (grepl("UpdateSeuratObject", msg, fixed = TRUE)) {
    return(paste0("This VisiumV2 image uses an old coordinate orientation. Re-save the object after UpdateSeuratObject(), or reload it from the Space Ranger output. (", msg, ")"))
  }
  if (grepl("scale factor", msg, ignore.case = TRUE)) {
    return(paste0("The chosen image scale is not available for this image. Pick another scale or reload the object. (", msg, ")"))
  }
  if (grepl("Could not find any spatial image", msg, fixed = TRUE)) {
    return(paste0("No spatial image was found in this object. (", msg, ")"))
  }
  if (grepl("Blended feature plots only works with two features", msg, fixed = TRUE)) {
    return(paste0("Blending needs exactly two genes. Add or remove genes, or turn off Blend. (", msg, ")"))
  }
  if (grepl("The following features have no value", msg, fixed = TRUE)) {
    return(paste0("Blend cannot be drawn: one of the two features has no value in the displayed cells. Check the gene, assay or slot. (", msg, ")"))
  }
  if (grepl("require overlapped segmentations", msg, fixed = TRUE)) {
    return(paste0("Feature plots need overlapped boundaries when several boundary layers are selected. Tick 'Overlay multiple boundaries into one plot' or select one boundary. (", msg, ")"))
  }
  if (grepl("None of the requested features found", msg, fixed = TRUE) ||
      grepl("The following vars were not found", msg, fixed = TRUE) ||
      grepl("Unable to find any of the provided vars", msg, fixed = TRUE)) {
    return(paste0("None of the requested molecules were found in this image's molecule layer. Check the names in the Molecules box. (", msg, ")"))
  }
  if (grepl("No molecules present in this FOV", msg, fixed = TRUE)) {
    return(paste0("This image has no molecule coordinates to overlay. Molecule overlays are only available on FOV images loaded with molecule positions. (", msg, ")"))
  }
  if (grepl("replacement has 1 row, data has 0", msg, fixed = TRUE)) {
    return(paste0("No cells match the selected cell groups (or the selection is empty). Pick other groups or clear the selection. (", msg, ")"))
  }
  paste0("Spatial plot failed: ", msg)
}

# Placeholder ggplot carrying an error message inside the plot area.
spatial_error_plot <- function(message) {
  wrapped <- paste(strwrap(message, width = 62), collapse = "\n")
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0, label = wrapped, color = "grey20",
                      size = 6.5, lineheight = 1.35) +
    ggplot2::theme_bw() +
    ggplot2::geom_blank() +
    ggplot2::theme(axis.title = ggplot2::element_blank(),
                   axis.text = ggplot2::element_blank(),
                   axis.ticks = ggplot2::element_blank())
}

spatial_hide_legend <- function(p) {
  th <- ggplot2::theme(legend.position = "none")
  if (inherits(p, "patchwork")) p & th else p + th
}

############################## Spatially Variable Features (DEGs page)

# Optional packages needed by one FindSpatiallyVariableFeatures selection
# method. The app never installs them; the UI disables / explains a method
# whose packages are missing.
spatial_svf_dependencies <- function(method = c("moransi", "markvariogram")) {
  method <- match.arg(method)
  if (identical(method, "moransi")) {
    has_rf <- requireNamespace("Rfast2", quietly = TRUE)
    has_ape <- requireNamespace("ape", quietly = TRUE)
    ok <- has_rf || has_ape
    return(list(
      ok = ok,
      missing = if (ok) character(0) else c("Rfast2", "ape"),
      message = if (ok) {
        paste0("Moran's I will use ", if (has_rf) "Rfast2" else "ape", ".")
      } else {
        "Moran's I requires either Rfast2 (faster) or ape. Install one with install.packages('Rfast2') or install.packages('ape')."
      }
    ))
  }
  has_exp <- requireNamespace("spatstat.explore", quietly = TRUE)
  has_geom <- requireNamespace("spatstat.geom", quietly = TRUE)
  ok <- has_exp && has_geom
  list(
    ok = ok,
    missing = c(if (!has_exp) "spatstat.explore", if (!has_geom) "spatstat.geom"),
    message = if (ok) {
      "Mark variogram is available (spatstat.explore / spatstat.geom)."
    } else {
      "Mark variogram requires spatstat.explore and spatstat.geom."
    }
  )
}

# Cell coordinates for FindSpatiallyVariableFeatures, as an x/y data.frame
# whose row names are the cell names. FOV images always use the centroid
# boundary: GetTissueCoordinates() may default to segmentation vertices, which
# have several rows per cell and are rejected by Seurat.
spatial_svf_coords <- function(obj, info) {
  if (is.null(obj) || is.null(info) || is.null(info$name)) {
    return(list(error = "No spatial image is selected."))
  }
  img <- tryCatch(obj[[info$name]], error = function(e) NULL)
  if (is.null(img)) {
    return(list(error = paste0("The image '", info$name, "' was not found in the object.")))
  }
  co <- if (identical(info$kind, "fov")) {
    tryCatch(SeuratObject::GetTissueCoordinates(img, which = "centroids"),
             error = function(e) NULL)
  } else {
    tryCatch(SeuratObject::GetTissueCoordinates(img), error = function(e) NULL)
  }
  if (is.null(co) || !is.data.frame(co) || !nrow(co)) {
    return(list(error = paste0(
      "Could not read cell coordinates for image '", info$name, "'.",
      if (identical(info$kind, "fov")) " FOV images need a 'centroids' boundary." else "")))
  }
  cells <- if ("cell" %in% colnames(co)) as.character(co$cell) else rownames(co)
  if (is.null(cells) || length(cells) != nrow(co)) {
    return(list(error = "The image coordinates do not contain one cell name per row."))
  }
  if (all(c("x", "y") %in% colnames(co))) {
    xy <- cbind(as.numeric(co$x), as.numeric(co$y))
  } else if (all(c("imagecol", "imagerow") %in% colnames(co))) {
    xy <- cbind(as.numeric(co$imagecol), as.numeric(co$imagerow))
  } else if (ncol(co) >= 2L) {
    xy <- cbind(as.numeric(co[[1]]), as.numeric(co[[2]]))
  } else {
    return(list(error = "The image coordinates are not in the expected x/y format."))
  }
  good <- is.finite(xy[, 1]) & is.finite(xy[, 2]) & !is.na(cells) & nzchar(cells)
  cells <- cells[good]
  xy <- xy[good, , drop = FALSE]
  if (!length(cells)) {
    return(list(error = "No finite cell coordinates were found for this image."))
  }
  if (anyDuplicated(cells)) {
    return(list(error = paste0(
      "Spatial coordinates contain more than one row for some cells. ",
      "For FOV images the analysis uses centroids; choose an image whose ",
      "centroids boundary exists (for example 'fov' instead of 'zoom').")))
  }
  coords <- data.frame(x = xy[, 1], y = xy[, 2], row.names = cells,
                       check.names = FALSE)
  list(error = NULL, coords = coords, cells = cells, n_cells = length(cells))
}

# Resolve the features to test from the selected source: the assay's
# VariableFeatures (first top_n), a free-text custom list, or every feature of
# the layer (capped by max_features to avoid an accidental huge dense matrix).
spatial_svf_features <- function(obj, assay, layer,
                                 source = c("variable", "custom", "all"),
                                 top_n = 100, custom_text = NULL,
                                 max_features = 2000L) {
  source <- match.arg(source)
  a <- tryCatch(obj[[assay]], error = function(e) NULL)
  if (is.null(a)) return(list(error = paste0("Assay '", assay, "' was not found.")))
  layer_features <- tryCatch(SeuratObject::Features(a, layer = layer),
                             error = function(e) character(0))
  layer_features <- as.character(layer_features)
  if (!length(layer_features)) {
    return(list(error = paste0("Layer '", layer, "' of assay '", assay,
                               "' has no features or is empty.")))
  }
  missing <- character(0)
  note <- NULL
  if (identical(source, "variable")) {
    vf <- tryCatch(SeuratObject::VariableFeatures(a), error = function(e) character(0))
    vf <- as.character(vf)
    vf <- vf[!is.na(vf) & nzchar(vf)]
    n_vf <- length(vf)
    vf <- vf[vf %in% layer_features]
    if (!length(vf)) {
      return(list(error = paste0(
        "Assay '", assay, "' has no VariableFeatures in layer '", layer,
        "'. Compute variable features first or choose 'Custom features'.")))
    }
    n <- suppressWarnings(as.integer(top_n))
    if (length(n) != 1L || is.na(n) || n < 1L) n <- 100L
    features <- utils::head(vf, n)
    if (length(vf) < n_vf) {
      note <- c(note, paste0(n_vf - length(vf), " VariableFeatures are not present in layer '",
                             layer, "' and were skipped."))
    }
    if (length(vf) > length(features)) {
      note <- c(note, paste0("Using the first ", length(features), " of ",
                             length(vf), " available variable features."))
    }
  } else if (identical(source, "custom")) {
    m <- spatial_match_names(custom_text, layer_features)
    features <- m$valid
    missing <- m$missing
    if (!length(features)) {
      return(list(error = if (!is.null(custom_text) && nzchar(trimws(as.character(custom_text))))
        paste0("None of the entered features were found in layer '", layer,
               "' of assay '", assay, "'.")
        else "Enter at least one feature name, or choose 'Variable features'."))
    }
  } else {
    features <- layer_features
  }
  if (length(features) > max_features) {
    return(list(error = paste0(
      "The selected features include ", length(features), " features, above the ",
      max_features, "-feature safety limit. Reduce the number (use Variable features ",
      "or Custom features) or choose a smaller image.")))
  }
  list(error = NULL, features = features, missing = missing, note = note,
       n_layer = length(layer_features))
}

# Memory / runtime order-of-magnitude estimate for the UI. `n_eff` is the
# number of points used for the distance matrix: cells, or the grid bins when
# x.cuts and y.cuts are both set.
spatial_svf_estimate <- function(n_cells, n_features,
                                 method = c("moransi", "markvariogram"),
                                 x.cuts = NULL, y.cuts = NULL) {
  method <- match.arg(method)
  n_cells <- suppressWarnings(as.numeric(n_cells))
  n_features <- suppressWarnings(as.numeric(n_features))
  if (length(n_cells) != 1L || is.na(n_cells) || n_cells < 1) n_cells <- 0
  if (length(n_features) != 1L || is.na(n_features) || n_features < 0) n_features <- 0
  binned <- !is.null(x.cuts) && !is.null(y.cuts)
  n_eff <- n_cells
  if (binned) {
    xc <- suppressWarnings(as.numeric(x.cuts))
    yc <- suppressWarnings(as.numeric(y.cuts))
    if (length(xc) == 1L && is.finite(xc) && length(yc) == 1L && is.finite(yc) &&
        xc >= 2 && yc >= 2) {
      n_eff <- min(n_cells, xc * yc)
    }
  }
  list(
    binned = binned,
    n_eff = n_eff,
    mem_dist_gb = 8 * n_eff^2 / 1024^3,
    mem_expr_gb = 8 * n_cells * n_features / 1024^3,
    # Mark variogram timing observed on the demo objects: ~2e-7 s per cell
    # pair per feature (2000 cells: 0.72 s; 5000 cells: 5.2 s; 3232 cells: ~2 s).
    time_mark_s = if (identical(method, "markvariogram")) 2e-7 * n_eff^2 * n_features else NA_real_
  )
}

# Work on a local copy of the assay and remove results / caches from earlier
# runs. markvariogram caches raw variograms in Misc(assay)$markvariogram and
# skips cached features on the next call, which both fails with "features are
# not found" when every requested feature is cached and mixes old features
# into new rankings. The loaded Seurat object is never modified.
spatial_svf_clear_cache <- function(assay_obj) {
  misc <- tryCatch(assay_obj@misc, error = function(e) NULL)
  if (is.list(misc) && !is.null(misc$markvariogram)) {
    misc$markvariogram <- NULL
    try(assay_obj@misc <- misc, silent = TRUE)
  }
  cols <- tryCatch(colnames(assay_obj[[]]), error = function(e) character(0))
  drop <- grep("^(r\\.metric\\.|markvariogram\\.spatially\\.variable|MoransI_|moransi\\.spatially\\.variable)",
               cols, value = TRUE)
  for (cl in drop) {
    tryCatch({ assay_obj[[cl]] <- NULL }, error = function(e) NULL)
  }
  still <- tryCatch(intersect(drop, colnames(assay_obj[[]])),
                    error = function(e) character(0))
  if (length(still)) {
    slots <- tryCatch(slotNames(assay_obj), error = function(e) character(0))
    if ("meta.features" %in% slots) {
      md <- assay_obj@meta.features
      if (is.data.frame(md)) assay_obj@meta.features <- md[, setdiff(colnames(md), still), drop = FALSE]
    }
    if ("meta.data" %in% slots) {
      md <- assay_obj@meta.data
      if (is.data.frame(md)) assay_obj@meta.data <- md[, setdiff(colnames(md), still), drop = FALSE]
    }
  }
  assay_obj
}

# Translate Seurat errors into actionable messages.
spatial_svf_error_message <- function(e) {
  msg <- conditionMessage(e)
  if (grepl("features are not found", msg, fixed = TRUE)) {
    return("None of the requested features could be read from the selected layer. Check the feature names and the assay/layer.")
  }
  if (grepl("At least some of the row names in 'spatial.location' do not match cells", msg, fixed = TRUE)) {
    return("Some image cells are not present in the selected assay/layer. Choose the assay that the image belongs to, or choose another image/layer.")
  }
  if (grepl("requires either Rfast2 or ape", msg, fixed = TRUE)) {
    return("Moran's I requires the Rfast2 or ape package. Install one and try again.")
  }
  if (grepl("RunMarkVario", msg, fixed = TRUE) || grepl("spatstat", msg, fixed = TRUE)) {
    return("Mark variogram requires the spatstat.explore and spatstat.geom packages. Install them and try again.")
  }
  if (grepl("Spatial coordinates must contain exactly one row per cell", msg, fixed = TRUE)) {
    return("Spatial coordinates contain multiple rows per cell (for example FOV segmentation vertices). Use an image with a centroids boundary.")
  }
  if (grepl("Fewer than two cells", msg, fixed = TRUE)) {
    return("At least two cells with both coordinates and expression values are needed.")
  }
  if (grepl("None of the requested features vary", msg, fixed = TRUE)) {
    return("None of the selected features vary across the image cells in this layer. Try a different layer or features.")
  }
  if (grepl("Layer .* is empty", msg, ignore.case = TRUE)) {
    return("The selected layer is empty. Choose another layer of this assay.")
  }
  if (grepl("No image is associated with assay", msg, fixed = TRUE)) {
    return("No image is associated with the selected assay. Choose the assay paired with the image.")
  }
  paste0("Could not compute spatially variable features: ", msg)
}

# Run FindSpatiallyVariableFeatures on a local copy of one assay. Returns
# list(error = NULL, table = <normalised ranking>, ...) or list(error = "...").
# Spatial location comes from the image's centroids (FOV) or tissue coordinates
# (Visium etc.), so the assay does not need to be the one Seurat pairs with the
# image internally (e.g. SCT on a Visium object).
spatial_svf_run <- function(obj, image, assay, layer, features,
                            method = c("moransi", "markvariogram"),
                            r.metric = 5, x.cuts = NULL, y.cuts = NULL,
                            nfeatures = 2000,
                            max_cells_unbinned = 12000L,
                            max_grid_bins = 10000L,
                            max_matrix_gb = 2,
                            verbose = FALSE) {
  method <- match.arg(method)
  t0 <- Sys.time()
  if (is.null(obj)) return(list(error = "No object is loaded."))
  info <- spatial_image_info(obj, image)
  if (is.null(info)) {
    return(list(error = paste0("The image '", image, "' was not found in the object.")))
  }
  dep <- spatial_svf_dependencies(method)
  if (!isTRUE(dep$ok)) return(list(error = dep$message))
  a <- tryCatch(obj[[assay]], error = function(e) NULL)
  if (is.null(a)) return(list(error = paste0("Assay '", assay, "' was not found.")))
  layer_cells <- tryCatch(SeuratObject::Cells(a, layer = layer),
                          error = function(e) character(0))
  if (!length(layer_cells)) {
    return(list(error = paste0("Layer '", layer, "' of assay '", assay,
                               "' is empty or not available.")))
  }
  layer_features <- tryCatch(SeuratObject::Features(a, layer = layer),
                             error = function(e) character(0))
  layer_features <- as.character(layer_features)
  features <- unique(as.character(features))
  features <- features[!is.na(features) & nzchar(features)]
  if (!length(features)) return(list(error = "No features were selected."))
  missing <- setdiff(features, layer_features)
  features <- features[features %in% layer_features]
  if (!length(features)) {
    return(list(error = paste0("None of the requested features were found in layer '",
                               layer, "' of assay '", assay, "'.")))
  }
  if (length(features) > 2000L) {
    return(list(error = paste0("More than 2,000 features were requested (", length(features),
                               "). Reduce the feature list before running.")))
  }
  co <- spatial_svf_coords(obj, info)
  if (!is.null(co$error)) return(list(error = co$error))
  coords <- co$coords
  common <- intersect(rownames(coords), layer_cells)
  if (length(common) < 2L) {
    return(list(error = paste0(
      "Fewer than two image cells are present in layer '", layer, "' of assay '",
      assay, "'. Choose the assay the image belongs to, or another layer.")))
  }
  coords <- coords[common, , drop = FALSE]
  n_cells <- length(common)

  binned <- !is.null(x.cuts) && !is.null(y.cuts)
  n_bins <- NULL
  xc <- yc <- NULL
  if (binned) {
    xc <- suppressWarnings(as.integer(x.cuts))
    yc <- suppressWarnings(as.integer(y.cuts))
    if (length(xc) != 1L || is.na(xc) || length(yc) != 1L || is.na(yc) ||
        xc < 2L || yc < 2L) {
      return(list(error = "Grid binning needs whole numbers of bins >= 2 for both x and y."))
    }
    if (xc * yc > max_grid_bins) {
      return(list(error = sprintf(
        "The grid %d x %d has %s bins, above the %s-bin limit. Use a coarser grid (e.g. 50 x 50) or a smaller image.",
        xc, yc, format(xc * yc, big.mark = ","), format(max_grid_bins, big.mark = ","))))
    }
    n_bins <- tryCatch({
      bx <- cut(coords$x, breaks = xc)
      by <- cut(coords$y, breaks = yc)
      length(unique(paste0(bx, "_", by)))
    }, error = function(e) min(n_cells, xc * yc))
  } else {
    if (n_cells > max_cells_unbinned) {
      if (identical(method, "moransi")) {
        return(list(error = sprintf(
          "This image has %s cells. Moran's I builds a cell-by-cell distance matrix (~%.1f GB here). Tick 'Average into a spatial grid' (e.g. 50 x 50), choose a zoom/smaller image, or use markvariogram.",
          format(n_cells, big.mark = ","), 8 * n_cells^2 / 1024^3)))
      }
      return(list(error = sprintf(
        "This image has %s cells. Un-binned mark variogram is only allowed up to %s cells (about %.1f minutes per feature here). Tick 'Average into a spatial grid' (e.g. 50 x 50) or choose a zoom/smaller image.",
        format(n_cells, big.mark = ","), format(max_cells_unbinned, big.mark = ","),
        2e-7 * n_cells^2 / 60)))
    }
  }
  mem_expr_gb <- 8 * n_cells * length(features) / 1024^3
  if (is.finite(max_matrix_gb) && mem_expr_gb > max_matrix_gb) {
    return(list(error = sprintf(
      "The dense expression matrix for %s cells x %s features is about %.2f GB (limit %.1f GB). Reduce the number of features or choose a smaller/zoom image.",
      format(n_cells, big.mark = ","), format(length(features), big.mark = ","),
      mem_expr_gb, max_matrix_gb)))
  }
  r_metric <- NULL
  if (identical(method, "markvariogram")) {
    r_metric <- suppressWarnings(as.numeric(r.metric))
    if (length(r_metric) != 1L || is.na(r_metric) || !is.finite(r_metric) || r_metric <= 0) {
      r_metric <- 5
    }
  }
  nfeatures <- suppressWarnings(as.integer(nfeatures))
  if (length(nfeatures) != 1L || is.na(nfeatures) || nfeatures < 1L) nfeatures <- 2000L

  assay_obj <- spatial_svf_clear_cache(a)
  warns <- character(0)
  res <- withCallingHandlers(
    tryCatch(
      Seurat::FindSpatiallyVariableFeatures(
        assay_obj, layer = layer, features = features,
        spatial.location = coords, selection.method = method,
        r.metric = if (identical(method, "markvariogram")) r_metric else 5,
        x.cuts = if (binned) xc else NULL,
        y.cuts = if (binned) yc else NULL,
        nfeatures = nfeatures, verbose = isTRUE(verbose)
      ),
      error = function(e) e
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  if (inherits(res, "error")) return(list(error = spatial_svf_error_message(res)))
  if (any(grepl("None of the requested features vary", warns, fixed = TRUE))) {
    return(list(error = "None of the selected features vary across the image cells in this layer. Try a different layer or other features."))
  }
  md <- tryCatch(res[[]], error = function(e) NULL)
  if (is.null(md) || !nrow(md)) {
    return(list(error = "Seurat returned no feature metadata. No feature may have varied across the selected cells."))
  }
  idx <- match(features, rownames(md))
  if (identical(method, "moransi")) {
    need <- c("MoransI_observed", "MoransI_p.value",
              "moransi.spatially.variable", "moransi.spatially.variable.rank")
    if (!all(need %in% colnames(md))) {
      return(list(error = "Seurat did not return the expected Moran's I columns. Check that the selected features are numeric and vary across cells."))
    }
    out <- data.frame(
      gene = features,
      rank = md[idx, "moransi.spatially.variable.rank"],
      spatially.variable = md[idx, "moransi.spatially.variable"],
      MoransI_observed = md[idx, "MoransI_observed"],
      MoransI_p_value = md[idx, "MoransI_p.value"],
      stringsAsFactors = FALSE
    )
  } else {
    score_col <- paste0("r.metric.", r_metric)
    need <- c(score_col, "markvariogram.spatially.variable",
              "markvariogram.spatially.variable.rank")
    if (!all(need %in% colnames(md))) {
      return(list(error = "Seurat did not return the expected mark variogram columns."))
    }
    out <- data.frame(
      gene = features,
      rank = md[idx, "markvariogram.spatially.variable.rank"],
      spatially.variable = md[idx, "markvariogram.spatially.variable"],
      r.metric = md[idx, score_col],
      stringsAsFactors = FALSE
    )
  }
  ok <- !is.na(idx) & !is.na(out$rank)
  if (identical(method, "markvariogram")) {
    ok <- ok & is.finite(out$r.metric)
  } else {
    ok <- ok & is.finite(out$MoransI_observed) & !is.na(out$MoransI_p_value)
  }
  dropped <- features[!ok]
  out <- out[ok, , drop = FALSE]
  if (!nrow(out)) {
    return(list(error = "None of the selected features varied across the image cells (all were constant or could not be scored). Try another layer or other features."))
  }
  out$rank <- as.integer(out$rank)
  out <- out[order(out$rank), , drop = FALSE]
  rownames(out) <- NULL
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  list(error = NULL, table = out, n_cells = n_cells, n_bins = n_bins,
       requested = length(features), computed = nrow(out),
       dropped = dropped, missing = missing, warnings = unique(warns),
       params = list(image = image, assay = assay, layer = layer,
                     method = method, r.metric = r_metric,
                     x.cuts = if (binned) xc else NULL,
                     y.cuts = if (binned) yc else NULL,
                     nfeatures = nfeatures, binned = binned),
       elapsed = elapsed)
}
