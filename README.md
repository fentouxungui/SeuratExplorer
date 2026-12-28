
<!-- README.md is generated from README.Rmd. Please edit that file -->

<!-- To generate README.md for GitHub homepage: copy this file to the package root directory, set for_github parameter to TRUE, then knit. Delete the README.Rmd file from the root directory after completion -->

# SeuratExplorer

<img src="./icons/svg/hex-sand.svg" height="140" align="right" alt="SeuratExplorer logo" />

<!-- badges: start -->

[![](https://www.r-pkg.org/badges/version/SeuratExplorer)](https://cran.r-project.org/package=SeuratExplorer)
[![](https://img.shields.io/badge/devel%20version-0.1.14-rossellhayes.svg)](https://github.com/fentouxungui/SeuratExplorer)
[![](http://cranlogs.r-pkg.org/badges/grand-total/SeuratExplorer)](https://cran.r-project.org/package=SeuratExplorer)
![Badge](https://hitscounter.dev/api/hit?url=https%3A%2F%2Fgithub.com%2Ffentouxungui%2FSeuratExplorer&label=Visitor&icon=github&color=%23198754&message=&style=flat&tz=Asia%2FHong_Kong)
[![](https://img.shields.io/github/languages/code-size/fentouxungui/SeuratExplorer.svg)](https://github.com/fentouxungui/SeuratExplorer)
[![Ask
DeepWiki](https://img.shields.io/badge/Ask-DeepWiki-6E56CF)](https://deepwiki.com/fentouxungui/SeuratExplorer)
[![AskZreadAI](https://img.shields.io/badge/Ask_Zread-_.svg?style=flat&color=00b0aa&labelColor=000000&logo=data%3Aimage%2Fsvg%2Bxml%3Bbase64%2CPHN2ZyB3aWR0aD0iMTYiIGhlaWdodD0iMTYiIHZpZXdCb3g9IjAgMCAxNiAxNiIgZmlsbD0ibm9uZSIgeG1sbnM9Imh0dHA6Ly93d3cudzMub3JnLzIwMDAvc3ZnIj4KPHBhdGggZD0iTTQuOTYxNTYgMS42MDAxSDIuMjQxNTZDMS44ODgxIDEuNjAwMSAxLjYwMTU2IDEuODg2NjQgMS42MDE1NiAyLjI0MDFWNC45NjAxQzEuNjAxNTYgNS4zMTM1NiAxLjg4ODEgNS42MDAxIDIuMjQxNTYgNS42MDAxSDQuOTYxNTZDNS4zMTUwMiA1LjYwMDEgNS42MDE1NiA1LjMxMzU2IDUuNjAxNTYgNC45NjAxVjIuMjQwMUM1LjYwMTU2IDEuODg2NjQgNS4zMTUwMiAxLjYwMDEgNC45NjE1NiAxLjYwMDFaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik00Ljk2MTU2IDEwLjM5OTlIMi4yNDE1NkMxLjg4ODEgMTAuMzk5OSAxLjYwMTU2IDEwLjY4NjQgMS42MDE1NiAxMS4wMzk5VjEzLjc1OTlDMS42MDE1NiAxNC4xMTM0IDEuODg4MSAxNC4zOTk5IDIuMjQxNTYgMTQuMzk5OUg0Ljk2MTU2QzUuMzE1MDIgMTQuMzk5OSA1LjYwMTU2IDE0LjExMzQgNS42MDE1NiAxMy43NTk5VjExLjAzOTlDNS42MDE1NiAxMC42ODY0IDUuMzE1MDIgMTAuMzk5OSA0Ljk2MTU2IDEwLjM5OTlaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik0xMy43NTg0IDEuNjAwMUgxMS4wMzg0QzEwLjY4NSAxLjYwMDEgMTAuMzk4NCAxLjg4NjY0IDEwLjM5ODQgMi4yNDAxVjQuOTYwMUMxMC4zOTg0IDUuMzEzNTYgMTAuNjg1IDUuNjAwMSAxMS4wMzg0IDUuNjAwMUgxMy43NTg0QzE0LjExMTkgNS42MDAxIDE0LjM5ODQgNS4zMTM1NiAxNC4zOTg0IDQuOTYwMVYyLjI0MDFDMTQuMzk4NCAxLjg4NjY0IDE0LjExMTkgMS42MDAxIDEzLjc1ODQgMS42MDAxWiIgZmlsbD0iI2ZmZiIvPgo8cGF0aCBkPSJNNCAxMkwxMiA0TDQgMTJaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik00IDEyTDEyIDQiIHN0cm9rZT0iI2ZmZiIgc3Ryb2tlLXdpZHRoPSIxLjUiIHN0cm9rZS1saW5lY2FwPSJyb3VuZCIvPgo8L3N2Zz4K&logoColor=ffffff)](https://zread.ai/fentouxungui/SeuratExplorer)
<!-- badges: end -->

> A `Shiny` App for Exploring scRNA-seq Data Processed in `Seurat`

A simple, one-command package which runs an interactive dashboard
capable of common visualizations for single cell RNA-seq.
`SeuratExplorer` requires a processed `Seurat` object, which is saved as
`rds` or `qs2` file.

Essentially, `SeuratExplorer` provides graphical interfaces for
command-line tools from `Seurat` and other related packages, making
complex analyses accessible without programming.

## Why build this R package

> Currently, there are no comprehensive tools for visualizing Seurat
> analysis results that are accessible to users without programming
> expertise. When bioinformatics analysts hand over results to end
> users, those without R programming knowledge often struggle to
> retrieve and re-analyze the data independently. `SeuratExplorer` is
> designed to bridge this gap by enabling such users to visualize and
> explore analysis results through an intuitive graphical interface. The
> only requirement for users is to configure R and RStudio on their
> computers and install `SeuratExplorer`. Alternatively, users can
> upload their `Seurat object` files to a server deployed with
> `Shiny Server` and `SeuratExplorer` for browser-based access.

## Available on ShinyApps Store

This app is now available on [ShinyApps
Store](https://github.com/fentouxungui/ShinyApps/releases), a desktop
app store for users to install, run, update, and uninstall shiny apps.

## Run app on a demo Shiny server

You can deploy this app on a Shiny Server, which allows users to
visualize their data through a web interface by uploading the data to
the server.

**Live Demo**: Upload an `.rds` or `.qs2` file (up to 20GB) to the [Demo
Site](http://netinfo.nibs.ac.cn:666/SeuratExplorer/).

### Key Features

- **No Coding Required**: Interactive point-and-click interface for all
  analyses
- **Comprehensive Visualizations**: 10+ plot pages for exploring
  single-cell and spatial data
- **Multi-Assay Support**: Works with scRNA-seq, scATAC-seq, spatial,
  and multi-omics data
- **Spatial Transcriptomics (BETA)**: Visualize Visium / Visium HD /
  Slide-seq spots and FOV-based imaging data (Xenium, MERSCOPE, CosMx,
  CODEX, Atera) as **Spatial Cluster Plot**, **Spatial Feature Plot**
  and **Linked Spatial Plot** views; find spatially patterned genes with
  `FindSpatiallyVariableFeatures()` on the DEGs Analysis page. Spatial
  pages and the Spatially Variable Features tab appear only when the
  loaded object actually contains a supported spatial image
- **Flexible Analysis**: Find cluster markers, conserved markers,
  two-group DEGs (with optional covariates), sample-level (pseudobulk)
  DEGs and spatially variable features, explore correlations, and
  summarize features interactively
- **Interactive Annotation**: Rename clusters, define
  gene-expression-based clusters, combine cluster annotations, and
  compute module scores (`AddModuleScore` or `AUCell`) — all from the
  browser
- **Dataset Status in the Header**: Project name, cell and feature
  counts, default assay, and how many times the object has been modified
  in the current session, vertically centred with a full-text hover
  title
- **Polished, Responsive UI**: Collapsible Data Selection / Plot Options
  groups with hover explanations, single page scrollbar, stable
  auto-sized plots while recalculating, and a compact light-blue GitHub
  menu linking to the SeuratExplorer repositories
- **Publication-Ready Plots**: Download vector PDF figures sized to
  match the plot on screen
- **Progress and Cancel**: Long-running analyses such as cluster
  markers, conserved markers, sample-level DEGs, top genes and top
  correlations show a progress bar and can be cancelled at a safe point
- **Batch Processing**: Analyze multiple genes/clusters simultaneously
- **Real-time Results**: See changes immediately as you adjust
  parameters
- **Data Export**: Download analysis results in CSV/Excel format, with a
  two-line provenance block (timestamp and dataset, then the analysis
  and main parameters) above each result table

## Installation

Install the latest version from github - ***Recommended***:

``` r
if(!require(devtools)){install.packages("devtools")}
devtools::install_github("fentouxungui/SeuratExplorer", dependencies = TRUE)
```

Or install from CRAN:

``` r
# Install Bioconductor dependencies first
if (!require("BiocManager", quietly = TRUE)){
  install.packages("BiocManager")
}
BiocManager::install(c("ComplexHeatmap", "MAST", "limma", "DESeq2", "AUCell"))

# Install SeuratExplorer, presto and metap from CRAN
install.packages(c("SeuratExplorer", "presto", "metap"))
```

**System Requirements:**

- R (\>= 4.1.0)
- Seurat (\>= 5.4.0)
- SeuratObject (\>= 5.3.0)
- ggplot2 (\>= 4.0.1)

## Run app on local

``` r
library(SeuratExplorer)
launchSeuratExplorer()
```

You can customize the launch behavior with additional parameters:

- `verbose`: Set to `TRUE` for debug messages (default: `FALSE`)
- `ReductionKeyWords`: Keywords for dimension reduction options
  (default: `c("umap","tsne","pca")`)
- `SplitOptionMaxLevel`: Maximum levels for split options (default:
  `12`)
- `MaxInputFileSize`: Maximum upload file size in bytes (default:
  `20*1024^3`, i.e., 20GB)
- `EnableObjectExport`: Whether to show the **Export Data** page
  (default: `TRUE`); set to `FALSE` to hide it, e.g. on a shared machine
- `DemoDataURL`: One or more URLs of the demo dataset used by the
  **Download and Run a demo data** button; they are tried in order until
  one succeeds
- `DemoDataCacheDir`: Directory used to cache the downloaded demo data
  (default: a per-user cache directory)
- `DemoDataMD5`: Expected MD5 checksum of the demo data; set to `NULL`
  to skip the integrity check

``` r
# Example with custom parameters
launchSeuratExplorer(
  verbose = TRUE,
  ReductionKeyWords = c("umap", "tsne", "pca"),
  MaxInputFileSize = 10*1024^3  # 10GB
)
```

## Plot export size

Downloaded figures are vector PDFs, so they stay sharp at any zoom. The
app renders plots for a 72 dpi device while screens display at 96 dpi,
so a single value cannot match both the page size and the size of the
text/points inside the figure. The trade-off is controlled by the
`SeuratExplorerPdfDpi` option, set before launching:

- `options(SeuratExplorerPdfDpi = 72)` (default): text and points keep
  the proportions seen in the browser; the PDF page is about 1.33× the
  on-screen size.
- `options(SeuratExplorerPdfDpi = 96)`: the PDF page matches the
  on-screen size; text and points appear about 1.33× larger relative to
  the figure.

``` r
options(SeuratExplorerPdfDpi = 96)
launchSeuratExplorer()
```

## Assay option

> [Seurat Assay](https://github.com/satijalab/seurat/wiki/Assay)
>
> The Assay class stores single cell data. For typical scRNA-seq
> experiments, a Seurat object will have a single Assay (“RNA”). This
> assay will also store multiple ‘transformations’ of the data,
> including raw counts (@counts slot), normalized data (@data slot), and
> scaled data for dimensional reduction (@scale.data slot).

SeuratExplorer supports assay switching, enabling compatibility with
multiple data types, including:

**Single-cell Modalities:**

- **scRNA-seq**: Usually the default ‘RNA’ assay containing gene
  expression data
- **scATAC-seq**: Usually named with “ATAC” (chromatin accessibility)
  and “ACTIVITY” (derived gene activity scores)
- **Spatial Transcriptomics**:
  - Xenium data, usually named with ‘Xenium’
  - Visium HD data, usually named with ‘Visium’
  - Other spatial platforms (MERFISH, seqFISH, etc.)
- **CITE-seq**: For antibody-derived tags (ADT) data, usually named with
  ‘ADT’ or ‘HTO’
- **Multi-omics**: Any custom assay types following Seurat’s assay
  structure

**Normalization Methods:**

- **SCT assay**: Using SCTransform normalization method
- **cellbender assay**: Using cellbender background correction output
- **lsi assay**: From Latent Semantic Indexing dimensionality reduction
- Other custom normalization approaches

**Assay Slots:**

- **counts**: Stores unnormalized data such as raw counts or TPMs
- **data**: Normalized data matrix (log-normalized or other
  transformations)
- **scale.data**: Scaled data matrix (used for dimensional reduction and
  visualization)

### Assay Slot Support by Feature

Different visualization features support different assay slots:

- **Feature Plot**: Supports `counts`, `data`, `scale.data`
- **Spatial Cluster Plot**: Uses the selected image and grouping column
  (no expression layer required)
- **Spatial Feature Plot**: Supports `counts`, `data`, `scale.data` on
  the assay paired with the image
- **Linked Spatial Plot**: Uses the image coordinates and any
  dimensionality reduction (no expression layer required)
- **Violin Plot**: Supports `counts`, `data`, `scale.data`
- **Dot Plot**: Supports `data` slot
- **Heatmap (Cell Level)**: Supports `data`, `scale.data`
- **Heatmap (Group Level)**: Supports `data`
- **Ridge Plot**: Supports `counts`, `data`, `scale.data`
- **DEGs Analysis** (Cluster Markers, Conserved Markers, Two-group DEGs,
  Sample-level pseudobulk): Supports `counts`, `data`
- **Spatially Variable Features** (DEGs Analysis tab): Supports any
  non-empty layer of the selected assay (`counts`, `data`, `scale.data`;
  `scale.data` preferred, then `data`, then `counts`); `counts` is
  flagged as unnormalized
- **Top Expressed Features**: Supports `counts`
- **Feature Summary**: Supports `data`
- **Feature Correlation**: Supports `data`
- **Gene Based Cluster**: Supports `counts`, `data`
- **Module Score**: Supports `counts`, `data`

## Introduction

### Load data

- Supports `Seurat` objects saved as `.rds` or `.qs2` files

- Supports data processed by `Seurat` V5 and older versions. Note: It
  may take some time to update older `Seurat` objects when loading data

- Spatial menu entries (**Spatial Cluster Plot**, **Spatial Feature
  Plot**, **Linked Spatial Plot**) and the **Spatially Variable
  Features** tabs on the DEGs Analysis page are shown only when the
  loaded object contains a supported spatial image (Visium, Visium HD,
  Slide-seq, STARmap or FOV). Pure scRNA-seq objects hide them
  automatically; switching to a non-spatial object clears stale SVF
  results and moves off hidden tabs

- Includes a **Download and Run a demo data** button: the demo dataset
  (~74 MB) is downloaded once, cached locally, and then loaded
  automatically on later runs

- Once a dataset is loaded, the dashboard header shows its project name,
  cell and feature counts, default assay, and how many times the object
  has been modified in the current session. The summary is vertically
  centred; when the window is narrow it is truncated with an ellipsis
  and the full text appears on hover

- The GitHub icon at the top right opens a compact light-blue menu with
  links to the SeuratExplorer and SeuratExplorerServer repositories

- Opening dialogs and progress modals no longer shifts the page or
  flashes a second scrollbar slot: the permanent vertical scrollbar
  belongs to the document and Bootstrap’s modal scrollbar compensation
  is disabled

<img src="./inst/extdata/www/upload-data.png" alt="" width="100%" />

### Dimensional Reduction Plot

- Supports selection of **dimensionality reduction methods** (UMAP,
  t-SNE, PCA, etc.), **cluster resolutions**, **split** plots and
  highlighting selected clusters in **Data Selection**

- **Plot style**: **Standard axes** (the default Seurat axes) or
  **Minimal arrow axes** — a clean `theme_void()` panel with two
  bottom-left arrows and the reduction axis names (e.g. `UMAP 1` /
  `UMAP 2`), drawn from the floor/ceil embedding range padded by 5% on
  each side so the arrows sit slightly outside the cells; split panels
  are placed in a single row and only the first panel gets arrows unless
  **Draw arrows on every panel** is ticked

- Arrow style controls: **Arrow length (% of axis range)** (default
  `38.2`), **Arrow line width**, **Arrow head length (cm)**, **Show axis
  labels**, **Axis label size** and **Draw arrows on every panel**

- Supports adjusting point size and **Point opacity**, displaying
  **cluster labels** with adjustable **label size**, **Boxed labels**,
  **Repel labels**, and split-panel title size

- Supports **Show legend** and **Legend position** (right / top /
  bottom)

- Supports adjusting the height/width ratio of the plot and downloading
  plots in PDF format (WYSIWYG)

- Settings are grouped into **Data Selection** and collapsible **Plot
  Options** sub-groups (**Arrow axes**, **Points & labels**,
  **Highlight**, **Panels**, **Legend**, **Canvas**), with hover
  explanations on every parameter label

**Example plots:**

<img src="./inst/extdata/www/Dimplot-1.png" alt="" width="100%" /><img src="./inst/extdata/www/Dimplot-2.png" alt="" width="100%" /><img src="./inst/extdata/www/Dimplot-1-highlight.png" alt="" width="100%" />

### Feature Plot

- Supports simultaneous display of multiple genes (gene names are
  case-insensitive; paste multiple gene names directly from Excel),
  selection of dimensionality reduction, assay/slot, cluster resolution
  and **split** column in **Data Selection**

- **Plot style**: **Standard axes** or **Minimal arrow axes** (reusing
  the DimPlot arrow panel); gene and split-level titles are kept and
  sized with **Panel title size**, and the arrow geometry uses the 5%
  padded embedding range

- Arrow style controls: **Arrow length (% of axis range)**, **Arrow line
  width**, **Arrow head length (cm)**, **Show axis labels**, **Axis
  label size** and **Draw arrows on every panel**; in multi-gene split
  arrow plots the first panel of every gene row carries the arrow axes

- Split FeaturePlots show **one merged colorbar per gene** in both
  styles; with several split genes, each gene row gets its own colorbar
  beside that row

- Supports customizing colors for lowest and highest expression levels,
  setting minimum/maximum expression cutoffs (percentile) to trim
  outliers, showing cluster labels and label size, adjusting point size
  and opacity, and choosing the height/width ratio; WYSIWYG PDF download

- Collapsible **Plot Options** sub-groups: **Arrow axes**, **Points &
  labels**, **Expression**, **Panels** (panel title size in both styles)
  and **Canvas**

- Supports switching between assays containing any of the following
  slots: `counts`, `data`, `scale.data`

**Example plots:**

<img src="./inst/extdata/www/featureplot-1.png" alt="" width="100%" /><img src="./inst/extdata/www/featureplot-2.png" alt="" width="100%" /><img src="./inst/extdata/www/featureplot-3.png" alt="" width="100%" />

### Spatial Cluster Plot (BETA)

- Shown only when the loaded object contains a supported spatial image
  (Visium, Visium HD, Slide-seq, STARmap or FOV-based imaging data such
  as Xenium); pure scRNA-seq objects hide the spatial menu entries
  automatically
- Uses `SpatialDimPlot()` for Visium / Visium HD / Slide-seq / STARmap
  images and `ImageDimPlot()` for FOV images (Xenium, MERSCOPE, CosMx,
  CODEX, Atera)
- **Image / FOV** selector lists every image in the object with its
  class and coordinate count (e.g. 8 µm bins vs. cell polygons in Visium
  HD, or `fov` vs. `zoom` in Xenium). The image’s own assay is paired
  automatically for feature plots; for cluster plots the selected
  grouping column is used
- **Clusters**: colour spots/cells by the current identities or any
  categorical metadata column; **Highlight clusters** keeps the selected
  groups in their own colours and draws every other spot/cell in light
  grey; optional cluster labels with adjustable size and repulsion
- **Tissue coordinates**: image scale (`lowres` / `hires`, matched
  automatically to the stored tissue image), spot / cell point size,
  border width, opacity, crop, tissue image opacity, and **Draw cell
  segmentations** for Visium HD polygon images
- **FOV controls**: centroid size, dark background, axes, fixed aspect
  ratio, `flip_xy`, boundary layers (centroids and/or segmentations,
  with **Overlay multiple boundaries**), border colour/width, and
  optional **Molecules** overlay (genes from the image’s molecule layer,
  per-gene sampling, size, opacity, custom colours)
- Visium images whose stored `spot` scale factor is invalid (for example
  equal to the `hires`/`lowres` scale factor) are detected; the spot
  size is corrected for display and a note warns about the affected
  image without modifying the object
- Legend toggle, automatic or fixed plot size, and WYSIWYG PDF download;
  settings shared with **Spatial Feature Plot** so switching pages keeps
  the current image and plot options

### Spatial Feature Plot (BETA)

- Shown only for objects with a supported spatial image; uses
  `SpatialFeaturePlot()` for Visium-style images and
  `ImageFeaturePlot()` for FOV images
- Supports simultaneous display of multiple genes; only layers that
  actually exist in the selected assay are offered (`scale.data`
  preferred, then `data`, then `counts`); gene names are checked against
  the selected assay
- Supports minimum/maximum expression cutoffs (percentile), low/high
  expression colours, cluster labels and label sizing, spot/cell point
  size, stroke, opacity, crop, image scale and tissue image opacity,
  plus the same FOV controls as Spatial Cluster Plot
- On FOV images, **Blend** shows co-expression of exactly two genes with
  a blend threshold and three colours (double negative, feature 1,
  feature 2)
- Same shared settings, image selector and PDF download as **Spatial
  Cluster Plot**; each page keeps its own plot output, cache and PDF
  filename

### Linked Spatial Plot (BETA)

- A built-in linked view of a dimensionality reduction (UMAP, t-SNE,
  PCA, etc.) and the tissue image; appears only for objects with a
  supported spatial image **and** at least one dimensionality reduction
- Brush a region in either panel or click a point to select cells
  matching a whole group; the same cells are highlighted in both panels
  and the other points can be faded or drawn in grey
- Hover shows the cell id and group; **Reset selection** clears both
  panels; selected cells can be downloaded as CSV (cell, group, spatial
  x/y, reduction coordinates) and the current view as PDF
- Tissue-image background for Visium-style images (with optional crop)
  and FOV centroid view for imaging data (optional axes, dark
  background, point sizes); selection stays consistent when switching
  the image, reduction, dimensions or grouping column

### Violin Plot

- Supports simultaneous display of multiple genes (gene names are
  case-insensitive; paste multiple gene names directly from Excel),
  cluster resolution, clusters to show, split column, assay and slot
  (`counts`, `data`, `scale.data`) in **Data Selection**

- Supports **split violins** (two-level split columns only),
  **stacking** and **flipping** layouts, and color mapping for stacked
  plots; colors follow **Cluster Colors**

- Supports adjusting point size and opacity (the **Points** sub-group is
  hidden while **Stack Plot** is ticked because stacked violins do not
  draw jittered cells), X/Y axis text sizes and **X-axis text angle**
  (0° / 45° / 90°)

- Plot controls: **Cluster order** (metadata order / increasing /
  decreasing mean expression), **Violin bandwidth (adjust)** (0.3–3),
  **Same y-axis limits** for multi-gene plots, **Y-axis maximum**,
  **Log10 expression axis** and **Panels per row** (Auto or 1–6 columns)
  for non-stacked multi-gene grids

- **Log10 expression axis** uses Seurat’s `+1` pseudo-count and is
  usually not needed for the already log-normalized `data` layer; it
  also works in the stacked + flipped layout (where the log scale is
  applied to the expression axis)

- Legend controls (**Show legend**, **Legend columns**), automatic
  height/width ratio and WYSIWYG PDF download

- Plot settings are grouped into **Data Selection** and collapsible
  **Plot Options** sub-groups: **Layout**, **Violin shape**, **Points**,
  **Y axis**, **Axes & text**, **Legend**, **Panels** and **Canvas**

**Example plots:**

<img src="./inst/extdata/www/violin-1.png" alt="" width="100%" /><img src="./inst/extdata/www/violin-2.png" alt="" width="100%" /><img src="./inst/extdata/www/violin-3.png" alt="" width="100%" /><img src="./inst/extdata/www/violin-4.png" alt="" width="100%" /><img src="./inst/extdata/www/violin-5.png" alt="" width="100%" /><img src="./inst/extdata/www/violin-6.png" alt="" width="100%" /><img src="./inst/extdata/www/violin-7.png" alt="" width="100%" />

### Dot Plot

- Supports simultaneous display of multiple genes (gene names are
  case-insensitive; paste multiple gene names directly from Excel),
  cluster resolution and clusters to show, split column and assay
  (`data` layer) in **Data Selection**; optional cell filtering is kept
  in its own **Filter Cells** card

- **Dots & colour**: **Scale expression** (z-score-like scaling across
  groups), **Colour scale minimum / maximum**, **Hide dots below (%
  cells expressing)**, and lowest/highest expression colors; when
  **Split by** is active, dots are coloured by split level, colour
  pickers are hidden and only the Percent Expressed size legend is shown

- **Dot size**: **Dot scale**, **Scale dot size by** (radius / size),
  and **Minimum / Maximum size clamp** (percent expressed)

- **Layout & order**: **Flip axes** and **Cluster x-axis groups**
  (hierarchical ordering); **Axes & text**: **X-axis text angle** (0° /
  45° / 90°) and X/Y axis text sizes

- **Legend**: **Show legend** and **Legend position** (right / top /
  bottom); at top/bottom the Percent Expressed size legend (single row)
  and the horizontal Average Expression colour bar are laid out side by
  side and centered

- Collapsible **Plot Options** sub-groups: **Layout & order**, **Dots &
  colour**, **Dot size**, **Axes & text**, **Legend** and **Canvas**;
  automatic height/width ratio and WYSIWYG PDF download

- Supports switching between assays containing the `data` slot

**Example plots:**

<img src="./inst/extdata/www/dotplot.png" alt="" width="100%" /><img src="./inst/extdata/www/dotplot-1.png" alt="" width="100%" />

### Heatmap for cell level expression

- Supports simultaneous display of multiple genes (gene names are
  case-insensitive; paste multiple gene names directly from Excel),
  assay/slot (`data` or `scale.data`), cluster resolution and clusters
  to show in **Data Selection**

- **Colour scale**: **Display minimum / maximum** limits for clipping
  the colour gradient (maximum blank = Seurat default)

- **Group bar & separators**: **Show group bar**, **Cluster group bar
  height**, **Show cluster labels**, **Draw lines between groups**, and
  **Group gap width (cells)** (hidden while group lines are off);
  cluster label size, horizontal/vertical adjustment and rotation angle

- **Legend**: **Show legend** and **Legend position** (right / top /
  bottom); at top/bottom the Identity legend (one row) and the
  horizontal Expression colour bar are laid out side by side and
  centered

- **Feature labels** size, **Rasterize heatmap** (turn off for sharper
  vector cells in PDF exports) and **Canvas** automatic height/width
  ratio; WYSIWYG PDF download

- Group bar colours follow the palette defined in **Cluster Colors**
  (the expression gradient is unchanged)

- Collapsible **Plot Options** sub-groups: **Colour scale**, **Group bar
  & separators**, **Cluster labels**, **Feature labels**, **Legend** and
  **Canvas**

- Supports switching between assays containing the `data` or
  `scale.data` slots

**Example plots:**

<img src="./inst/extdata/www/heatmap-cell-level.png" alt="" width="100%" />

### Heatmap for group averaged expression

- Supports simultaneous display of multiple genes (gene names are
  case-insensitive; paste multiple gene names directly from Excel),
  assay (`data` layer), cluster resolution and clusters to show in
  **Data Selection**

- **Ordering**: **Cluster clusters (columns)** and **Cluster features
  (rows)** by hierarchical clustering

- **Colour scale**: **Z-score colour range minimum / maximum** (default
  `-2` to `2`)

- **Labels & border**: cluster text size and rotation angle, feature
  text size, **Show feature names** and **Draw cell borders**

- Supports automatic height/width ratio and WYSIWYG PDF download

- Column annotation bar colours follow **Cluster Colors**

- Collapsible **Plot Options** sub-groups: **Ordering**, **Colour
  scale**, **Labels & border** and **Canvas**

- Supports switching between assays containing the `data` slot

**Example plots:**

<img src="./inst/extdata/www/heatmap-group-level.png" alt="" width="100%" />

### Ridge Plot

- Supports simultaneous display of multiple genes (gene names are
  case-insensitive; paste multiple gene names directly from Excel),
  cluster resolution and clusters to show, assay and slot (`counts`,
  `data`, `scale.data`) in **Data Selection**

- **Layout**: **Stack Plot** and **Color By** for stacked ridges;
  **Number of columns** for multi-gene non-stacked plots (shown only
  when applicable); **Cluster order** (metadata order / increasing /
  decreasing mean expression) for non-stacked plots

- **Expression axis**: **Log10 expression axis**, **Expression axis
  maximum** and **Same expression-axis limits** for multi-gene plots

- **Axes & text**: X-axis text size (expression ticks) and Y-axis text
  size (cluster labels); **Panels**: **Panel title size** for multi-gene
  plots

- Supports automatic height/width ratio and WYSIWYG PDF download

- Collapsible **Plot Options** sub-groups: **Layout**, **Expression
  axis**, **Axes & text**, **Panels** and **Canvas**

- Supports switching between assays containing any of the following
  slots: `counts`, `data`, `scale.data`

**Example plots:**

<img src="./inst/extdata/www/ridge-plot.png" alt="" width="100%" /><img src="./inst/extdata/www/ridge-plot-2.png" alt="" width="100%" />

### Plot Cell Percentage

- Supports faceting

- **Plot style** selector in **Plot Options**:

  - **Flow** (default): stacked bars with alluvial flows between x-axis
    categories
  - **Grouped bars**: narrow bars grouped by the **Facet by** column;
    the **Level to show** selector picks the level of the **Fill by**
    column to draw, percentages are printed above the bars, and the
    y-axis title names that level (`<level> cell percentage (%)`; purely
    numeric level names become `Level N: cell percentage (%)`)

- Grouped-bar options: **Y-axis upper limit** (Auto / 100% / Custom),
  **Y-axis tick step** (10 / 20 / 25 / 50%), **Bar width** and **Gap
  within group**; ticks never exceed 100%

- Shared controls: **Legend position** (top / right / bottom / none),
  **Axis text size**, **Axis title size** and **Show percentages**;
  top/bottom legends are laid out horizontally, the right legend
  vertically with row spacing, and switching plot style resets
  style-dependent defaults (flow: right, percentages off, 13.2 / 16.5
  pt; grouped: top, percentages on, 12.5 / 14.5 pt)

- **Plot Options** are grouped into collapsible **Bars**, **Y axis**
  (grouped only), **Percent labels**, **Axes & text**, **Legend** and
  **Canvas** sub-groups

- Optionally shows the percentage of each segment inside the bars
  (**Show percentages**), with:

  - a cutoff to hide labels for very small segments (**Hide labels below
    (%)**)
  - adjustable label size and decimal places (0/1/2)
  - label color: **Automatic** (black or white chosen from the segment
    fill color, so custom cluster colors keep the labels readable), or
    forced black/white
  - an option to list the hidden small segments in the plot caption
    (**List small segments below plot**)

- Optionally appends the number of cells to the x-axis labels,
  e.g. `WT (n = 1,234)` (**Show sample sizes on x-axis**); this option
  is hidden when faceting, because the x-axis labels are shared by
  panels with different cell counts

- Cells can be filtered before the percentages are calculated (**Subset
  Cells**): each condition picks a cluster/metadata column
  (e.g. `Celltype`) and one or more levels to keep, and further
  conditions can be added with **Add filter condition** (removed with
  the red minus button). Conditions are combined as an intersection (a
  cell must pass all of them) while the levels inside one condition are
  combined with `%in%`. Every level is kept by default, so the plot and
  the table are unchanged until a subset is applied, and the table below
  the plot always follows the same subset

- The table below the plot reports cell counts together with the
  percentage of each segment, calculated within the same groups as the
  plot (per sample, or per sample × facet) and with the same number of
  decimals, so it always matches the labels drawn in the bars

- Segment colors follow the palette selected here, or the custom cluster
  colors when a palette has been set in **Cluster Colors**

- Supports adjusting the height/width ratio of the plot

- Supports downloading plots in PDF format (WYSIWYG)

**Example plots:**

<img src="./inst/extdata/www/cell-ratio.png" alt="" width="100%" /><img src="./inst/extdata/www/cell-ratio-2.png" alt="" width="100%" />

### Find Cluster Markers and DEGs Analysis

This analysis typically requires more computation time. Please wait
patiently for results to complete. **Important**: Save your results
before starting a new analysis, as previous results will be overwritten.
Results can be downloaded in `csv` or `xlsx` format.

#### Five tabs, five questions

- **Cluster Markers**: `FindMarkers` for every cluster against the rest
  of the dataset. Processes one cluster at a time, with a progress bar,
  and can be cancelled between clusters.

- **Conserved Markers**: `FindConservedMarkers`. The cluster is tested
  against the rest of *each condition separately*, and the per-condition
  p-values are combined with `metap::minimump`. A hit therefore means
  “changed in the same direction in every condition”, which is what
  makes a marker conserved rather than condition-specific. The panel
  lists the conditions it will test, runs one cluster at a time with
  progress and cancel, and reports any cluster/condition pair with fewer
  than 3 cells as a warning. Only up-regulated markers are returned.
  Because the test is run once per condition, the running time
  multiplies with the number of conditions: for the model-based tests an
  estimate is printed under the parameter line, and `MAST` is flagged
  when it would take hours. Assay, test and thresholds come from
  **Custom Parameters**; the covariate adjustment of the Two-group tab
  is **not** applied here, because `FindConservedMarkers()` has no
  `latent.vars`.

- **Two-group DEGs**: compare differential expression between two
  user-defined groups. You can subset cells (with one or more filter
  conditions, combined as an intersection) before calculating DEGs, then
  choose the group column and the case/control levels. By default, all
  cells from both groups are used. Covariates are supported (see below).

- **Sample-level (pseudobulk)**: cells are summed into one profile per
  biological sample before any test, so the sample - not the cell - is
  the unit of replication, and cells from the same donor are never
  treated as independent replicates. Choose the sample column, the
  condition column, an optional cluster column (to run the comparison
  inside each cluster), a reference level, and the minimum number of
  cells per profile (default `10`; profiles below it are dropped and
  reported). Tests: `DESeq2` on the summed counts (needs the `counts`
  slot and the `DESeq2` package), or `wilcox` / `t` on the pseudobulk
  values. Comparisons run one at a time and the run can be cancelled
  after the current one.

- **Spatially Variable Features (BETA)**: available only when the loaded
  object contains a supported spatial image (see **Spatial Cluster
  Plot**). Uses Seurat `FindSpatiallyVariableFeatures()` to rank
  genes/features by spatial patterning on the tissue image, independent
  of cluster groups. Choose the **Image / FOV** (FOV images always use
  the centroids boundary), **Assay** and **Layer**, then features from
  the assay’s `VariableFeatures` (top N), a custom feature list, or all
  features of the layer (capped at 2,000). Methods: **Moran’s I**
  (`moransi`, requires `Rfast2` or `ape`; ranked by p-value then
  `|Moran's I|`) or **Mark variogram** (`markvariogram`, requires
  `spatstat.explore` and `spatstat.geom`; ranked by `r.metric`
  ascending). Optional grid binning averages expression and coordinates
  over an `x.cuts x y.cuts` grid (default 50 x 50, at most 10,000 bins);
  an un-binned limit of 12,000 cells and a 2 GB dense-matrix limit
  protect large objects such as Visium HD and full Xenium. The
  calculation runs on a local copy of the assay (cached `markvariogram`
  results and old result columns are cleared first, so the loaded object
  is not modified). A matching result tab shows feature, rank,
  spatially-variable flag and method columns (`r.metric` or
  `MoransI_observed` / `MoransI_p_value`) with provenance, column guide,
  CSV/Excel export, external gene links and per-run notes (binning,
  dropped features, Seurat warnings).

The two-group comparison runs as a single blocking step and cannot be
interrupted once started.

#### Custom parameters

Before running the analysis you can adjust the following parameters (in
the **Custom Parameters** tab). They are shared by the four
differential-expression tabs (Cluster Markers, Conserved Markers,
Two-group DEGs, Sample-level pseudobulk); Spatially Variable Features
uses its own image/assay/layer/method settings:

- **logFC threshold**: minimum log fold-change (default `0.1`)
- **Test Use**: `wilcox`, `wilcox_limma`, `t`, `negbinom`, `poisson`,
  `LR`, `MAST` (requires `MAST`), or `DESeq2` (requires `DESeq2`). Under
  the selector the app prints what the selected test actually fits, and
  **Compare the tests** expands a table of all eight (model, when to use
  it, pros and cons, covariate support).
- **Min Pct**: minimum expression percentage for a gene to be tested
  (default `0.01`)
- **Min Diff Pct**: minimum expression-percentage difference between
  groups (default `0`)

#### Covariate adjustment

Only tests that fit a design formula can adjust for a covariate. In
Seurat that is `LR` (edgeR), `negbinom` and `poisson`; `wilcox`,
`wilcox_limma`, `t` and `MAST` have no design formula, and Seurat’s
`DESeq2` implementation fixes `design = ~group`. The app therefore never
switches the test silently:

- **Two-group DEGs**: while a covariate is selected, the tests that
  cannot use it are disabled and the reason is shown next to the
  selector; clearing the covariate re-enables them. Each covariate must
  be a metadata column with at least two levels, without missing values,
  not constant in the cells being compared, and not collinear with the
  group column - a covariate that is a function of the grouping makes
  the model unidentifiable, and edgeR then returns `p = 1` for every
  gene without an error. These checks run before the test and are
  reported instead of being left to the model.
- **Sample-level (pseudobulk)**: a covariate turns the design into
  `~ covariate + condition`, which only `DESeq2` can fit on this tab;
  `wilcox` and `t` are greyed out with the same explanation, and
  clearing the covariate re-enables them.

Covariates are covariates of the *comparison*, not of the clustering: a
cluster column that was produced with covariates does not pass them on
automatically.

#### Provenance

Above the result table a two-line provenance block shows which data and
settings produced the table on screen: the first line carries the
timestamp and the dataset name, the second (indented) the analysis name
and the main parameters.

#### External gene annotation links (Only available for github version)

After results are shown, selecting a row in the results table reveals
links to external gene databases. For **Human**, **Mouse** and **Fly**,
links to GeneCards, Ensembl, HGNC, MGI, FlyBase, NCBI and UniProt are
provided based on the selected feature type (Symbol, Ensembl ID, or
Entrez ID).

- Supports switching between assays containing any of the following
  slots: `counts`, `data` (the Spatially Variable Features tab also
  offers `scale.data` when present)

**Screen shots:**

<img src="./inst/extdata/www/DEGs-2.png" alt="" width="50%" />

#### Output description

<img src="./inst/extdata/www/DEGs-4.jpg" alt="" width="100%" />

> [FindMarkers(object,
> …)](https://satijalab.org/seurat/reference/findmarkers)
>
> A data.frame with a ranked list of putative markers as rows, and
> associated statistics as columns (p-values, ROC score, etc., depending
> on the test used (test.use)). The following columns are always
> present:
>
> avg_logFC: log fold-change of the average expression between the two
> groups. Positive values indicate that the gene is more highly
> expressed in the first group
>
> pct.1: The percentage of cells where the gene is detected in the first
> group
>
> pct.2: The percentage of cells where the gene is detected in the
> second group
>
> p_val_adj: Adjusted p-value, based on bonferroni correction using all
> genes in the dataset \### Top Expressed Features

Highly expressed genes can reflect the main functions of cells. There
are two approaches to identifying these genes: `Find Top Genes by Cell`
identifies genes that are highly expressed in individual cells (even if
only in a few cells), while `Find Top Genes by Accumulated UMI counts`
tends to find genes with high accumulated expression across most cells
in a cluster.

- Supports assay switching

#### 1. Find Top Genes by Cell

#### How it works

**Step 1**: For each cell, identify genes with high UMI percentage. For
example, if a cell has 10,000 UMIs and the `UMI percentage cutoff` is
set to 0.01, all genes with more than 10,000 × 0.01 = 100 UMIs are
considered highly expressed in that cell.

**Step 2**: Summarize these genes for each cluster. First, collect all
highly expressed genes in a cluster. For each gene, count the number of
cells where it is highly expressed, and calculate the mean and median
UMI percentage in those highly expressed cells.

<img src="./inst/extdata/www/Find-Top-Genes-by-Cell.jpg" alt="" width="80%" />

#### Output description

- `celltype`: The cluster name as defined by
  `Choose A Cluster Resolution`

- `total.cells`: Total number of cells in this cluster

- `Gene`: Gene that is highly expressed in at least 1 cell in this
  cluster

- `total.pos.cells`: Number of cells that express this gene

- `total.UMI.pct`: (All UMIs of this gene) / (Total UMIs of this
  cluster)

- `cut.Cells`: Number of cells that highly express this gene

- `cut.pct.mean`: Mean expression percentage in highly expressed cells

- `cut.pct.median`: Median expression percentage in highly expressed
  cells

#### 2. Find Top Genes by Accumulated UMI Counts

For each cluster, calculate the `top n` highly expressed genes by
accumulated UMI counts. Clusters with fewer than 3 cells will be
skipped.

- Supports switching between assays containing the `counts` slot

<img src="./inst/extdata/www/Find-Top-Genes-by-Mean-UMI-counts.jpg" alt="" width="80%" />

#### Output description

- `celltype`: The cluster name as defined by
  `Choose A Cluster Resolution`

- `total.cells`: Total number of cells in this cluster

- `Gene`: The `top n` highly expressed genes

- `total.pos.cells`: Number of cells that express this gene

- `MeanUMICounts`: (Total accumulated UMI counts) / (Total cells of this
  cluster)

- `PCT`: (Total accumulated UMI counts of the gene) / (Total UMIs of
  cluster cells)

### Feature Summary

Summarize features of interest by cluster, including positive cell
percentage and mean/median expression levels.

- Supports switching between assays containing the `data` slot

<img src="./inst/extdata/www/gene-short-summary.jpg" alt="" width="80%" />

#### Output description

- `CellType`: The cluster name as defined by
  `Choose A Cluster Resolution`

- `TotalCells`: Total number of cells in this cluster

- `Gene`: The input genes

- `PCT`: The percentage of cells expressing this gene in this cluster

- `Expr.mean`: The mean normalized expression in this cluster

- `Expr.median`: The median normalized expression in this cluster

### Feature Correlation Analysis

Calculates correlation values for gene pairs within cells from a
cluster. Supports both Pearson and Spearman correlation methods.

- Supports switching between assays containing the `data` slot

#### Three analysis modes

- `Top correlated pairs`: Identifies the top **N** correlated gene
  pairs; set **N** in Step 2 (default `1000`, range `10`–`100000`). The
  search is computed in blocks of genes and can be cancelled between
  blocks

- `Correlated with one gene`: Finds the most correlated genes for a
  user-specified gene

- `All pairs in a gene list`: Calculates correlation values for all
  pairs in a user-provided gene list

#### Scatter of two genes

The results table and the scatter panel share one row of the page, so a
correlation can be inspected without leaving it. Clicking a row in the
results table loads that gene pair into the scatter below; two features
can also be typed in by hand. Either axis can be a gene of the assay or
a numeric metadata column, points can be coloured by a discrete metadata
column (custom cluster colours are reused), the point size is adjustable
for dense plots, and a loess curve can be added to judge whether the
relation is linear.

<img src="./inst/extdata/www/featurecorrelation.jpg" alt="" width="100%" />

#### Output description

<img src="./inst/extdata/www/feature-correlation-output.jpg" alt="" width="40%" />

- `GeneA`: The first gene in a gene pair

- `GeneB`: The second gene in a gene pair

- `correlation`: The correlation value

**Note**: If no results are returned, this is typically because the
input genes have very low expression levels. Very lowly expressed genes
are removed before analysis.

### Module Score (BETA)

Score each cell with a gene set, using either Seurat’s `AddModuleScore`
or `AUCell` (`AUCell` must be installed).

1.  Paste gene symbols and click **Check Genes** to validate them
    (matched genes are kept, missing genes are reported).
2.  Choose the scoring method. For `AUCell`, set the share of top-ranked
    genes used to compute the AUC (default `5%`); the rankings are
    cached and reused for later gene sets on the same assay.
3.  Enter a score name (letters, numbers and underscore only) and click
    **Compute Module Score**.
4.  The resulting numeric score is added to the cell metadata and can be
    explored in Feature Plot, Violin Plot, or Ridge Plot by entering the
    score name as a feature.

- Supports switching between assays containing the `counts` or `data`
  slots

### Rename cluster names

You can rename cluster names, and changes will take effect immediately.
However, the original Seurat object file is never modified. Once you
close the session, the new annotations will be lost. You can download a
mapping file of old names to new names and send it to a bioinformatician
to request permanent changes to the Seurat object.

To rename clusters: select a cluster resolution, edit the `New_Name`
column in the table, then click **Check** to preview the re-colored
dimension-reduction plot, and finally **Update** to add the new
annotation. You can download the old-to-new name mapping.

### Cluster Colors

Assign custom colors to the groups of one cluster resolution and use the
same palette across plots.

1.  Choose a cluster resolution.
2.  Edit colors group by group, or apply one of the built-in palettes
    first and adjust a few. Each picker accepts any color: type a hex
    value (e.g. `#E41A1C`) or choose from the full color square. Groups
    you leave untouched keep their default colors.
3.  Click **Submit** to save the palette for the session and store it in
    `obj@misc$SeuratExplorer$cluster_colors`, so an object exported from
    the app keeps its colors.

The preview shows a DimPlot drawn with the draft colors; cluster labels
can be switched off. Duplicate colors are allowed but flagged with a
warning. **Export colors (CSV)** writes two columns (`cluster`,
`color`); **Import colors (CSV)** reads the same format, ignores groups
that do not exist in the current resolution and reports them. **Remove
saved colors for this resolution** clears the palette for the selected
resolution.

Colors are applied to:

- **Dim Reduction Plot** (including split panels)
- **Violin Plot** (unsplit, and side-by-side split violins; split
  violins keep the split colors)
- **Cell Percentage Plot**
- **Ridge Plot** when ridges are colored by cluster
- **Heatmap (cell level)** group bar (the expression gradient is
  unchanged)
- **Average Heatmap** column annotation bar

Dot Plot and Feature Plot use continuous expression colors, so they are
not affected.

**Example plots:**

<img src="./inst/extdata/www/UnitedColors.png" alt="" width="100%" />

### Gene Based Cluster (BETA)

Group cells into new clusters based on a single gene’s expression level,
or on a numeric metadata column such as a module score, using
user-defined cutoffs.

1.  Enter a gene symbol (or a numeric metadata column), select the
    assay/slot, and click **Generate Histogram** to plot the value
    distribution.
2.  Enter comma-separated cutoff values and click **Apply Cutoffs** to
    define expression intervals.
3.  Edit the group names in the classification table, then click
    **Check** to validate names.
4.  Set the **Output column name** (defaults to `<gene>_cluster`;
    letters, numbers and underscore only), then click **Submit** to add
    a new factor column to the cell metadata.

Re-running the same gene is supported: to update an annotation that
already exists, tick **Replace existing column if the name is already in
use** before **Check**; a different output column name can also be used
to keep several classifications of the same gene. Changing the gene,
cutoffs or table names clears the previous Check result, so **Check**
must be run again before **Submit**.

- Supports switching between assays containing the `counts` or `data`
  slots

### Combination Based Cluster (BETA)

Combine two existing cluster annotations into a single new grouping.

1.  Select a first and second cluster resolution and a connector (`-`,
    `+`, or `_`), then click **Generate**.
2.  Review the combination table (with cell counts), optionally edit the
    `NewName` column.
3.  Click **Submit** to add the combined annotation as a new factor
    column in the cell metadata.

A mapping file can be downloaded for permanent changes to the Seurat
object.

### Search Features

All features (genes) extracted from the row names of the assay can be
searched.

- Supports switching between assays containing any of the following
  slots: `counts`, `data`, `scale.data`
- Case-insensitive search for gene/feature names
- View feature annotations for ATAC assays (requires Signac package)
- Copy multiple feature names for use in other analysis modules
- Table header and cells stay aligned (single client-side DataTable with
  hidden row names and full-width columns, matching the DEGs result
  tables)
- **CSV / Excel** buttons export the complete feature table across all
  pages rather than only the rows currently visible on the page

### Cell Metadata

The metadata of all cells extracted from the meta.data slot of the
Seurat object contains descriptive information for each cell, such as
quality control metrics, cell type classifications, batch information,
and experimental conditions. This metadata is crucial for organizing,
filtering, integrating, and visualizing single-cell RNA-seq data.

- Supports searching and sorting the metadata table; the **Download**
  button sits beside the built-in **Copy** button with the same compact
  DataTables styling and downloads the complete metadata table as
  `cell-metadata.csv`

<img src="./inst/extdata/www/cell-metadata.jpg" alt="" width="100%" />

### Structure of Seurat Object

> The Seurat object is an S4 class in R designed to store and manage
> single-cell expression data and associated analyses. It is a highly
> structured and self-contained object, allowing for the integration of
> various data modalities and analytical results.

> Key Slots and their Contents:

> assays: This is a list containing one or more Assay objects. Each
> Assay object represents a specific type of expression data. Each Assay
> object itself contains slots like counts (raw data), data (normalized
> data), scale.data (scaled data), and meta.features (feature-level
> metadata).

> meta.data: A data frame storing cell-level metadata. This includes
> information such as the number of features detected per cell
> (nFeature_RNA), original identity classes (orig.ident), and can be
> extended with additional information (e.g., cell type annotations,
> sample information).

> active.assay: A character string indicating the name of the currently
> active or default assay for analysis.

> active.ident: Stores the active cluster identity for each cell,
> typically resulting from clustering analyses.

> reductions: A list of DimReduc objects, each representing a
> dimensionality reduction technique applied to the data (e.g., PCA,
> UMAP, tSNE). These objects store the lower-dimensional embeddings of
> the cells.

> graphs: A list of Graph objects, typically storing nearest-neighbor
> graphs used in clustering and other analyses. images: For spatial
> transcriptomics data, this slot stores Image objects containing
> spatial image data and information linking spots to their physical
> locations.

> project.name: A character string holding the name of the project.

> misc: A list for storing miscellaneous information not fitting into
> other specific slots.

### Export Data

Download the Seurat object exactly as it exists in the current session,
including metadata columns added here (Rename Clusters, Gene Based
Cluster, Combination Based Cluster, Module Score). The original file on
disk is never modified.

1.  **Step 1 (optional) – Filter Cells**: add one or more conditions
    with the `+` button; each condition keeps the selected levels of a
    cluster/metadata column. Conditions are combined as an intersection,
    and two rows on the same column are intersected as well.
2.  **Step 2 – Output format**: `.qs2` (compression level 0–3) or `.rds`
    (gzip / xz / none).
3.  **Step 3 – Options**: drop `scale.data` to shrink the file, drop
    empty factor levels, and record the export parameters in
    `obj@misc$SeuratExplorer$export`.

The preview shows how many cells will be exported, how many were
excluded because a filter column is `NA`, the estimated object size, and
a per-level breakdown. Leaving the filters untouched exports the whole
object.

Exporting copies and serializes the object, so a large object takes a
while and the page stays unresponsive until the browser starts
downloading.

For shared or multi-user deployments this page can be hidden with
`launchSeuratExplorer(EnableObjectExport = FALSE)` (or
`options(SeuratExplorerEnableObjectExport = FALSE)` before launching).

### About

You’re reading the tutorial right now!

## Data Preparation Tips

### Preparing Your Seurat Object

For the best experience with SeuratExplorer, ensure your Seurat object
contains:

1.  **Required Elements:**
    - At least one assay with data (`RNA`, `ATAC`, etc.)
    - Dimensional reductions (`umap`, `tsne`, or `pca`)
    - Cell metadata (`meta.data` slot) with cluster information
2.  **Recommended Elements:**
    - Multiple cluster resolutions (e.g., `seurat_clusters` at different
      resolutions)
    - Sample or batch information in metadata
    - Cell type annotations (can be added interactively in the app)
    - Quality control metrics (nCount_RNA, nFeature_RNA, percent.mt,
      etc.)
3.  **File Formats:**
    - `.rds`: Standard R data format (smaller files, faster I/O)
    - `.qs2`: QSZ compression format (better compression for large
      objects)
4.  **File Size Considerations:**
    - Maximum upload size: 20GB (configurable via `MaxInputFileSize`
      parameter)
    - For large datasets, consider subsetting or using data with fewer
      cells
    - Use `.qs2` format for better compression of large objects

### Example Preprocessing Code

``` r
# Basic Seurat preprocessing
library(Seurat)

# Load your data
seurat_obj <- Read10X(data.dir = "path/to/data")
seurat_obj <- CreateSeuratObject(counts = seurat_obj)

# Standard processing
seurat_obj <- NormalizeData(seurat_obj)
seurat_obj <- FindVariableFeatures(seurat_obj)
seurat_obj <- ScaleData(seurat_obj)
seurat_obj <- RunPCA(seurat_obj)
seurat_obj <- RunUMAP(seurat_obj, dims = 1:30)

# Clustering at multiple resolutions
seurat_obj <- FindNeighbors(seurat_obj, dims = 1:30)
seurat_obj <- FindClusters(seurat_obj, resolution = 0.4)
seurat_obj <- FindClusters(seurat_obj, resolution = 0.8)

# Save for SeuratExplorer
saveRDS(seurat_obj, "my_seurat_object.rds")
# or
qs2::qs_save(seurat_obj, "my_seurat_object.qs2")
```

## FAQ

**Q: Can I use SeuratExplorer with Seurat v3 objects?**

A: Yes! SeuratExplorer automatically updates old Seurat objects when
loading. However, for very old versions (v2 or earlier), manual update
using `UpdateSeuratObject()` may be required before use.

**Q: Is my data uploaded to any server?**

A: No. When running locally (`launchSeuratExplorer()`), all data stays
on your computer. Only when deployed on a Shiny Server would data be
uploaded to that server.

**Q: Can I save my analysis results?**

A: Yes! Every plot can be downloaded as a vector PDF sized to match what
you see in the browser (see [Plot export size](#plot-export-size)).
Analysis results (DEGs, top expressed features, feature summary, feature
correlation) can be downloaded as CSV or Excel files, and each result
table carries a one-line record of the analysis and parameters that
produced it. Cluster name mappings can also be exported.

**Q: What’s the difference between the two “Top Expressed Features”
methods?**

A: - **Find Top Genes by Cell**: Identifies genes that are highly
expressed in individual cells, useful for finding cell-specific
markers - **Find Top Genes by Mean UMI**: Finds genes with high average
expression across all cells in a cluster, useful for identifying cluster
characteristics

**Q: How do I add custom color palettes?**

A: While SeuratExplorer includes many predefined color palettes, you can
use the `getColors()` function in your own R scripts to access these
palettes for custom visualizations.

## Key related packages

### Core Dependencies

- [satijalab/seurat](https://github.com/satijalab/seurat): Seurat is an
  R toolkit for single cell genomics, developed and maintained by the
  Satija Lab at NYGC. SeuratExplorer builds upon Seurat’s powerful
  analysis capabilities to provide interactive visualization.

- [rstudio/shiny](https://shiny.posit.co/): Shiny is an R package that
  makes it easy to build interactive web apps straight from R.
  SeuratExplorer uses Shiny to create its interactive dashboard.

### Visualization Dependencies

- [ggplot2](https://ggplot2.tidyverse.org/): A system for declaratively
  creating graphics, based on “The Grammar of Graphics”. SeuratExplorer
  uses ggplot2 for all its visualizations.

- [ComplexHeatmap](https://jokergoo.github.io/ComplexHeatmap/reference/Heatmap.html):
  Bioconductor package for making complex heatmaps with annotations.

- [shinydashboard](https://rstudio.github.io/shinydashboard/): Create
  dashboards with Shiny. SeuratExplorer uses this for its admin-style
  interface.

### Optional spatial analysis packages

Only needed for the **Spatially Variable Features** tab; the UI checks
them at run time and disables a method whose packages are missing.

- **Moran’s I (`moransi`)**: `Rfast2` (faster, recommended) or `ape`
  (one of them is required)
- **Mark variogram (`markvariogram`)**: `spatstat.explore` and
  `spatstat.geom`

``` r
install.packages(c("Rfast2", "ape"))                 # Moran's I
install.packages(c("spatstat.explore", "spatstat.geom")) # Mark variogram
```

### Related Projects

- [Hla-Lab/SeuratExplorer](https://github.com/rwcrocker/SeuratExplorer/):
  An interactive R shiny application for exploring scRNAseq data
  processed in Seurat (another implementation with similar goals).

- [junjunlab/scRNAtoolVis](https://github.com/junjunlab/scRNAtoolVis):
  Some useful functions to make your scRNA-seq plots more beautiful.
  Some code from this package has been adapted in SeuratExplorer.

- [rstudio/shiny-server](https://github.com/rstudio/shiny-server): Shiny
  Server is a server program that makes Shiny applications available
  over the web. Use this to deploy SeuratExplorer on a server for
  multi-user access.

## Contributing and Support

### Getting Help

- **Documentation**: See function documentation with `?function_name` in
  R
- **Issues**: Report bugs or request features at [GitHub
  Issues](https://github.com/fentouxungui/SeuratExplorer/issues)
- **WeChat**: Follow
  [微信公众号：分析力工厂](https://mp.weixin.qq.com/s/lpvI9OnyN95amOeVGmeyMQ)
  for tutorials and updates in Chinese

### Citation

If you use SeuratExplorer in your research, please cite:

``` bibtex
@software{seuratexplorer2025,
  title = {SeuratExplorer: An Shiny App for Exploring scRNA-seq Data Processed in Seurat},
  author = {Zhang, Yongchao},
  year = {2025},
  url = {https://github.com/fentouxungui/SeuratExplorer},
  note = {R package version 0.1.9}
}
```

### License

This package is licensed under GPL (\>= 3). See [LICENSE.md](LICENSE.md)
for details.

## Acknowledgments

SeuratExplorer is built upon excellent work by:

- The Seurat development team (Satija Lab)
- The RStudio/Shiny team
- The Bioconductor community
- All contributors and users who provide feedback and suggestions

## 中文介绍

[微信公众号：
分析力工厂](https://mp.weixin.qq.com/s/lpvI9OnyN95amOeVGmeyMQ)

## Session Info

    #> R version 4.6.1 (2026-06-24 ucrt)
    #> Platform: x86_64-w64-mingw32/x64
    #> Running under: Windows 11 x64 (build 26300)
    #> 
    #> Matrix products: default
    #>   LAPACK version 3.12.1
    #> 
    #> locale:
    #> [1] LC_COLLATE=Chinese (Simplified)_China.utf8 
    #> [2] LC_CTYPE=Chinese (Simplified)_China.utf8   
    #> [3] LC_MONETARY=Chinese (Simplified)_China.utf8
    #> [4] LC_NUMERIC=C                               
    #> [5] LC_TIME=Chinese (Simplified)_China.utf8    
    #> 
    #> time zone: Asia/Shanghai
    #> tzcode source: internal
    #> 
    #> attached base packages:
    #> [1] stats     graphics  grDevices utils     datasets  methods   base     
    #> 
    #> loaded via a namespace (and not attached):
    #>  [1] compiler_4.6.1    fastmap_1.2.0     cli_3.6.6         tools_4.6.1      
    #>  [5] htmltools_0.5.9   otel_0.2.0        rstudioapi_0.19.0 yaml_2.3.12      
    #>  [9] rmarkdown_2.32    knitr_1.52        xfun_0.60         digest_0.6.39    
    #> [13] rlang_1.3.0       evaluate_1.0.5
