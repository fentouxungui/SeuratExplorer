---
output: github_document
---

<!-- README.md is generated from README.Rmd. Please edit that file -->
<!-- To generate README.md for GitHub homepage: copy this file to the package root directory, set for_github parameter to TRUE, then knit. Delete the README.Rmd file from the root directory after completion -->






# SeuratExplorer

<img src="https://raw.githubusercontent.com/fentouxungui/SeuratExplorer/main/icons/svg/hex-sand.svg" height="140" align="right" alt="SeuratExplorer logo" />

<!-- badges: start -->
[![](https://www.r-pkg.org/badges/version/SeuratExplorer)](https://cran.r-project.org/package=SeuratExplorer)
[![](https://img.shields.io/badge/devel%20version-0.1.13-rossellhayes.svg)](https://github.com/fentouxungui/SeuratExplorer)
[![](http://cranlogs.r-pkg.org/badges/grand-total/SeuratExplorer)](https://cran.r-project.org/package=SeuratExplorer)
![Badge](https://hitscounter.dev/api/hit?url=https%3A%2F%2Fgithub.com%2Ffentouxungui%2FSeuratExplorer&label=Visitor&icon=github&color=%23198754&message=&style=flat&tz=Asia%2FHong_Kong)
[![](https://img.shields.io/github/languages/code-size/fentouxungui/SeuratExplorer.svg)](https://github.com/fentouxungui/SeuratExplorer)
[![Ask DeepWiki](https://img.shields.io/badge/Ask-DeepWiki-6E56CF)](https://deepwiki.com/fentouxungui/SeuratExplorer)
[![AskZreadAI](https://img.shields.io/badge/Ask_Zread-_.svg?style=flat&color=00b0aa&labelColor=000000&logo=data%3Aimage%2Fsvg%2Bxml%3Bbase64%2CPHN2ZyB3aWR0aD0iMTYiIGhlaWdodD0iMTYiIHZpZXdCb3g9IjAgMCAxNiAxNiIgZmlsbD0ibm9uZSIgeG1sbnM9Imh0dHA6Ly93d3cudzMub3JnLzIwMDAvc3ZnIj4KPHBhdGggZD0iTTQuOTYxNTYgMS42MDAxSDIuMjQxNTZDMS44ODgxIDEuNjAwMSAxLjYwMTU2IDEuODg2NjQgMS42MDE1NiAyLjI0MDFWNC45NjAxQzEuNjAxNTYgNS4zMTM1NiAxLjg4ODEgNS42MDAxIDIuMjQxNTYgNS42MDAxSDQuOTYxNTZDNS4zMTUwMiA1LjYwMDEgNS42MDE1NiA1LjMxMzU2IDUuNjAxNTYgNC45NjAxVjIuMjQwMUM1LjYwMTU2IDEuODg2NjQgNS4zMTUwMiAxLjYwMDEgNC45NjE1NiAxLjYwMDFaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik00Ljk2MTU2IDEwLjM5OTlIMi4yNDE1NkMxLjg4ODEgMTAuMzk5OSAxLjYwMTU2IDEwLjY4NjQgMS42MDE1NiAxMS4wMzk5VjEzLjc1OTlDMS42MDE1NiAxNC4xMTM0IDEuODg4MSAxNC4zOTk5IDIuMjQxNTYgMTQuMzk5OUg0Ljk2MTU2QzUuMzE1MDIgMTQuMzk5OSA1LjYwMTU2IDE0LjExMzQgNS42MDE1NiAxMy43NTk5VjExLjAzOTlDNS42MDE1NiAxMC42ODY0IDUuMzE1MDIgMTAuMzk5OSA0Ljk2MTU2IDEwLjM5OTlaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik0xMy43NTg0IDEuNjAwMUgxMS4wMzg0QzEwLjY4NSAxLjYwMDEgMTAuMzk4NCAxLjg4NjY0IDEwLjM5ODQgMi4yNDAxVjQuOTYwMUMxMC4zOTg0IDUuMzEzNTYgMTAuNjg1IDUuNjAwMSAxMS4wMzg0IDUuNjAwMUgxMy43NTg0QzE0LjExMTkgNS42MDAxIDE0LjM5ODQgNS4zMTM1NiAxNC4zOTg0IDQuOTYwMVYyLjI0MDFDMTQuMzk4NCAxLjg4NjY0IDE0LjExMTkgMS42MDAxIDEzLjc1ODQgMS42MDAxWiIgZmlsbD0iI2ZmZiIvPgo8cGF0aCBkPSJNNCAxMkwxMiA0TDQgMTJaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik00IDEyTDEyIDQiIHN0cm9rZT0iI2ZmZiIgc3Ryb2tlLXdpZHRoPSIxLjUiIHN0cm9rZS1saW5lY2FwPSJyb3VuZCIvPgo8L3N2Zz4K&logoColor=ffffff)](https://zread.ai/fentouxungui/SeuratExplorer)
<!-- badges: end -->

> A ``Shiny`` App for Exploring scRNA-seq Data Processed in ``Seurat``

A simple, one-command package which runs an interactive dashboard capable of common visualizations for single cell RNA-seq. ``SeuratExplorer`` requires a processed ``Seurat`` object, which is saved as ``rds`` or ``qs2`` file.

Essentially, ``SeuratExplorer`` provides graphical interfaces for command-line tools from ``Seurat`` and other related packages, making complex analyses accessible without programming.

## Why build this R package

> Currently, there are no comprehensive tools for visualizing Seurat analysis results that are accessible to users without programming expertise. When bioinformatics analysts hand over results to end users, those without R programming knowledge often struggle to retrieve and re-analyze the data independently. ``SeuratExplorer`` is designed to bridge this gap by enabling such users to visualize and explore analysis results through an intuitive graphical interface. The only requirement for users is to configure R and RStudio on their computers and install ``SeuratExplorer``. Alternatively, users can upload their ``Seurat object`` files to a server deployed with ``Shiny Server`` and ``SeuratExplorer`` for browser-based access.

## Available on ShinyApps Store

This app is now available on [ShinyApps Store](https://github.com/fentouxungui/ShinyApps/releases), a desktop app store for users to install, run, update, and uninstall shiny apps.

## Run app on a demo Shiny server

You can deploy this app on a Shiny Server, which allows users to visualize their data through a web interface by uploading the data to the server.

**Live Demo**: Upload an `.rds` or `.qs2` file (up to 20GB) to the [Demo Site](http://netinfo.nibs.ac.cn:666/SeuratExplorer/).

### Key Features

- **No Coding Required**: Interactive point-and-click interface for all analyses
- **Comprehensive Visualizations**: 8 plot types for exploring single-cell data
- **Multi-Assay Support**: Works with scRNA-seq, scATAC-seq, spatial, and multi-omics data
- **Flexible Analysis**: Find cluster markers, conserved markers, two-group DEGs (with optional covariates) and sample-level (pseudobulk) DEGs, explore correlations, and summarize features interactively
- **Interactive Annotation**: Rename clusters, define gene-expression-based clusters, combine cluster annotations, and compute module scores (``AddModuleScore`` or ``AUCell``) — all from the browser
- **Dataset Status in the Header**: Project name, cell and feature counts, default assay, and how many times the object has been modified in the current session
- **Publication-Ready Plots**: Download vector PDF figures sized to match the plot on screen
- **Progress and Cancel**: Long-running analyses such as cluster markers, conserved markers, sample-level DEGs, top genes and top correlations show a progress bar and can be cancelled at a safe point
- **Batch Processing**: Analyze multiple genes/clusters simultaneously
- **Real-time Results**: See changes immediately as you adjust parameters
- **Data Export**: Download analysis results in CSV/Excel format, with a two-line provenance block (timestamp and dataset, then the analysis and main parameters) above each result table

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

- R (>= 4.1.0)
- Seurat (>= 5.4.0)
- SeuratObject (>= 5.3.0)
- ggplot2 (>= 4.0.1)

## Run app on local


``` r
library(SeuratExplorer)
launchSeuratExplorer()
```

You can customize the launch behavior with additional parameters:

- `verbose`: Set to `TRUE` for debug messages (default: `FALSE`)
- `ReductionKeyWords`: Keywords for dimension reduction options (default: `c("umap","tsne","pca")`)
- `SplitOptionMaxLevel`: Maximum levels for split options (default: `12`)
- `MaxInputFileSize`: Maximum upload file size in bytes (default: `20*1024^3`, i.e., 20GB)
- `EnableObjectExport`: Whether to show the **Export Data** page (default: `TRUE`); set to `FALSE` to hide it, e.g. on a shared machine
- `DemoDataURL`: One or more URLs of the demo dataset used by the **Download and Run a demo data** button; they are tried in order until one succeeds
- `DemoDataCacheDir`: Directory used to cache the downloaded demo data (default: a per-user cache directory)
- `DemoDataMD5`: Expected MD5 checksum of the demo data; set to `NULL` to skip the integrity check


``` r
# Example with custom parameters
launchSeuratExplorer(
  verbose = TRUE,
  ReductionKeyWords = c("umap", "tsne", "pca"),
  MaxInputFileSize = 10*1024^3  # 10GB
)
```

## Plot export size

Downloaded figures are vector PDFs, so they stay sharp at any zoom. The app renders plots for a 72 dpi device while screens display at 96 dpi, so a single value cannot match both the page size and the size of the text/points inside the figure. The trade-off is controlled by the `SeuratExplorerPdfDpi` option, set before launching:

- `options(SeuratExplorerPdfDpi = 72)` (default): text and points keep the proportions seen in the browser; the PDF page is about 1.33× the on-screen size.
- `options(SeuratExplorerPdfDpi = 96)`: the PDF page matches the on-screen size; text and points appear about 1.33× larger relative to the figure.


``` r
options(SeuratExplorerPdfDpi = 96)
launchSeuratExplorer()
```

## Assay option

> [Seurat Assay](https://github.com/satijalab/seurat/wiki/Assay)
>
> The Assay class stores single cell data. For typical scRNA-seq experiments, a Seurat object will have a single Assay ("RNA"). This assay will also store multiple 'transformations' of the data, including raw counts (@counts slot), normalized data (@data slot), and scaled data for dimensional reduction (@scale.data slot).

SeuratExplorer supports assay switching, enabling compatibility with multiple data types, including:

**Single-cell Modalities:**

- **scRNA-seq**: Usually the default 'RNA' assay containing gene expression data
- **scATAC-seq**: Usually named with "ATAC" (chromatin accessibility) and "ACTIVITY" (derived gene activity scores)
- **Spatial Transcriptomics**:
  - Xenium data, usually named with 'Xenium'
  - Visium HD data, usually named with 'Visium'
  - Other spatial platforms (MERFISH, seqFISH, etc.)
- **CITE-seq**: For antibody-derived tags (ADT) data, usually named with 'ADT' or 'HTO'
- **Multi-omics**: Any custom assay types following Seurat's assay structure

**Normalization Methods:**

- **SCT assay**: Using SCTransform normalization method
- **cellbender assay**: Using cellbender background correction output
- **lsi assay**: From Latent Semantic Indexing dimensionality reduction
- Other custom normalization approaches

**Assay Slots:**

- **counts**: Stores unnormalized data such as raw counts or TPMs
- **data**: Normalized data matrix (log-normalized or other transformations)
- **scale.data**: Scaled data matrix (used for dimensional reduction and visualization)

### Assay Slot Support by Feature

Different visualization features support different assay slots:

- **Feature Plot**: Supports `counts`, `data`, `scale.data`
- **Violin Plot**: Supports `counts`, `data`, `scale.data`
- **Dot Plot**: Supports `data` slot
- **Heatmap (Cell Level)**: Supports `data`, `scale.data`
- **Heatmap (Group Level)**: Supports `data`
- **Ridge Plot**: Supports `counts`, `data`, `scale.data`
- **DEGs Analysis**: Supports `counts`, `data`
- **Top Expressed Features**: Supports `counts`
- **Feature Summary**: Supports `data`
- **Feature Correlation**: Supports `data`
- **Gene Based Cluster**: Supports `counts`, `data`
- **Module Score**: Supports `counts`, `data`

## Introduction

### Load data

- Supports ``Seurat`` objects saved as ``.rds`` or ``.qs2`` files

- Supports data processed by ``Seurat`` V5 and older versions. Note: It may take some time to update older ``Seurat`` objects when loading data

- Includes a **Download and Run a demo data** button: the demo dataset (~74 MB) is downloaded once, cached locally, and then loaded automatically on later runs

- Once a dataset is loaded, the dashboard header shows its project name, cell and feature counts, default assay, and how many times the object has been modified in the current session

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/upload-data.png" alt="plot of chunk unnamed-chunk-8" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-8</p>
</div>

### Dimensional Reduction Plot

- Supports selection of **dimensionality reduction methods** (UMAP, t-SNE, PCA, etc.)

- Supports selection of **cluster resolutions**

- Supports **split** plots

- Supports highlighting selected clusters

- Supports adjusting the height/width ratio of the plot

- Supports displaying **cluster labels**

- Supports adjusting label size

- Supports adjusting point size

- Supports downloading plots in PDF format (WYSIWYG)

**Example plots:**

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/Dimplot-1.png" alt="plot of chunk unnamed-chunk-9" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-9</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/Dimplot-2.png" alt="plot of chunk unnamed-chunk-9" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-9</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/Dimplot-1-highlight.png" alt="plot of chunk unnamed-chunk-9" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-9</p>
</div>

### Feature Plot

- Supports simultaneous display of multiple genes (gene names are case-insensitive). Tip: Paste multiple gene names directly from Excel

- Supports selection of **dimensionality reduction methods**

- Supports **split** plots

- Supports customizing colors for lowest and highest expression levels

- Supports setting minimum/maximum expression cutoff (percentile) to trim outliers

- Supports showing cluster labels and adjusting label size

- Supports adjusting point transparency (alpha)

- Supports adjusting the height/width ratio of the plot

- Supports adjusting point size

- Supports downloading plots in PDF format (WYSIWYG)

- Supports switching between assays containing any of the following slots: `counts`, `data`, `scale.data`

**Example plots:**

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/featureplot-1.png" alt="plot of chunk unnamed-chunk-10" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-10</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/featureplot-2.png" alt="plot of chunk unnamed-chunk-10" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-10</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/featureplot-3.png" alt="plot of chunk unnamed-chunk-10" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-10</p>
</div>

### Violin Plot

- Supports simultaneous display of multiple genes (gene names are case-insensitive). Tip: Paste multiple gene names directly from Excel

- Supports selection of **cluster resolutions**

- Supports **split** plots

- Supports **stacking** and **flipping** plots, with color mapping selection

- Supports adjusting point size and transparency

- Supports adjusting font sizes on x and y axes

- Supports adjusting the height/width ratio of the plot

- Supports downloading plots in PDF format (WYSIWYG)

- Supports switching between assays containing any of the following slots: `counts`, `data`, `scale.data`

**Example plots:**

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/violin-1.png" alt="plot of chunk unnamed-chunk-11" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-11</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/violin-2.png" alt="plot of chunk unnamed-chunk-11" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-11</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/violin-3.png" alt="plot of chunk unnamed-chunk-11" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-11</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/violin-4.png" alt="plot of chunk unnamed-chunk-11" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-11</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/violin-5.png" alt="plot of chunk unnamed-chunk-11" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-11</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/violin-6.png" alt="plot of chunk unnamed-chunk-11" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-11</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/violin-7.png" alt="plot of chunk unnamed-chunk-11" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-11</p>
</div>

### Dot Plot

- Supports simultaneous display of multiple genes (gene names are case-insensitive). Tip: Paste multiple gene names directly from Excel

- Supports selection of **cluster resolutions** and subsetting clusters

- Supports **split** plots

- Supports clustering clusters

- Supports rotating axes and flipping coordinates

- Supports adjusting point size and transparency

- Supports adjusting font sizes on x and y axes

- Supports adjusting the height/width ratio of the plot

- Supports downloading plots in PDF format (WYSIWYG)

- Supports switching between assays containing the `data` slot

**Example plots:**

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/dotplot.png" alt="plot of chunk unnamed-chunk-12" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-12</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/dotplot-1.png" alt="plot of chunk unnamed-chunk-12" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-12</p>
</div>

### Heatmap for cell level expression

- Supports simultaneous display of multiple genes (gene names are case-insensitive). Tip: Paste multiple gene names directly from Excel

- Supports selection of **cluster resolutions** and reordering clusters

- Supports adjusting font size, horizontal/vertical justification and rotation angle of cluster labels

- Supports adjusting the height of group bars

- Supports adjusting the line width of group bars

- Supports adjusting the font size of gene names

- Group bar colours follow the palette defined in **Cluster Colors** (the expression gradient is unchanged)

- Supports adjusting the height/width ratio of the plot

- Supports downloading plots in PDF format (WYSIWYG)

- Supports switching between assays containing the `data` or `scale.data` slots

**Example plots:**

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/heatmap-cell-level.png" alt="plot of chunk unnamed-chunk-13" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-13</p>
</div>

### Heatmap for group averaged expression

- Supports simultaneous display of multiple genes (gene names are case-insensitive). Tip: Paste multiple gene names directly from Excel

- Supports selection of **cluster resolutions** and reordering clusters

- Supports adjusting font size and rotation angle of cluster labels

- Supports clustering clusters (columns) and clustering features (rows)

- Supports adjusting the font size of gene names

- Supports adjusting the height/width ratio of the plot

- Supports downloading plots in PDF format (WYSIWYG)

- Supports switching between assays containing the `data` slot

**Example plots:**

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/heatmap-group-level.png" alt="plot of chunk unnamed-chunk-14" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-14</p>
</div>

### Ridge Plot

- Supports simultaneous display of multiple genes (gene names are case-insensitive). Tip: Paste multiple gene names directly from Excel

- Supports selection of **cluster resolutions** and reordering clusters

- Supports adjusting the number of columns

- Supports stacking plots and color mapping

- Supports adjusting font sizes on x and y axes

- Supports adjusting the height/width ratio of the plot

- Supports downloading plots in PDF format (WYSIWYG)

- Supports switching between assays containing any of the following slots: `counts`, `data`, `scale.data`

**Example plots:**

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/ridge-plot.png" alt="plot of chunk unnamed-chunk-15" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-15</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/ridge-plot-2.png" alt="plot of chunk unnamed-chunk-15" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-15</p>
</div>

### Plot Cell Percentage

- Supports faceting

- Optionally shows the percentage of each segment inside the bars (**Show percentages**), with:
  - a cutoff to hide labels for very small segments (**Hide labels below (%)**)
  - adjustable label size and decimal places (0/1/2)
  - label color: **Automatic** (black or white chosen from the segment fill color, so custom cluster colors keep the labels readable), or forced black/white
  - an option to list the hidden small segments in the plot caption (**List small segments below plot**)

- Optionally appends the number of cells to the x-axis labels, e.g. `WT (n = 1,234)` (**Show sample sizes on x-axis**); this option is hidden when faceting, because the x-axis labels are shared by panels with different cell counts

- Cells can be filtered before the percentages are calculated (**Subset Cells**): each condition picks a cluster/metadata column (e.g. `Celltype`) and one or more levels to keep, and further conditions can be added with **Add filter condition** (removed with the red minus button). Conditions are combined as an intersection (a cell must pass all of them) while the levels inside one condition are combined with `%in%`. Every level is kept by default, so the plot and the table are unchanged until a subset is applied, and the table below the plot always follows the same subset

- The table below the plot reports cell counts together with the percentage of each segment, calculated within the same groups as the plot (per sample, or per sample × facet) and with the same number of decimals, so it always matches the labels drawn in the bars

- Segment colors follow the palette selected here, or the custom cluster colors when a palette has been set in **Cluster Colors**

- Supports adjusting the height/width ratio of the plot

- Supports downloading plots in PDF format (WYSIWYG)

**Example plots:**

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/cell-ratio.png" alt="plot of chunk unnamed-chunk-16" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-16</p>
</div><div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/cell-ratio-2.png" alt="plot of chunk unnamed-chunk-16" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-16</p>
</div>

### Find Cluster Markers and DEGs Analysis

This analysis typically requires more computation time. Please wait patiently for results to complete. **Important**: Save your results before starting a new analysis, as previous results will be overwritten. Results can be downloaded in `csv` or `xlsx` format.

#### Four tabs, four questions

- **Cluster Markers**: `FindMarkers` for every cluster against the rest of the dataset. Processes one cluster at a time, with a progress bar, and can be cancelled between clusters.

- **Conserved Markers**: `FindConservedMarkers`. The cluster is tested against the rest of *each condition separately*, and the per-condition p-values are combined with `metap::minimump`. A hit therefore means "changed in the same direction in every condition", which is what makes a marker conserved rather than condition-specific. The panel lists the conditions it will test, runs one cluster at a time with progress and cancel, and reports any cluster/condition pair with fewer than 3 cells as a warning. Only up-regulated markers are returned. Because the test is run once per condition, the running time multiplies with the number of conditions: for the model-based tests an estimate is printed under the parameter line, and `MAST` is flagged when it would take hours. Assay, test and thresholds come from **Custom Parameters**; the covariate adjustment of the Two-group tab is **not** applied here, because `FindConservedMarkers()` has no `latent.vars`.

- **Two-group DEGs**: compare differential expression between two user-defined groups. You can subset cells (with one or more filter conditions, combined as an intersection) before calculating DEGs, then choose the group column and the case/control levels. By default, all cells from both groups are used. Covariates are supported (see below).

- **Sample-level (pseudobulk)**: cells are summed into one profile per biological sample before any test, so the sample - not the cell - is the unit of replication, and cells from the same donor are never treated as independent replicates. Choose the sample column, the condition column, an optional cluster column (to run the comparison inside each cluster), a reference level, and the minimum number of cells per profile (default `10`; profiles below it are dropped and reported). Tests: `DESeq2` on the summed counts (needs the `counts` slot and the `DESeq2` package), or `wilcox` / `t` on the pseudobulk values. Comparisons run one at a time and the run can be cancelled after the current one.

The two-group comparison runs as a single blocking step and cannot be interrupted once started.

#### Custom parameters

Before running the analysis you can adjust the following parameters (in the **Custom Parameters** tab). They are shared by all four tabs:

- **logFC threshold**: minimum log fold-change (default `0.1`)
- **Test Use**: `wilcox`, `wilcox_limma`, `t`, `negbinom`, `poisson`, `LR`, `MAST` (requires `MAST`), or `DESeq2` (requires `DESeq2`). Under the selector the app prints what the selected test actually fits, and **Compare the tests** expands a table of all eight (model, when to use it, pros and cons, covariate support).
- **Min Pct**: minimum expression percentage for a gene to be tested (default `0.01`)
- **Min Diff Pct**: minimum expression-percentage difference between groups (default `0`)

#### Covariate adjustment

Only tests that fit a design formula can adjust for a covariate. In Seurat that is `LR` (edgeR), `negbinom` and `poisson`; `wilcox`, `wilcox_limma`, `t` and `MAST` have no design formula, and Seurat's `DESeq2` implementation fixes `design = ~group`. The app therefore never switches the test silently:

- **Two-group DEGs**: while a covariate is selected, the tests that cannot use it are disabled and the reason is shown next to the selector; clearing the covariate re-enables them. Each covariate must be a metadata column with at least two levels, without missing values, not constant in the cells being compared, and not collinear with the group column - a covariate that is a function of the grouping makes the model unidentifiable, and edgeR then returns `p = 1` for every gene without an error. These checks run before the test and are reported instead of being left to the model.
- **Sample-level (pseudobulk)**: a covariate turns the design into `~ covariate + condition`, which only `DESeq2` can fit on this tab; `wilcox` and `t` are greyed out with the same explanation, and clearing the covariate re-enables them.

Covariates are covariates of the *comparison*, not of the clustering: a cluster column that was produced with covariates does not pass them on automatically.

#### Provenance

Above the result table a two-line provenance block shows which data and settings produced the table on screen: the first line carries the timestamp and the dataset name, the second (indented) the analysis name and the main parameters.

#### External gene annotation links (Only available for github version)

After results are shown, selecting a row in the results table reveals links to external gene databases. For **Human**, **Mouse** and **Fly**, links to GeneCards, Ensembl, HGNC, MGI, FlyBase, NCBI and UniProt are provided based on the selected feature type (Symbol, Ensembl ID, or Entrez ID).

- Supports switching between assays containing any of the following slots: `counts`, `data`

**Screen shots:**

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/DEGs-2.png" alt="plot of chunk unnamed-chunk-17" width="50%" />
<p class="caption">plot of chunk unnamed-chunk-17</p>
</div>

#### Output description

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/DEGs-4.jpg" alt="plot of chunk unnamed-chunk-18" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-18</p>
</div>

> [FindMarkers(object, ...)](https://satijalab.org/seurat/reference/findmarkers)
>
> A data.frame with a ranked list of putative markers as rows, and associated statistics as columns (p-values, ROC score, etc., depending on the test used (test.use)). The following columns are always present:
> 
> avg_logFC: log fold-change of the average expression between the two groups. Positive values indicate that the gene is more highly expressed in the first group
> 
> pct.1: The percentage of cells where the gene is detected in the first group
> 
> pct.2: The percentage of cells where the gene is detected in the second group
> 
> p_val_adj: Adjusted p-value, based on bonferroni correction using all genes in the dataset
### Top Expressed Features

Highly expressed genes can reflect the main functions of cells. There are two approaches to identifying these genes: ``Find Top Genes by Cell`` identifies genes that are highly expressed in individual cells (even if only in a few cells), while ``Find Top Genes by Accumulated UMI counts`` tends to find genes with high accumulated expression across most cells in a cluster.

- Supports assay switching

#### 1. Find Top Genes by Cell

#### How it works

**Step 1**: For each cell, identify genes with high UMI percentage. For example, if a cell has 10,000 UMIs and the ``UMI percentage cutoff`` is set to 0.01, all genes with more than 10,000 × 0.01 = 100 UMIs are considered highly expressed in that cell.

**Step 2**: Summarize these genes for each cluster. First, collect all highly expressed genes in a cluster. For each gene, count the number of cells where it is highly expressed, and calculate the mean and median UMI percentage in those highly expressed cells.


<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/Find-Top-Genes-by-Cell.jpg" alt="plot of chunk unnamed-chunk-19" width="80%" />
<p class="caption">plot of chunk unnamed-chunk-19</p>
</div>

#### Output description

- ``celltype``: The cluster name as defined by ``Choose A Cluster Resolution``

- ``total.cells``: Total number of cells in this cluster

- ``Gene``: Gene that is highly expressed in at least 1 cell in this cluster

- ``total.pos.cells``: Number of cells that express this gene

- ``total.UMI.pct``: (All UMIs of this gene) / (Total UMIs of this cluster)

- ``cut.Cells``: Number of cells that highly express this gene

- ``cut.pct.mean``: Mean expression percentage in highly expressed cells

- ``cut.pct.median``: Median expression percentage in highly expressed cells


#### 2. Find Top Genes by Accumulated UMI Counts

For each cluster, calculate the ``top n`` highly expressed genes by accumulated UMI counts. Clusters with fewer than 3 cells will be skipped.

- Supports switching between assays containing the `counts` slot

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/Find-Top-Genes-by-Mean-UMI-counts.jpg" alt="plot of chunk unnamed-chunk-20" width="80%" />
<p class="caption">plot of chunk unnamed-chunk-20</p>
</div>

#### Output description

- ``celltype``: The cluster name as defined by ``Choose A Cluster Resolution``

- ``total.cells``: Total number of cells in this cluster

- ``Gene``: The ``top n`` highly expressed genes

- ``total.pos.cells``: Number of cells that express this gene

- ``MeanUMICounts``: (Total accumulated UMI counts) / (Total cells of this cluster)

- ``PCT``: (Total accumulated UMI counts of the gene) / (Total UMIs of cluster cells)

### Feature Summary

Summarize features of interest by cluster, including positive cell percentage and mean/median expression levels.

- Supports switching between assays containing the `data` slot

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/gene-short-summary.jpg" alt="plot of chunk unnamed-chunk-21" width="80%" />
<p class="caption">plot of chunk unnamed-chunk-21</p>
</div>

#### Output description

- ``CellType``: The cluster name as defined by ``Choose A Cluster Resolution``

- ``TotalCells``: Total number of cells in this cluster

- ``Gene``: The input genes

- ``PCT``: The percentage of cells expressing this gene in this cluster

- ``Expr.mean``: The mean normalized expression in this cluster

- ``Expr.median``: The median normalized expression in this cluster

### Feature Correlation Analysis

Calculates correlation values for gene pairs within cells from a cluster. Supports both Pearson and Spearman correlation methods.

- Supports switching between assays containing the `data` slot

#### Three analysis modes

- ``Top correlated pairs``: Identifies the top **N** correlated gene pairs; set **N** in Step 2 (default `1000`, range `10`–`100000`). The search is computed in blocks of genes and can be cancelled between blocks

- ``Correlated with one gene``: Finds the most correlated genes for a user-specified gene

- ``All pairs in a gene list``: Calculates correlation values for all pairs in a user-provided gene list

#### Scatter of two genes

The results table and the scatter panel share one row of the page, so a correlation can be inspected without leaving it. Clicking a row in the results table loads that gene pair into the scatter below; two features can also be typed in by hand. Either axis can be a gene of the assay or a numeric metadata column, points can be coloured by a discrete metadata column (custom cluster colours are reused), the point size is adjustable for dense plots, and a loess curve can be added to judge whether the relation is linear.

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/featurecorrelation.jpg" alt="plot of chunk unnamed-chunk-22" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-22</p>
</div>

#### Output description

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/feature-correlation-output.jpg" alt="plot of chunk unnamed-chunk-23" width="40%" />
<p class="caption">plot of chunk unnamed-chunk-23</p>
</div>

- ``GeneA``: The first gene in a gene pair

- ``GeneB``: The second gene in a gene pair

- ``correlation``: The correlation value

**Note**: If no results are returned, this is typically because the input genes have very low expression levels. Very lowly expressed genes are removed before analysis.

### Module Score (BETA)

Score each cell with a gene set, using either Seurat's ``AddModuleScore`` or ``AUCell`` (``AUCell`` must be installed).

1. Paste gene symbols and click **Check Genes** to validate them (matched genes are kept, missing genes are reported).
2. Choose the scoring method. For ``AUCell``, set the share of top-ranked genes used to compute the AUC (default `5%`); the rankings are cached and reused for later gene sets on the same assay.
3. Enter a score name (letters, numbers and underscore only) and click **Compute Module Score**.
4. The resulting numeric score is added to the cell metadata and can be explored in Feature Plot, Violin Plot, or Ridge Plot by entering the score name as a feature.

- Supports switching between assays containing the `counts` or `data` slots

### Rename cluster names

You can rename cluster names, and changes will take effect immediately. However, the original Seurat object file is never modified. Once you close the session, the new annotations will be lost. You can download a mapping file of old names to new names and send it to a bioinformatician to request permanent changes to the Seurat object.

To rename clusters: select a cluster resolution, edit the ``New_Name`` column in the table, then click **Check** to preview the re-colored dimension-reduction plot, and finally **Update** to add the new annotation. You can download the old-to-new name mapping.

### Cluster Colors

Assign custom colors to the groups of one cluster resolution and use the same palette across plots.

1. Choose a cluster resolution.
2. Edit colors group by group, or apply one of the built-in palettes first and adjust a few. Each picker accepts any color: type a hex value (e.g. `#E41A1C`) or choose from the full color square. Groups you leave untouched keep their default colors.
3. Click **Submit** to save the palette for the session and store it in `obj@misc$SeuratExplorer$cluster_colors`, so an object exported from the app keeps its colors.

The preview shows a DimPlot drawn with the draft colors; cluster labels can be switched off. Duplicate colors are allowed but flagged with a warning. **Export colors (CSV)** writes two columns (`cluster`, `color`); **Import colors (CSV)** reads the same format, ignores groups that do not exist in the current resolution and reports them. **Remove saved colors for this resolution** clears the palette for the selected resolution.

Colors are applied to:

- **Dim Reduction Plot** (including split panels)
- **Violin Plot** (unsplit, and side-by-side split violins; split violins keep the split colors)
- **Cell Percentage Plot**
- **Ridge Plot** when ridges are colored by cluster
- **Heatmap (cell level)** group bar (the expression gradient is unchanged)
- **Average Heatmap** column annotation bar

Dot Plot and Feature Plot use continuous expression colors, so they are not affected.

**Example plots:**

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/UnitedColors.png" alt="plot of chunk unnamed-chunk-24" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-24</p>
</div>

### Gene Based Cluster (BETA)

Group cells into new clusters based on a single gene's expression level, or on a numeric metadata column such as a module score, using user-defined cutoffs.

1. Enter a gene symbol (or a numeric metadata column), select the assay/slot, and click **Generate Histogram** to plot the value distribution.
2. Enter comma-separated cutoff values and click **Apply Cutoffs** to define expression intervals.
3. Edit the group names in the classification table, then click **Check** to validate names.
4. Click **Submit** to add a new factor column (named ``<gene>_cluster``) to the cell metadata.

- Supports switching between assays containing the `counts` or `data` slots

### Combination Based Cluster (BETA)

Combine two existing cluster annotations into a single new grouping.

1. Select a first and second cluster resolution and a connector (`-`, `+`, or `_`), then click **Generate**.
2. Review the combination table (with cell counts), optionally edit the ``NewName`` column.
3. Click **Submit** to add the combined annotation as a new factor column in the cell metadata.

A mapping file can be downloaded for permanent changes to the Seurat object.

### Search Features

All features (genes) extracted from the row names of the assay can be searched.

- Supports switching between assays containing any of the following slots: `counts`, `data`, `scale.data`
- Case-insensitive search for gene/feature names
- View feature annotations for ATAC assays (requires Signac package)
- Copy multiple feature names for use in other analysis modules

### Cell Metadata

The metadata of all cells extracted from the meta.data slot of the Seurat object contains descriptive information for each cell, such as quality control metrics, cell type classifications, batch information, and experimental conditions. This metadata is crucial for organizing, filtering, integrating, and visualizing single-cell RNA-seq data.

- Supports downloading cell metadata in ``csv`` format for further analysis

<div class="figure">
<img src="C:/Users/Xi_Lab/AppData/Local/R/win-library/4.6/SeuratExplorer/extdata/www/cell-metadata.jpg" alt="plot of chunk unnamed-chunk-25" width="100%" />
<p class="caption">plot of chunk unnamed-chunk-25</p>
</div>

### Structure of Seurat Object

> The Seurat object is an S4 class in R designed to store and manage single-cell expression data and associated analyses. It is a highly structured and self-contained object, allowing for the integration of various data modalities and analytical results.

> Key Slots and their Contents:

> assays: This is a list containing one or more Assay objects. Each Assay object represents a specific type of expression data.
> Each Assay object itself contains slots like counts (raw data), data (normalized data), scale.data (scaled data), and meta.features (feature-level metadata).

> meta.data:
> A data frame storing cell-level metadata. This includes information such as the number of features detected per cell (nFeature_RNA), original identity classes (orig.ident), and can be extended with additional information (e.g., cell type annotations, sample information).

> active.assay:
> A character string indicating the name of the currently active or default assay for analysis.

> active.ident:
> Stores the active cluster identity for each cell, typically resulting from clustering analyses.

> reductions:
> A list of DimReduc objects, each representing a dimensionality reduction technique applied to the data (e.g., PCA, UMAP, tSNE). These objects store the lower-dimensional embeddings of the cells.

> graphs:
> A list of Graph objects, typically storing nearest-neighbor graphs used in clustering and other analyses.
images:
> For spatial transcriptomics data, this slot stores Image objects containing spatial image data and information linking spots to their physical locations.

> project.name:
> A character string holding the name of the project.

> misc:
> A list for storing miscellaneous information not fitting into other specific slots.

### Export Data

Download the Seurat object exactly as it exists in the current session, including metadata columns added here (Rename Clusters, Gene Based Cluster, Combination Based Cluster, Module Score). The original file on disk is never modified.

1. **Step 1 (optional) – Filter Cells**: add one or more conditions with the `+` button; each condition keeps the selected levels of a cluster/metadata column. Conditions are combined as an intersection, and two rows on the same column are intersected as well.
2. **Step 2 – Output format**: `.qs2` (compression level 0–3) or `.rds` (gzip / xz / none).
3. **Step 3 – Options**: drop `scale.data` to shrink the file, drop empty factor levels, and record the export parameters in `obj@misc$SeuratExplorer$export`.

The preview shows how many cells will be exported, how many were excluded because a filter column is `NA`, the estimated object size, and a per-level breakdown. Leaving the filters untouched exports the whole object.

Exporting copies and serializes the object, so a large object takes a while and the page stays unresponsive until the browser starts downloading.

For shared or multi-user deployments this page can be hidden with `launchSeuratExplorer(EnableObjectExport = FALSE)` (or `options(SeuratExplorerEnableObjectExport = FALSE)` before launching).

### About

You're reading the tutorial right now!

## Data Preparation Tips

### Preparing Your Seurat Object

For the best experience with SeuratExplorer, ensure your Seurat object contains:

1. **Required Elements:**
   - At least one assay with data (`RNA`, `ATAC`, etc.)
   - Dimensional reductions (`umap`, `tsne`, or `pca`)
   - Cell metadata (`meta.data` slot) with cluster information

2. **Recommended Elements:**
   - Multiple cluster resolutions (e.g., `seurat_clusters` at different resolutions)
   - Sample or batch information in metadata
   - Cell type annotations (can be added interactively in the app)
   - Quality control metrics (nCount_RNA, nFeature_RNA, percent.mt, etc.)

3. **File Formats:**
   - `.rds`: Standard R data format (smaller files, faster I/O)
   - `.qs2`: QSZ compression format (better compression for large objects)

4. **File Size Considerations:**
   - Maximum upload size: 20GB (configurable via `MaxInputFileSize` parameter)
   - For large datasets, consider subsetting or using data with fewer cells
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

A: Yes! SeuratExplorer automatically updates old Seurat objects when loading. However, for very old versions (v2 or earlier), manual update using `UpdateSeuratObject()` may be required before use.

**Q: Is my data uploaded to any server?**

A: No. When running locally (`launchSeuratExplorer()`), all data stays on your computer. Only when deployed on a Shiny Server would data be uploaded to that server.

**Q: Can I save my analysis results?**

A: Yes! Every plot can be downloaded as a vector PDF sized to match what you see in the browser (see [Plot export size](#plot-export-size)). Analysis results (DEGs, top expressed features, feature summary, feature correlation) can be downloaded as CSV or Excel files, and each result table carries a one-line record of the analysis and parameters that produced it. Cluster name mappings can also be exported.

**Q: What's the difference between the two "Top Expressed Features" methods?**

A:
- **Find Top Genes by Cell**: Identifies genes that are highly expressed in individual cells, useful for finding cell-specific markers
- **Find Top Genes by Mean UMI**: Finds genes with high average expression across all cells in a cluster, useful for identifying cluster characteristics

**Q: How do I add custom color palettes?**

A: While SeuratExplorer includes many predefined color palettes, you can use the `getColors()` function in your own R scripts to access these palettes for custom visualizations.

## Key related packages

### Core Dependencies

- [satijalab/seurat](https://github.com/satijalab/seurat): Seurat is an R toolkit for single cell genomics, developed and maintained by the Satija Lab at NYGC. SeuratExplorer builds upon Seurat's powerful analysis capabilities to provide interactive visualization.

- [rstudio/shiny](https://shiny.posit.co/): Shiny is an R package that makes it easy to build interactive web apps straight from R. SeuratExplorer uses Shiny to create its interactive dashboard.

### Visualization Dependencies

- [ggplot2](https://ggplot2.tidyverse.org/): A system for declaratively creating graphics, based on "The Grammar of Graphics". SeuratExplorer uses ggplot2 for all its visualizations.

- [ComplexHeatmap](https://jokergoo.github.io/ComplexHeatmap/reference/Heatmap.html): Bioconductor package for making complex heatmaps with annotations.

- [shinydashboard](https://rstudio.github.io/shinydashboard/): Create dashboards with Shiny. SeuratExplorer uses this for its admin-style interface.

### Related Projects

- [Hla-Lab/SeuratExplorer](https://github.com/rwcrocker/SeuratExplorer/): An interactive R shiny application for exploring scRNAseq data processed in Seurat (another implementation with similar goals).

- [junjunlab/scRNAtoolVis](https://github.com/junjunlab/scRNAtoolVis): Some useful functions to make your scRNA-seq plots more beautiful. Some code from this package has been adapted in SeuratExplorer.

- [rstudio/shiny-server](https://github.com/rstudio/shiny-server): Shiny Server is a server program that makes Shiny applications available over the web. Use this to deploy SeuratExplorer on a server for multi-user access.

## Contributing and Support

### Getting Help

- **Documentation**: See function documentation with `?function_name` in R
- **Issues**: Report bugs or request features at [GitHub Issues](https://github.com/fentouxungui/SeuratExplorer/issues)
- **WeChat**: Follow [微信公众号：分析力工厂](https://mp.weixin.qq.com/s/lpvI9OnyN95amOeVGmeyMQ) for tutorials and updates in Chinese

### Citation

If you use SeuratExplorer in your research, please cite:

```bibtex
@software{seuratexplorer2025,
  title = {SeuratExplorer: An Shiny App for Exploring scRNA-seq Data Processed in Seurat},
  author = {Zhang, Yongchao},
  year = {2025},
  url = {https://github.com/fentouxungui/SeuratExplorer},
  note = {R package version 0.1.9}
}
```

### License

This package is licensed under GPL (>= 3). See [LICENSE.md](LICENSE.md) for details.

## Acknowledgments

SeuratExplorer is built upon excellent work by:

- The Seurat development team (Satija Lab)
- The RStudio/Shiny team
- The Bioconductor community
- All contributors and users who provide feedback and suggestions

## 中文介绍

[微信公众号： 分析力工厂](https://mp.weixin.qq.com/s/lpvI9OnyN95amOeVGmeyMQ)

## Session Info


```
#> R version 4.6.1 (2026-06-24 ucrt)
#> Platform: x86_64-w64-mingw32/x64
#> Running under: Windows 11 x64 (build 26300)
#> 
#> Matrix products: default
#>   LAPACK version 3.12.1
#> 
#> locale:
#> [1] LC_COLLATE=Chinese (Simplified)_China.utf8  LC_CTYPE=Chinese (Simplified)_China.utf8   
#> [3] LC_MONETARY=Chinese (Simplified)_China.utf8 LC_NUMERIC=C                               
#> [5] LC_TIME=Chinese (Simplified)_China.utf8    
#> 
#> time zone: Asia/Shanghai
#> tzcode source: internal
#> 
#> attached base packages:
#> [1] stats     graphics  grDevices utils     datasets  methods   base     
#> 
#> other attached packages:
#> [1] SeuratExplorer_0.1.13 shiny_1.14.0         
#> 
#> loaded via a namespace (and not attached):
#>   [1] mathjaxr_2.0-0        RColorBrewer_1.1-3    rstudioapi_0.19.0     jsonlite_2.0.0       
#>   [5] shape_1.4.6.1         magrittr_2.0.5        magick_2.9.1          TH.data_1.1-5        
#>   [9] shinyjqui_0.4.1       farver_2.1.2          ragg_1.5.2            GlobalOptions_0.1.4  
#>  [13] vctrs_0.7.3           multtest_2.68.0       memoise_2.0.1         htmltools_0.5.9      
#>  [17] plotrix_3.8-14        sass_0.4.10           sctransform_0.4.3     parallelly_1.48.0    
#>  [21] KernSmooth_2.23-26    bslib_0.12.0          htmlwidgets_1.6.4     ica_1.0-3            
#>  [25] fontawesome_0.5.3     sandwich_3.1-3        plyr_1.8.9            zoo_1.9-0            
#>  [29] cachem_1.1.0          commonmark_2.0.0      igraph_2.3.3          mime_0.13            
#>  [33] lifecycle_1.0.5       iterators_1.0.14      pkgconfig_2.0.3       colourpicker_1.3.0   
#>  [37] Matrix_1.7-5          R6_2.6.1              fastmap_1.2.0         rbibutils_2.4.1      
#>  [41] future_1.75.0         clue_0.3-68           digest_0.6.39         numDeriv_2016.8-1.1  
#>  [45] colorspace_2.1-3      patchwork_1.3.2       S4Vectors_0.50.3      shinycssloaders_1.1.0
#>  [49] Seurat_6.0.0          RSpectra_0.16-2       irlba_2.3.7           textshaping_1.0.5    
#>  [53] crosstalk_1.2.2       labeling_0.4.3        progressr_1.0.0       TFisher_0.2.1        
#>  [57] httr_1.4.9            compiler_4.6.1        withr_3.0.3           doParallel_1.0.17    
#>  [61] mutoss_0.1-14         S7_0.2.2              fastDummies_1.7.6     MASS_7.3-65          
#>  [65] rjson_0.2.23          tools_4.6.1           otel_0.2.0            metap_1.14           
#>  [69] httpuv_1.6.17         future.apply_1.20.2   qqconf_1.3.2          glue_1.8.1           
#>  [73] promises_1.5.0        grid_4.6.1            Rtsne_0.17            cluster_2.1.8.2      
#>  [77] reshape2_1.4.5        generics_0.1.4        gtable_0.3.6          shinyBS_0.65.0       
#>  [81] sn_2.1.3              tidyr_1.3.2           sp_2.2-3              BiocGenerics_0.58.1  
#>  [85] RcppAnnoy_0.0.23      ggrepel_0.9.8         RANN_2.6.3            foreach_1.5.2        
#>  [89] pillar_1.11.1         markdown_2.0          stringr_1.6.0         spam_2.11-4          
#>  [93] RcppHNSW_0.7.0        later_1.4.8           splines_4.6.1         circlize_0.4.18      
#>  [97] dplyr_1.2.1           lattice_0.22-9        survival_3.8-6        tidyselect_1.2.1     
#> [101] ComplexHeatmap_2.28.0 miniUI_0.1.2          pbapply_1.7-5         knitr_1.52           
#> [105] gridExtra_2.3.1       litedown_0.11         IRanges_2.46.0        scattermore_1.2      
#> [109] stats4_4.6.1          xfun_0.60             shinydashboard_0.7.3  pls_2.9-0            
#> [113] Biobase_2.72.0        matrixStats_1.5.0     DT_0.34.0             stringi_1.8.9        
#> [117] yaml_2.3.12           shinyWidgets_0.9.1    evaluate_1.0.5        codetools_0.2-20     
#> [121] tibble_3.3.1          cli_3.6.6             uwot_0.2.5            systemfonts_1.3.2    
#> [125] xtable_1.8-8          Rdpack_2.6.6          jquerylib_0.1.4       dichromat_2.0-1      
#> [129] Rcpp_1.1.2            globals_0.19.1        png_0.1-9             parallel_4.6.1       
#> [133] ggplot2_4.0.3         dotCall64_1.2         ggalluvial_0.12.6     listenv_1.0.0        
#> [137] mvtnorm_1.5-0         scales_1.4.0          ggridges_0.5.7        SeuratObject_5.4.0   
#> [141] purrr_1.2.2           crayon_1.5.3          GetoptLong_1.1.1      rlang_1.3.0          
#> [145] multcomp_1.4-32       cowplot_1.2.0         mnormt_2.1.2          shinyjs_2.1.1
```
