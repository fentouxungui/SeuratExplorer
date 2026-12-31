# SeuratExplorer 0.1.14

## Plot Options: one-click Collapse all / Expand all

* Every **Plot Options** card (Dimensional Reduction Plot, Feature Plot, Violin
  Plot, Dot Plot, both Heatmaps, Ridge Plot, Cell Percentage Plot, the two
  spatial pages and Linked Spatial Plot) now carries a small collapse-all icon button in its header
  row, between the title and the chevron (double up-chevrons "Collapse all",
  double down-chevrons "Expand all"; tooltip and aria-label follow). One click
  folds every sub-menu inside the card (points & labels, highlight, legend,
  canvas, ...) and clicking again reopens them all; the click does not fold the
  card itself, and the button hides while the card is folded. Sub-menus still
  start expanded, and the button always mirrors the card: it offers "Collapse
  all" while at least one sub-menu is open, including when sub-menus are folded
  by hand. Controls that sit outside a sub-menu (for example the DimPlot
  **Plot style** selector) stay visible when everything is folded. The toggle
  runs entirely in the browser: no Shiny input is written, so no plot is
  re-rendered. The Linked Spatial Plot's appearance card is now titled **Plot
  Options** as on the other pages and shares the same button.
* `param_group_collapse()` gains `collapse_all = FALSE`; the card `<details>`
  element now carries the `id` it is passed, so the new button can address its
  own card.

## Crop Spatial Region page (spatial objects)

* New **Crop Spatial Region** page in the Explorer menu (only shown for objects that
  carry a spatial image): the tissue plot lets you drag a rectangle (or type
  `x min` / `x max` / `y min` / `y max`) to choose the region to keep, with a
  live summary of how many cells fall inside the region and how many groups
  they cover. **Crop object to region** removes the cells outside the
  rectangle from the loaded object (after a confirmation), so every other page
  - spatial and non-spatial - then works on the cropped object.
  **Restore loaded object** undoes the crop until a new dataset is loaded, and
  **Zoom plot to region** magnifies the selection before cropping. Only cells
  are removed (as with `subset()`); the stored tissue image array and the
  dimensionality-reduction coordinates are left untouched. Each crop is
  recorded in `obj@misc$SeuratExplorer$crop` so exported objects keep their
  provenance.
## Spatial Plot (BETA)

* The spatial views live in two adjacent BETA pages, **Spatial Cluster Plot**
  and **Spatial Feature Plot**, that draw spatial transcriptomics objects on
  their tissue image. Visium (V1/V2), Visium HD, Slide-seq and STARmap images
  use `SpatialDimPlot()` / `SpatialFeaturePlot()`; FOV-based imaging objects
  (Xenium, MERSCOPE, CosMx, CODEX, Atera) use `ImageDimPlot()` /
  `ImageFeaturePlot()`. Nothing is written to the object and no new dependency
  is added.
* New **Linked Spatial Plot** page (BETA): a native linked view of a
  dimensionality reduction (UMAP / t-SNE / PCA) and the tissue image. Brush a
  region in either panel or click a point to highlight the matching cells in
  both panels; hover shows the cell id and group; Reset clears the selection.
  Unselected points can be faded or drawn in grey, and the selected cells can be
  downloaded as CSV (current view as PDF). Works with Visium images (tissue
  background) and FOV images (cell centroids) without `miniUI` / `runGadget` or
  Seurat internal plotting functions.
* Linked Spatial Plot layout and appearance options: **Panel layout** places the
  UMAP and spatial panels either side by side in one row or stacked in two
  full-width rows with taller panels (the PDF download follows the chosen
  layout); **Show cluster labels** prints the group names at the median position
  of their cells in the UMAP panel (with a label size slider); and the FOV
  spatial panel gains the same **Flip axes (flip_xy)** selector as the other
  spatial pages (Default / TRUE / FALSE), which swaps the x and y axes
  (rotating the tissue 90 degrees). Brush, click and hover coordinates follow
  the flipped orientation. The **Dim 1 / Dim 2** selectors are hidden for 2-D
  embeddings (UMAP, t-SNE, ...), which always plot Dim 1 vs Dim 2, and only
  appear for reductions with more than two dimensions such as PCA.
* Each spatial page (Spatial Cluster Plot, Spatial Feature Plot, Linked
  Spatial Plot) keeps its own settings independently: Image / FOV, FOV cell
  filter, boundaries / overlap, point style, FOV appearance, legend and canvas
  are not copied between pages, so changing a control on one page cannot
  update or re-render another page. Each page has its own plot output, cache
  key and PDF file (`spatialclusterplot.pdf` / `spatialfeatureplot.pdf`).
* An **Image / FOV** selector lists every image in the object with its class
  and coordinate count (e.g. `slice1.008um` vs `slice1.polygons` of a Visium HD
  object, or `fov` vs `zoom` FOVs). The image's own assay is paired
  automatically for feature plots, because `SpatialFeaturePlot()` reads
  `DefaultAssay()`.
* **Clusters** and **Feature** modes: cluster colours reuse the custom palette
  set in Cluster Colors; genes are checked against the selected assay; only
  layers that exist in that assay are offered (a counts-only object defaults
  to `counts`); expression cutoffs are percentiles (`q` cutoffs).
* Spatial-image controls: spot size, border width, opacity, crop, tissue
  image opacity, image scale (`lowres` / `hires`; the default is matched to
  the tissue image stored in the object), and **Draw cell segmentations** for
  Visium HD polygon images. FOV controls: centroid size, dark background,
  axes, fixed aspect ratio, `flip_xy`, boundary layer(s) (centroids and/or
  segmentations, with an **Overlay multiple boundaries** option), border
  colour / width, and colours for FOV feature plots. Legend toggle, automatic
  or fixed plot size, and PDF download are included.
* **Blend** (FOV Feature mode): co-expression of exactly two genes with
  `blend.threshold` and three colours (double negative, feature 1, feature 2).
  Seurat draws the two features, their blend and a colour key panel.
  Entering anything other than two genes shows a readable message instead of
  calling Seurat.
* **Cells shown (FOV only)**: restrict the drawing to cells from selected
  groups of a metadata column; an empty selection draws all cells. Custom
  cluster colours follow the surviving levels, and Feature mode notes that
  the colour scale is recomputed on the kept cells.
* **Molecules (FOV, Spatial Cluster Plot)**: overlay molecule positions from the FOV
  molecules layer. Choose genes (matched against the image's molecule layer,
  missing names are reported), max molecules per gene, molecule size and
  opacity, optional per-gene colours, and "Hide cell colours" (`group.by = NA`).
  Note says that Seurat randomly subsamples molecules per render and that the
  overlay is not restricted by the cell filter.
* The Spatial Cluster Plot page has a **Highlight clusters** picker: selected
  groups keep their cluster colours while all other spots / cells are drawn in
  light grey. It works for Visium and FOV images and combines with the FOV cell
  filter.
* VisiumV1/V2 objects whose `scale.factors$spot` is invalid (for example it
  equals the `hires` / `lowres` scale factor, which makes Seurat's spot radius
  ~600x too small) are detected. The page shows a notice and applies a
  display-only spot size correction derived from the spot spacing; the object
  itself is never modified. Image scale guessing also understands the
  `imagecol` / `imagerow` coordinates returned by VisiumV1 images.
* Objects that store a high-resolution tissue image (e.g. 6000 x 4456 px of a
  Visium HD object) get a note that a render can take 10-35 s and that setting
  Tissue image opacity to 0 gives a fast preview; large cell-segmentation
  images get a similar note.
* Seurat errors are shown inside the plot area with the fix (for example a
  mismatched assay and image, a missing `data` layer, or an old VisiumV2
  coordinate orientation). Objects without an `images` slot show an empty
  state card instead of failing.

## Gene Based Cluster: editable output column name and replace option

* The output column name is now editable in the Actions card (default
  `<gene>_cluster`, letters/numbers/underscore only), so several
  classifications of the same gene can be kept under different names.
* A **Replace existing column if the name is already in use** checkbox allows
  the same gene to be processed again: Check reports that the column will be
  replaced, and Submit overwrites it instead of failing with "Column in use".
  Existing custom cluster colours stay attached to matching group names and
  are filled with defaults for new groups.
* Changing the gene, cutoffs or table names clears the previous Check result,
  so Submit always reflects the current preview. Download Mapping is still
  available after Submit and its file name includes the column name.

## Header GitHub menu restyled

* Header pieces are now exported as shared helpers (`explorer_header_status_item()`,
  `explorer_header_status_ui()`, `explorer_github_menu_ui()`) so
  SeuratExplorerServer renders the same header markup and shared CSS classes
  as SeuratExplorer.
* The top-right GitHub dropdown is now a custom menu without the
  “R packages on Github:” header row or the notification-count badge. Its
  panel is narrower (215 px), light blue with a subtle border/shadow and a
  small pointer, and each repository link has a hover/focus highlight plus an
  external-link icon. Links open in a new tab with `noopener noreferrer`.

## Header dataset summary vertically centred

* The current-dataset summary at the top-right of the header is now laid out
  as a 50px flex row, vertically centred with the GitHub menu icon, with
  responsive one-line truncation and a full-text hover title.

## Modals no longer add a second scrollbar slot

* Bootstrap Modal's scrollbar compensation is neutralised while a modal is
  open (`html body.modal-open { padding-right: 0 !important; }` and the same
  for fixed navbars). Because the app's vertical scrollbar permanently belongs
  to `html`, opening any `showModal(modalDialog(...))` (including the Demo Data
  loading modal and progress modals) no longer adds a 15 px body padding that
  shifted the page and looked like a second scrollbar track.

## Cell Metadata: Download button matches the Copy button

* The **Download** button on the Cell Metadata page is now placed inside the
  DataTables button bar directly beside the built-in **Copy** button. It drops
  the Bootstrap/app primary-action styling (and icon) and uses the same compact
  DataTables button style as Copy, with an 8 px gap between them.

## Search Features table: aligned layout and full-table export

* The Search Features table now uses a single client-side DataTable inside the
  `.se-dt-wrap` container, with rownames hidden, `scrollX = FALSE` and
  `autoWidth = FALSE` (matching the DEGs result tables). The header no longer
  drifts away from the FeatureName cells, and the table spans the card width.
* CSV / Excel buttons now export the complete feature table across all pages
  instead of only the 10 rows of the current page.

## Dot Plot, Heatmaps and Ridge Plot: regrouped settings and new controls

* **Dot Plot**: *Cluster Settings* is folded into *Data Selection*; *Filter
  Cells* stays as its own card. *Plot Options* is split into collapsible
  **Layout & order**, **Dots & colour**, **Dot size**, **Axes & text** and
  **Canvas** groups. New controls: **Scale expression** (passes `scale`),
  **Colour scale minimum / maximum** (`col.min` / `col.max`), **Hide dots
  below (% cells expressing)** (`dot.min`, converted to a fraction), **Scale
  dot size by** (`scale.by`: radius / size), **Minimum / Maximum size clamp**
  (`scale.min` / `scale.max`), **X-axis text angle** (0 / 45 / 90 degrees,
  replacing the old 45-degree-only rotate checkbox), and a collapsible
  **Legend** group with **Show legend** and **Legend position** (right / top /
  bottom). Right stacks the legends vertically; top / bottom place the
  Percent Expressed size legend (single row) and the horizontal Average
  Expression colour bar side by side and centered. Split-by and axis-text
  hints are corrected; when Split by is active the colour pickers are hidden
  with an explanatory note and only the size legend is shown.
* **Heatmap (cell level)**: *Cluster Settings* is folded into *Data
  Selection*; *Plot Options* gains collapsible **Colour scale**, **Group bar &
  separators**, **Cluster labels** (shown only while the group bar and cluster
  labels are enabled), **Feature labels**, **Legend** and **Canvas** groups.
  New controls: **Display minimum / maximum** (`disp.min` / `disp.max`),
  **Show group bar** (`group.bar`), **Show cluster labels** (`label`), **Draw
  lines between groups** (`draw.lines`), **Rasterize heatmap** (`raster`) and
  the **Legend** controls **Show legend** / **Legend position** (right / top /
  bottom). Top / bottom place the Identity legend (one row) and the horizontal
  Expression colour bar side by side and centered. The old "Line
  Width" control is relabelled **Group gap width (cells)** and hidden while
  group lines are off.
* **Averaged Heatmap**: *Cluster Settings* is folded into *Data Selection*;
  *Plot Options* is split into **Ordering**, **Colour scale**, **Labels &
  border** and **Canvas**. The swapped Cluster clusters / Cluster features
  hints are fixed and the labels now say *(columns)* / *(rows)*. New controls:
  **Z-score colour range minimum / maximum** (`htRange`), **Show feature
  names** (`showRowNames`) and **Draw cell borders** (`border`).
* **Ridge Plot**: *Cluster Settings* is folded into *Data Selection*; *Plot
  Options* is split into **Layout**, **Expression axis**, **Axes & text**,
  **Panels** (multi-gene) and **Canvas**. Number of columns is now shown only
  for multiple non-stacked genes. New controls: **Cluster order**
  (`sort`: metadata order / increasing / decreasing), **Log10 expression
  axis** (`log`), **Expression axis maximum** (`y.max`), **Same expression-axis
  limits** (`same.y.lims`) and **Panel title size** (`plot.title` and stacked
  facet strip titles). X/Y axis size hints now describe axis text; stacked
  plots ignore stale sort / maximum / column values.

## Violin Plot: regrouped Plot Settings and new controls

* The Violin Plot page now follows the DimPlot / FeaturePlot settings layout:
  **Cluster Settings** is folded into **Data Selection** (genes, assay, slot,
  grouping, clusters to show, split column), and **Plot Options** is split into
  collapsible sub-groups: **Layout**, **Violin shape**, **Points**, **Y axis**,
  **Axes & text**, **Legend**, **Panels** (multi-gene, non-stacked only) and
  **Canvas**.
* New controls (all using the existing single violin style):
  **Cluster order** (metadata order / increasing / decreasing mean expression,
  hidden while stacked), **Violin bandwidth (adjust)** (0.3-3, default 1),
  **Same y-axis limits** (multi-gene), **Y-axis maximum** (blank = auto;
  hidden while stacked or on a log scale), **Log10 expression axis**,
  **X-axis text angle** (0 / 45 / 90 degrees, default 0), and **Panels per
  row** for multi-gene non-stacked grids (Auto or 1-6 columns).
* Label and tooltip fixes: *Split violin* (was *Split Plot*), the **Split by**
  hint now describes splitting each cluster's violin (not facets), the
  X/Y axis size controls are labelled as axis text sizes (cluster labels /
  expression ticks), and **Point opacity** only appears while **Point size**
  is greater than 0. The **Points** sub-group is hidden while **Stack Plot**
  is ticked (Seurat stacked violins draw no jittered cells), with a short
  note in **Layout** explaining how to get the point controls back.
* Log10 expression axis now works in the stacked + flipped violin layout:
  Seurat's `MultiExIPlot()` applies `scale_x_log10()` to the identity factor
  when `flip = TRUE`; the app builds that combination with `log = FALSE`,
  adds the same `+1` pseudo-count and applies `scale_y_log10()` on the
  expression axis instead.

## Minimal arrow axes: padded axis range (DimPlot + FeaturePlot)

* The arrow-axis styles of both DimPlot and FeaturePlot now compute their
  axis range like Seurat's own plots upscaled by a margin: the floor/ceil
  range of the full embedding (Seurat FeaturePlot's `floor(min)` / `ceil(max)`
  limits) is padded by 5% of its span on each side (the same 5% that ggplot2's
  default expansion gives Seurat DimPlot). The arrows therefore start slightly
  outside the plotted cells instead of touching the outermost points, and
  split panels / genes still share one global range.
* DimPlot's arrow style now also sets matching fixed panel limits (room for
  the axis labels below / left of the arrow origin, plus a 2% top/right
  margin, expand = 0) so the labels are never clipped once the arrows move
  outward. The 5% padding is a fixed internal constant (no new UI control);
  the standard styles are unchanged.

## FeaturePlot: minimal arrow-axis style and regrouped Plot Options

* New **Plot style** selector in the FeaturePlot *Plot Options* card:
  **Standard axes** (the existing Seurat axes) or **Minimal arrow axes**
  (theme_void + bottom-left arrow pair and reduction axis names, reusing the
  DimPlot arrow helper). Gene / split-level titles are kept (centred, bold,
  sized by **Panel title size**), unlike DimPlot where the automatic title is
  hidden.
* Arrow-style controls (collapsible **Arrow axes** sub-group, shown while
  *Minimal arrow axes* is selected): **Arrow length (% of axis range)**
  (38.2), **Arrow line width** (0.6), **Arrow head length (cm)** (0.3),
  **Show axis labels**, **Axis label size** (4, only while *Show axis labels*
  is ticked) and **Draw arrows on every panel**.
* Layout in the arrow style: a single gene split by a metadata column is one
  row of panels; several genes keep Seurat's default 2-4 column grid (2-6
  genes: 2 columns, 7-9: 3, >9: 4); genes with split keep Seurat's by.col
  grid (rows = genes, columns = split levels, split-level titles on the first
  row, gene names on the right edge; with several genes split, the first panel
  of every gene row carries the arrow axes, not just the very first panel).
* Split FeaturePlots now show **one merged colorbar per gene** (patchwork
  `guides = "collect"`) in BOTH styles, replacing Seurat's default hidden
  legend for split plots. For several genes with split, each gene row is its
  own nested patchwork with its colorbar collected inside the row, so every
  gene's colorbar sits beside its own row (vertically centred on it) instead
  of the collected guides stacking at the vertical centre of the whole grid;
  split-level titles stay on the top row only.
* FeaturePlot settings are regrouped like the DimPlot page: *Data Selection*
  (gene list + hints, followed by the embedding, assay, slot, cluster
  resolution and **Split by**, moved out of Display Options) and a merged
  *Plot Options* card with collapsible **Arrow axes** (arrows style only),
  **Points & labels** (point size, point opacity, show cluster label and -
  only while ticked - label size), **Expression** (lowest / highest color and
  min / max expression cutoff), **Panels** (panel title size, applies to both
  styles) and **Canvas** (auto sizing). All input ids are unchanged.

## Single scrollbar on every page

* `html` is now the only vertical scroll container: `body` and `.wrapper` are
  set to `overflow-x: clip; overflow-y: visible`. AdminLTE leaves both with
  `overflow-y: auto`, and on pages whose content is shorter than the minimum
  height (the content-wrapper min-height is `max(window - header, sidebar
  height)`), the absolutely positioned `.main-sidebar` overhangs `.wrapper`
  by ~10 px. `.wrapper` then showed a second scrollbar with an almost
  full-height thumb right next to the document scrollbar (seen on Upload
  Data, Feature Summary, AddModuleScore, Combination Based Cluster,
  Feature Summary table, Cell Metadata, Object Structure, About and the
  DEGs page when its results are empty). The page now always has exactly
  one scrollbar, and wide content is still clipped horizontally by `clip`.

## Stable plot layout while re-rendering

* Plot outputs wrapped in `withSpinner()` now pass `hide.ui = FALSE`: while
  a plot is recalculating, the previous plot stays in place and the spinner
  is drawn on top of it, instead of hiding the output (out of document flow)
  and replacing it with a 400 px placeholder. That placeholder collapsed the
  plot card and the page by several hundred pixels on every parameter change,
  which made a second scrollbar flash at the right edge of the window and
  shifted the content by 15 px for the duration of the recalculation (all
  eight plot tabs). The page no longer jumps while parameters change.

## Dimensional Reduction Plot: minimal arrow-axis style

* New **Plot style** selector in *Plot Options*: **Standard axes** (the
  existing Seurat axes) or **Minimal arrow axes**. The arrow style replaces
  the axes with a `theme_void()` panel: two arrow segments with the reduction
  axis names (e.g. `UMAP 1` / `UMAP 2`, derived from the embedding column
  names) are drawn in the bottom-left corner in data coordinates, the
  automatic group title is hidden, and split panels are placed in a single
  row (`ncol` = number of split levels). The arrows are only drawn on the
  first panel unless **Draw arrows on every panel** is ticked.
* The arrow-style controls live in a collapsible **Arrow axes** sub-group
  right below **Plot style** (shown while *Minimal arrow axes* is selected):
  **Arrow length (% of axis range)** (default 38.2), **Arrow line width**
  (0.6), **Arrow head length (cm)** (0.3), **Show axis labels** and
  **Axis label size** (4, only while *Show axis labels* is ticked), plus
  **Draw arrows on every panel** while the plot is split.
* **Panel title size** has its own **Panels** sub-group (shown while the plot
  is split) and sets the facet strip titles in both styles (default 14 pt;
  the standard style strip titles now follow it too, replacing the previous
  ~12 pt cowplot size).
* New controls for both styles: **Point opacity** (`alpha`), **Boxed labels**
  (`label.box`), **Repel labels** (`repel`) and **Legend position**
  (right / top / bottom, shown while *Show legend* is ticked).

## Dimensional Reduction Plot: Plot Options regrouped

* **Data Selection** now also holds **Split by** (moved out of *Advanced
  Options*), matching the *Facet by* placement of the Cell Percentage Plot.
* **Display Options**, **Size Settings** and **Advanced Options** are merged
  into one **Plot Options** card, grouped under collapsible sub-headings that
  follow the figure: **Points & labels**, **Highlight**, **Legend** and
  **Canvas** (all expanded by default). **Label size** is only shown while
  **Show cluster label** is ticked. Input ids are unchanged.
* The DimPlot render now has an explicit `width` function: in *Automatically
  adjust plotting area* mode it renders at the ResizeObserver-measured
  container width (>= 30 px hysteresis, same as the Cell Percentage Plot)
  instead of the clientData width, so collapsing the settings groups or a
  scrollbar appearing can no longer trigger the endless plot re-render loop.
  A transient NULL / zero width falls back to the clientData width, then 800.

## Cell Percentage Plot: grouped-bar style

* **Plot style** selector in *Plot Options*: keep the existing stacked bars
  with alluvial flows, or switch to grouped bars (narrow bars in tight groups,
  percentages printed above the bars, no flows). In the grouped style the
  *Facet by* column becomes the colour group (legend centred on top, one bar
  per level) and a new *Level to show* selector picks the level of the
  *Fill by* column that is drawn, using the same percentages as the
  CellPercentage table. Colours come from the saved cluster colours of the
  *Facet by* column when there are any, otherwise the reference light-red /
  light-blue palette.
* The grouped style names the drawn level in the y-axis title
  (`Gcg+ cell percentage (%)`); purely numeric level names are written as
  `Level 1: cell percentage (%)` so they cannot be read as a cell count.
* The grouped style has its own Plot Options: **Bar width** and **Gap within
  group** (a group is scaled down instead of overlapping), **Y-axis upper
  limit** (Auto / 100% / Custom) and **Y-axis tick step** (10/20/25/50%).
* **Legend position** (top / right / bottom / none), **Axis text size** and
  **Axis title size** apply to both styles; the top and bottom legends are laid
  out horizontally, the right one vertically (with row spacing so the keys no
  longer touch and a gap between the legend title and the first row), and the
  flow style keeps its own defaults (right, 13.2 / 16.5 pt) while the grouped
  style defaults to top, 12.5 / 14.5 pt.
  **Show percentages** now also drives the labels of the grouped style: it
  defaults to on there and stays off for the flow style. Switching the plot
  style resets those style-dependent options to the default of that style.
* The flow style no longer emits the `stat_flow()` warning ("arguments imply
  differing number of rows") when a panel has fewer than two x-axis categories:
  the flow layer is skipped instead (the stacked columns are still drawn).
* The Cell Percentage Plot **Plot Options** are grouped under small sub-headings
  - **Bars**, **Y axis** (grouped only), **Percent labels**, **Axes & text**,
  **Legend**, **Canvas** - so the controls follow the order of the figure. The
  style-specific controls sit right below **Plot style** / **Level to show**,
  `Legend position` is only shown while **Show legend** is ticked, and the
  cluster-count hint moved next to the legend options. Every sub-group is
  collapsible (click its heading) and expanded by default.
* Fixed an endless plot re-render loop on the Cell Percentage Plot (the plot
  kept flickering between the drawn plot and the spinner). Root cause: AdminLTE
  scrolls `.wrapper` (`height: 100%; overflow-y: auto`), not the document, so
  the `html { overflow-y: scroll; scrollbar-gutter: stable; }` guard never
  covered the real scroll container. Whenever the page height hovered around
  the viewport height, the wrapper scrollbar appearing / disappearing shifted
  the content width by ~17px, which changed `clientData$output_cellratioplot_width`
  and re-triggered the auto-height plot after every render. Fixes:
  `scrollbar-gutter: stable` is now also set on `.wrapper`, and in
  automatic-size mode the plot is rendered at the ResizeObserver-measured
  container width (`cellratioplot_measured_width`, >= 30 px hysteresis, same as
  DimPlot) via an explicit `width` function, so tiny scrollbar shifts can no
  longer invalidate the plot; a transient zero / NULL width falls back to 800.
* The grouped style never draws a y-axis tick above 100%: when a bar reaches or
  approaches 100%, the ticks stop at 100% and the label of the 100% bar uses the
  extra headroom added above the 100% grid line.

## DEG analysis is now four tabs

The DEGs page is organised by question: **Cluster Markers**, **Conserved
Markers**, **Two-group DEGs** and **Sample-level (pseudobulk)**, plus the
shared **Custom Parameters** tab. Assay, test and thresholds stay in one
place and are used by every tab.

* **Conserved Markers** (new): `Seurat::FindConservedMarkers()`. The
  cluster is tested against the rest of each condition separately and the
  per-condition p-values are combined with `metap::minimump`, so a hit
  means "changed in the same direction in every condition" rather than in
  one. The panel lists the conditions it will test, runs one cluster at a
  time with progress and cancel, and reports cluster/condition pairs with
  fewer than three cells as warnings instead of dropping them silently.
  Only up-regulated markers are returned (`only.pos = TRUE`). Because the
  test runs once per condition, the running time multiplies with the
  condition count, so an estimate is shown for the model-based tests and
  `MAST` is flagged when it would take hours.
* **Sample-level (pseudobulk)** (new): cells are summed per biological
  sample and the sample becomes the unit of replication. Choose the
  sample, condition and (optionally) cluster columns, a reference level
  and a minimum cell count per profile; `DESeq2` runs on the summed
  counts, or `wilcox` / `t` on the pseudobulk values. Comparisons run one
  at a time and the run can be cancelled after the current one.
* **Two-group DEGs**: same design as before, plus covariate adjustment
  (below) and the shared parameter line.

## Covariate adjustment

* **Two-group DEGs**: covariates are passed to
  `FindMarkers(latent.vars = ...)`. In Seurat only `LR`, `negbinom` and
  `poisson` fit a design formula; `wilcox`, `wilcox_limma`, `t` and
  `MAST` do not, and Seurat's `DESeq2` implementation hard-codes
  `design = ~group`. With a covariate selected, the tests that cannot use
  it are disabled with the reason shown instead of being switched
  silently, and clearing the covariate restores them.
* Covariates must be metadata columns with at least two levels, without
  missing values, not constant in the compared cells, and not collinear
  with the group column - a covariate that is a function of the grouping
  makes the model unidentifiable (edgeR then returns `p = 1` for every
  gene with no error). These checks run before the test and are reported.
* **Sample-level (pseudobulk)**: a covariate changes the design to
  `~ covariate + condition`, which only `DESeq2` can fit on that tab;
  `wilcox` and `t` are greyed out with the same explanation.

## Test guidance

* The Test Use selector prints what the selected test actually fits, and
  **Compare the tests** expands a table of all eight tests (model, when to
  use it, pros and cons, covariate support).
* Hover hints on the DEG page name the model, the package and the cost
  where they matter.

## Feature correlation

* New **Scatter of two genes** panel: click a row in the results table (or
  enter two features) to plot them against each other, coloured by a
  metadata column, with adjustable point size and optional loess
  smoothing. Either axis can also be a numeric metadata column.

## Spatially Variable Features (DEGs Analysis)

* New **Spatially Variable Features** analysis tab and matching result tab on
  the DEGs Analysis page: ranks features by spatial patterning on the tissue
  image with Seurat `FindSpatiallyVariableFeatures()` (`moransi` or
  `markvariogram`). The analysis uses the image's cell coordinates (FOV images
  always use the centroids boundary) and can use an assay that is not the one
  Seurat pairs with the image internally (for example `SCT` on a Visium
  object).
* Features can come from the assay's `VariableFeatures` (top N), a custom
  feature list, or all features of the layer (capped at 2,000). Layers are
  taken from the assay's real non-empty layers (`scale.data` preferred, then
  `data`, then `counts`) with a note when `counts` is used.
* Optional-package checks: `moransi` requires `Rfast2` or `ape`;
  `markvariogram` requires `spatstat.explore` and `spatstat.geom` (all added to
  `Suggests`). A method whose packages are missing is not offered and is
  explained in the UI.
* Scale safeguards: an estimated distance-matrix / dense-expression-matrix
  size, a mark-variogram runtime estimate, grid binning (`x.cuts` / `y.cuts`,
  default 50 x 50, at most 10,000 bins), an un-binned limit of 12,000 cells,
  and a 2 GB dense-matrix limit. Large images (Visium HD, full Xenium) must be
  binned or use a zoom/smaller image.
* The computation runs on a local copy of the assay: cached
  `Misc(assay)$markvariogram` results and old result columns are cleared first,
  so repeating a run on already-cached features no longer fails with
  "features are not found" and results only contain the requested features.
  The loaded object is not modified.
* The result table lists feature, rank, spatially-variable flag and the
  method columns (`r.metric` or `MoransI_observed` / `MoransI_p_value`), with
  column guide, provenance line, CSV/Excel export, external gene links and
  per-run notes (requested/computed/dropped features, grid binning, warnings).
* The DEGs page title and tooltip now mention spatial features, and the
  analysis/result tabs have hover hints.
* Spatial pages (Spatial Cluster Plot, Spatial Feature Plot, Linked Spatial
  Plot) and the Spatially Variable Features analysis/result tabs are now shown
  only when the loaded object has a supported spatial image (Visium, Visium HD,
  Slide-seq, STARmap or FOV). Pure scRNA-seq objects hide them; switching to
  such an object clears stale SVF results and moves off hidden tabs. Shared
  CSS/JS lives in `explorer_global_css()` / `explorer_global_scripts()` so
  SeuratExplorerServer receives the same behaviour.

## Bug fixes

* `CheckGene()` no longer warns with "Error in strsplit: non-character
  argument" when a gene text box still holds `NULL` / `NA` while its observer
  runs (for example right after a dataset is loaded). A missing gene input is
  now read as "no gene typed" (`NA`), for all pages that parse gene input.
* Spatial Cluster Plot no longer fails with
  "Spatial plot failed: '' not found in this Seurat object" on Seurat < 6.0.0.
  That Seurat's `ImageDimPlot()` parses panel names by splitting them on "_";
  with `overlap = TRUE` (the default of "Overlay multiple boundaries into one
  plot") and a FOV name such as `fov`, the image part becomes empty. The FOV
  cluster plot now detects the old parsing and uses `overlap = FALSE` when a
  single boundary layer is drawn (same plot, no error); selecting several
  boundary layers with overlap on an older Seurat shows an actionable message
  instead, and other `not found in this Seurat object` errors get the same
  hint. The in-plot error message (`spatial_error_plot()`) is also larger and
  darker so it is readable on the plot canvas.
* Switching from a dataset whose selected reduction is absent in the newly
  loaded object (e.g. the demo data, which defaults to t-SNE, followed by a
  Visium / Xenium object that only has `pca` and `umap`) no longer prints
  "Error in [[: 'tsne' not found in this Seurat object". The DimPlot page now
  validates the selected reduction against the loaded object and falls back to
  the object's default / first reduction while the selector is being rebuilt
  (the same guard already used by the FeaturePlot page), and the Rename /
  Reorder Clusters previews share it. The DimPlot / FeaturePlot split selectors
  likewise ignore a stale split column from the previous object.
* Spatial Cluster Plot, Spatial Feature Plot and Linked Spatial Plot no longer
  share settings. The old cross-page mirroring could bounce values between the
  two copies of a control (`Cell size` 0.35 <-> 1.1, and similarly other
  sliders/checkboxes/selects), causing continuous plot re-rendering; each page
  now reads and stores only its own controls and its own Image / FOV selection.

* The Linked Spatial Plot no longer errors during startup when
  `SpatialLinkedDim1/2` have not been rendered yet (the dimension inputs are
  now validated by length before `is.na()`).
* Slot selectors (`Feature`, `Vln`, `Heatmap`, `Ridgeplot`, `Geneclusters`,
  spatial feature) no longer fail with "replacement has length zero" when the
  assay input briefly holds an assay name from a previously loaded object;
  `filter_slot()` now returns `character(0)` and the selectors skip rendering
  until the assay list catches up.
* Loading a FOV object whose default assay has no FOV (e.g. a Xenium object
  whose default assay became `SCT`) no longer prints
  "No FOV associated with assay 'SCT'"; the default FOV is now looked up
  through the assay that owns it.

## Internal

* `metap` added to `Suggests` (`FindConservedMarkers()` requires it); no
  new `Imports`, and `MAST` / `limma` / `DESeq2` remain optional.
* New helpers in `R/functions.R`: `deg_test_catalog()`,
  `deg_covariate_check()`, `deg_params_line()`, `conserved_*()` and
  `pseudobulk_*()`.