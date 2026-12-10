# SeuratExplorer 0.1.13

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

## Internal

* `metap` added to `Suggests` (`FindConservedMarkers()` requires it); no
  new `Imports`, and `MAST` / `limma` / `DESeq2` remain optional.
* New helpers in `R/functions.R`: `deg_test_catalog()`,
  `deg_covariate_check()`, `deg_params_line()`, `conserved_*()` and
  `pseudobulk_*()`.