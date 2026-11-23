# Figure 3 GO atlas appendix

This appendix extends the paired curve/protein presentation of Figure 3 (the
earlier a–i panels d–i; now the curve and protein sub-panels of rows 3e–g) to every GO term
with BH FDR < 0.05 in the **SUS - RES** contrast and at least one of the seven
claim-eligible Figure 3b atlas themes. It is a display of existing GSEA and
mapped protein results, with no new enrichment or differential analysis.

The theme order follows the Figure 3b registry: RNA processing, translation,
chromatin, mitochondrial respiration, synaptic signalling, neuron projection,
and autophagy. A term assigned to two themes appears in both theme folders;
the global index identifies each distinct GO ID and theme membership. Each
term uses the spatial unit with the smallest stored SUS - RES BH FDR; ties are
resolved by dataset and spatial-unit name. The three-contrast NES strip of
the earlier a–i Figure 3 curves and the leading-edge protein rule of the
protein sub-panels of Figure 3e–g are then shown for that unit. Up to seven leading-edge genes are selected by absolute ranked statistic.
Protein BH FDR < 0.05 is marked by a black ring.
Two displayed rows meet it, both for autophagosome maturation (GO:0097352) in
CA2 SLM: Uvrag (SUS - CON) and Map1lc3a (SUS - RES).

The full atlas has a wider NES range than the three main-figure exemplars.
The appendix uses the manuscript's fixed NES colour scale
(`config/manuscript_palette.yml` `diverging_limits`, palette v3.2: full colour
at |NES| 2), the one Figure 3 uses (Extended Data 8 follows once it is
re-rendered), so colour intensity compares directly with Figure 3e–g. A term
beyond the limit takes full colour;
every strip prints its NES, and the limit and the uncapped values are stored in
each panel's source data. Protein log2 fold-change axes use one symmetric limit
per theme and are recorded in the protein source data.

The renderer is `figures/candidates/figure_03_go_atlas_appendix.R`, adjacent to the
four-term exploratory renderer. It calls `f9_gsea_curve_plot()` and
`f9_protein_zoom_plot()` from `R/panels/proteomics_panels_main.R`. The
protein function is also used by the protein sub-panels of Figure 3e–g; their
curve sub-panels are drawn by `f3a_curve()` in
`R/panels/figure3_adaptation_panels.R`, so the appendix curves keep the
earlier a–i curve design.

The source exporter is
`pRoteomics/tools/export_figure_03_go_atlas_appendix.R`. It verifies each
reconstructed curve against the stored GSEA enrichment score, NES, and FDR.
The manuscript import is frozen at
`source_data/pRoteomics/figure_03_go_atlas_appendix/` and recorded in
`source_data/pRoteomics/manifest.csv`.
Since 2026-11-23 it comes from the eight-animal tree (`proteomics_rerun_332`,
source commit 9659f50, which contains the exporter): 111 terms in 112 theme
memberships; 97 terms are shared with the earlier nine-animal export. Re-import
with `Rscript tools/import_figure_03_go_atlas_appendix.R <pRoteomics_root> [id] --replace`
(the same tool imports the two four-term candidate sources by id).

The output root is
`results/figures/manuscript_candidates/figure_03_go_atlas_appendix_v7/` (eight
animals; `_v6` is the last nine-animal render: palette
v3.2, with the protein contrasts in darkened RES / SUS / grey20 and a typographic
minus on signed axes; `_v5` is the first palette v3.2 render and `_v4` the
earlier render on a data-maximum NES range of 3.4). `_v1` to `_v5` were moved on
2026-10-07 to `Analysis/_archive_ms_results_20261007/` beside this repository.
Its global `theme_term_index.csv` lists every displayed membership.
Each `theme_XX_...` folder has:

- `figures/`: a multipage PDF with one paired curve/protein column per
  term, plus editable SVG files for individual terms;
- `data/`: a theme index, regional exact-term inventory, and per-term
  running-curve, protein, and panel source CSVs.

The regional inventory contains the stored term–unit–contrast occurrences.
One possible cell for GO:0006396 is absent from that inventory and is not
backfilled: CA2 SLM neuropil, SUS - CON.

Run from the manuscript repository root:

```powershell
Rscript figures/candidates/figure_03_go_atlas_appendix.R
```

The output directory must not exist, so reruns require a new candidate name
or an explicit output-directory argument. This appendix is a candidate
manuscript supplement; it does not replace the approved Figure 3 panels.
