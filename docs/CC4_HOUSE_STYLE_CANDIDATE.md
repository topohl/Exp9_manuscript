# CC4 House-format candidate: presentation only

This candidate renders the unchanged `cc4_phase_groups_20260929_v2` frozen
scientific bundle. It does not fit the proposed formal model or add p-values.
The user confirmed on 29 September 2026 that CON cages also received grid
sessions. CON therefore is not an unexposed grid control.

## Source and output

- Renderer: `figures/candidates/cc4_phase_groups_house_candidate.R`.
- Panel library: `R/panels/cc4_phase_groups_house.R`.
- Test: `tests/testthat/test-cc4-house-candidate.R`.
- Source bundle: `source_data/MMMSociability_candidates/cc4_phase_groups_20260929_v2/`.
- Reviewed output: `results/figures/manuscript_candidates/cc4_phase_groups_nature_20260929_v2/`.

All three figures are exported as editable vector PDF/SVG and 300 dpi preview
PNG. Activity and change figures are 183 x 120 mm; the contrast figure is
183 x 145 mm. Cairo rounds PDF dimensions to whole points. Arial text is
5.5-7 pt at final size, including bold lower-case panel letters. The established
CON/RES/SUS colours, shapes and line styles are preserved. Long descriptions
are carried by the legends below. Scales match between sexes within each phase
family. These choices follow the common journal figure specifications
and their recommendations for sizing, editable text, accessible keys and compact
panel arrangement. This is formatting guidance, not a claim of journal approval.

## Legends

The legend drafts are kept with the manuscript text, in `legends/candidates/cc4_house_style_legends.md` of the paper folder.

## Reproduce into a new directory

```powershell
Rscript --vanilla figures/candidates/cc4_phase_groups_house_candidate.R 'cc4_phase_groups_20260929_v2' '<new candidate directory>'
Rscript --vanilla -e "testthat::test_file('tests/testthat/test-cc4-house-candidate.R', reporter='summary', stop_on_failure=TRUE)"
```

All rendering is downstream of the frozen bundle. Formal modelling belongs
upstream in BehavioralDynamics and requires a new scientific output and frozen
import; the existing source bundle and its descriptive intervals stay intact.
