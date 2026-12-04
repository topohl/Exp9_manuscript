# Where things live

Written 2026-10-15. This page says where each class of Exp9 result is produced, how it reaches this repository, and what does not reach it yet. The statistics are never computed here.

## The master text

The Word file `C:\Users\topohl\Documents\Research\Exp9-SIS\Manuscript\manuscript_resiliencandsusceptibility.docx` is the master text (moved from `S:\Lab_Member\Tobi\Paper\E9SIS` on 2026-11-23). Text the figure code writes for the manuscript (legend text, figure story, known issues) goes to its `figure_text\` folder (`path_text()` in `R/paths.R`), and the text-review tools and their notes are kept in `Review-and-Notes\figure_text_review\` there. Its snapshots, the claims register, notes (including the older markdown draft and the statement tables keyed to it) and the legend drafts are kept in that folder (its `README.md` explains them), not in this repository. Tools read the folder through `paper_path()` in `R/paths.R`; no test does. Two deliverables are built into it from the promoted figures and the pinned bundles: `source_data/<figure>.xlsx` (one sheet per panel; `tools/build_source_data.R`) and `stats.xlsx` (the statistics by figure, the text-only numbers, sensitivity analyses, other analyses and group sizes; `tools/build_stats.R` from `figures/contracts/stats_map.csv`).

## From source to manuscript

| What | Produced in | Enters this repository as | Rendered by |
|---|---|---|---|
| Figure 1 (home-cage RFID behaviour, CombZ, prediction) | MMMSociability (`Analysis/Behavior/RFID` holds its outputs) | frozen bundles `ebb_v106_20261103_d4f3b7c` and `fsb_v13_20261104_cac8b03` (outcome version ov6) under `source_data/MMMSociability/` | `figures/scripts/figure_01_panels.R`, entry point `figures/scripts/figure_01.R` |
| Figures 2 and 3; Extended Data 6 to 10 | pRoteomics, the eight-animal tree `Analysis/proteomics_trees/proteomics_rerun_332` (3 CON, 3 RES, 2 SUS; the record since 2026-11-21; the nine-animal tree `Analysis/proteomics_trees/old/proteomics_original` is the earlier analysis) | `source_data/pRoteomics/` with `manifest.csv`; every proteomic figure input: copied by `tools/import_primary_inputs.R`, recorded with SHA-256 and commit in `provenance/source_manifests/primary_inputs.csv` | the `final_truth_v9` renderers in `figures/`, per-panel source data under `figures/main/source_data/` and `figures/extended_data/source_data/` |
| Extended Data 4 (home-cage record) | MMMSociability (post hoc run 29f) | the same frozen bundles as Figure 1 | `figures/scripts/extended_data_homecage_panels.R` |
| Extended Data 5 (behaviour models) | MMMSociability | the same frozen bundles as Figure 1 | `figures/scripts/extended_data_behaviour_panels.R` |
| Withheld (Extended Data 4 and 7 before 2026-10-20) | | | withheld; registry ids `withheld_wgcna`, `withheld_identity_locations` |
| Extended Data 1 to 3 (conventional tests, physiology, heterogeneity, locomotion; manual versus automated scoring; habituation trials) | SISanalyzer (`Analysis/Behavior/All_tests`, `Analysis/Behavior/Validation`, `Analysis/Physiology`, `Analysis/Resilience`) | frozen bundle `ctp_v22_20261123_022490a` under `source_data/SISanalyzer/` | `figures/scripts/extended_data_conventional_tests.R`, per-panel source data under `figures/extended_data/source_data/`; see `CONVENTIONAL_TESTS_CANDIDATE.md` |
| CC4, Stage 30, WGCNA theme and GO candidates | MMMSociability or pRoteomics | `source_data/MMMSociability_candidates/`, `source_data/pRoteomics/*_candidate`, `source_data/MMMSociability/` (Stage 30: `s30b_v15_20261103_8618eeb`) | the `*_candidate.R` renderers in `figures/`; see `ADD_A_CANDIDATE.md` |

Registry of what is canonical, with the commit and hash of every promoted artefact: `provenance/publication_registry/canonical_publication_registry.csv`. Hash manifests of every import: `provenance/source_manifests/`; `tools/verify_source_bundles.R` checks them.

## Results that do not enter this repository yet

These were built on 2026-10-15 under `S:\Lab_Member\Tobi\Experiments\Exp9_Social-Stress\Analysis\`. Since 2026-10-16 the conventional tests, physiology, heterogeneity and locomotion results enter as Extended Data candidates through the SISanalyzer bundle (table above); the others have no bundle yet:

- `Behavior/{EPM,OFT,NOR,SocP,All_tests}`: conventional behaviour tests, 87 measures, females and males separately.
- `Physiology/`: body weight, organs, corticosterone, sucrose, 19 measures.
- `Resilience/`: independent measures, classification check, batch consistency.
- `Behavior/RFID_vs_tests`: RFID movement versus the conventional tests; qualifies Figure 1 statements.
- `proteomics/Behavior_coupling`: proteomic scores versus behaviour, males only (9 animals).

Their code is in the SISanalyzer repository (`behaviour_tests`, `physiology_tests`, `resilience_tests`, `rfid_link_tests`, `proteomics_coupling_tests`). `Analysis/RESULTS_INDEX.csv` lists them with producer, inputs and manuscript status. To bring one in, follow `ADD_A_CANDIDATE.md`.

## Things that look wrong but are known

- Mentions of `docs/*.md` files that are not in this folder (`COMBZ_CANONICAL_DEFINITION.md`, `MANUSCRIPT_STATISTICAL_CONTRACT.md`, `OUTPUT_CONTRACTS.md`, `DATASETS.md`, and others) refer to the MMMSociability or pRoteomics repository. `figures/README.md` cites `docs/OUTPUT_CONTRACTS.md`, which is in pRoteomics.
- The pRoteomics commit once recorded in the README no longer resolves; see the notes under the source table in `README.md`.
- The Stage 30 candidate family keeps the name `behaviour_v101_s30` for its paths and receipt keys although it draws from `ebb_v106` and `s30b_v15`; it is renamed at its next re-render.
