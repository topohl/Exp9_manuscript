#!/usr/bin/env Rscript
# Import the proteomic figure inputs from the primary pRoteomics tree. Since 2026-11-21 that is the eight-animal tree
# (Analysis/proteomics_rerun_332: the facility's second DIA-NN search, 3 CON / 3 RES / 2 SUS, original centring); the
# nine-animal tree on the first search (Analysis/proteomics_original) is the earlier analysis. These come from it:
#   Figure 2b        protein groups per acquisition (the run statistics; a tracked raw input)
#   Figure 2c        joint PCA scores, variance explained and variance shares
#   Figure 2d        marker classes per acquisition and animal
#   Figure 2e        external hippocampal signatures (also Ext. Data Fig. 6d)
#   Figure 2f-2i     GO programmes of regions and layers (selections)
#   Figure 2j-2l     input territories, afferent sources, inhibitory share
#   Figure 3a        SUS-RES proteins per unit and the CA2 SLM robustness audit (also Ext. Data Fig. 7b-d, 10d)
#   Figure 3b-g      selection inventories -> source_data/pRoteomics/supplementary_selection_inventories (tracked)
#   Ext. Data Fig. 6 bilateral agreement and precision, control fingerprint, compartment marker proteins
#   Ext. Data Fig. 7 acquisition missingness, compartment PCA terms, animal design, CA2 SLM missingness by group
#   Ext. Data Fig. 8 theme-assignment table (over the size ceiling), exemplar proteins by animal
#   Ext. Data Fig. 9 spatial similarity, network distance, edge coupling
#   Ext. Data Fig. 10 stress exposure, unit specificity, published stress datasets
# Every input goes to the declared path the renderers read (old pRoteomics layout names under results/, which is
# gitignored, or a tracked path). A table is imported only if the run that wrote it is on record and its code is
# unchanged at the current revision:
#   - results/<area>/<step>/global/tables (area spatial_validation, qc, differential_abundance): the step's
#     manifests/run_manifest.yml, or another manifest there that lists the table. Its commit, the script and the helpers
#     it names (R/spatial, R/qc) must be unchanged since; where the run records provenance, the code must have been
#     committed at run time and the table's SHA-256 must be among its outputs. A step that writes no run manifest is
#     taken from its newest row in results/logs/pipeline/pipeline_manifest_*.csv: status passed, code unchanged since
#     that row's commit, and the table written between the row's start and finish (no output hash exists).
#   - results/integration/<step>/<scope>/tables and the selection inventories: manifests/run_status.yml "completed"
#     with the table's SHA-256 (a failed rerun leaves the old tables in place).
#   - data/raw/pg_matrix/quicksearch.stats.annotated.xlsx (gitignored in pRoteomics): its MD5 must be the run-statistics
#     input of every assess_sample_quality run.
# Every input is checked before anything is copied; --check stops there and copies nothing. The tree must hold the
# approved primary centring (config/normalisation.yml). Each import is recorded in
# provenance/source_manifests/primary_inputs.csv (declared path, source tree and path, source commit, run record,
# SHA-256, previous SHA-256), which the import-boundary tests and tools/import_proteomics_statistics.R read; the bundle
# manifest rows of the inventories are replaced by the primary tree's export rows. Re-running with unchanged inputs
# changes nothing.
# Usage (repository root): Rscript tools/import_primary_inputs.R <primary tree root, short path, e.g. V:/> [--check]

source(file.path("R", "paths.R"))
args <- commandArgs(trailingOnly = TRUE)
check_only <- "--check" %in% args
args <- setdiff(args, "--check")
if (length(args) != 1L || !file.exists(file.path(args[[1]], "pipeline.yml")))
  stop("usage: Rscript tools/import_primary_inputs.R <pRoteomics primary tree root> [--check]", call. = FALSE)
p_root <- normalizePath(args[[1]], winslash = "/", mustWork = TRUE)
norm <- yaml::read_yaml(file.path(p_root, "config", "normalisation.yml"))
if (!identical(norm$decision, "approved") || !identical(norm$sample_centring, norm$approved_sample_centring) ||
    !identical(norm$sample_centring, "all_observed_median"))
  stop("Not the approved primary tree (config/normalisation.yml): ", norm$sample_centring, " / ", norm$decision, call. = FALSE)
git <- function(...) system2("git", c("-C", shQuote(p_root), ...), stdout = TRUE)
rev <- git("rev-parse", "HEAD")
if (length(rev) != 1L || !grepl("^[0-9a-f]{40}$", rev)) stop("Could not read the pRoteomics revision.", call. = FALSE)
sha <- function(p) if (file.exists(p)) unname(tools::sha256sum(p)) else NA_character_
# the tree is named by its checkout folder (a linked worktree's git dir is .git/worktrees/<folder>)
git_dir <- git("rev-parse", "--git-dir")
tree_name <- if (grepl("/worktrees/", git_dir, fixed = TRUE)) basename(git_dir) else
  basename(dirname(normalizePath(file.path(p_root, git_dir), winslash = "/", mustWork = FALSE)))
TREE <- sprintf("pRoteomics primary analysis (Analysis/%s)", tree_name)
rows <- list()

# ---------------------------------------------------------------- inputs: declared path <- source path in the tree
WORK <- do.call(rbind, lapply(list(
  c("data/raw/pg_matrix/quicksearch.stats.annotated.xlsx",
    "data/raw/pg_matrix/quicksearch.stats.annotated.xlsx", "Figure 2b"),
  c("results/tables/03_qc_exploration/00b_joint_compartment_qc/global/joint_primary_pca_scores.csv",
    "results/qc/assess_joint_compartment_quality/global/tables/joint_primary_pca_scores.csv", "Figure 2c"),
  c("results/tables/03_qc_exploration/00b_joint_compartment_qc/global/joint_primary_pca_variance_explained.csv",
    "results/qc/assess_joint_compartment_quality/global/tables/joint_primary_pca_variance_explained.csv", "Figure 2c"),
  c("results/tables/03_qc_exploration/00b_joint_compartment_qc/global/joint_pc_metadata_associations.csv",
    "results/qc/assess_joint_compartment_quality/global/tables/joint_pc_metadata_associations.csv", "Figure 2c (variance shares)"),
  c("results/source_data/spatial_validation/score_compartment_markers/marker_class_scores_by_acquisition.csv",
    "results/spatial_validation/score_compartment_markers/global/tables/marker_class_scores_by_acquisition.csv", "Figure 2d"),
  c("results/source_data/spatial_validation/score_compartment_markers/marker_class_scores_by_animal.csv",
    "results/spatial_validation/score_compartment_markers/global/tables/marker_class_scores_by_animal.csv", "Figure 2d"),
  c("results/source_data/spatial_validation/score_compartment_markers/marker_class_compartment_contrasts.csv",
    "results/spatial_validation/score_compartment_markers/global/tables/marker_class_compartment_contrasts.csv", "Figure 2d"),
  c("results/source_data/04_differential_expression_enrichment/control_spatial_identity_validation/global/figure2e_source_data.csv",
    "results/differential_abundance/validate_control_spatial_identity/global/tables/source_data/figure2e_source_data.csv",
    "Figure 2e; Extended Data Fig. 6d"),
  c("results/source_data/spatial_validation/map_anatomical_programmes/anatomical_programme_display_terms.csv",
    "results/spatial_validation/map_anatomical_programmes/global/tables/anatomical_programme_display_terms.csv", "Figure 2f-2i"),
  c("results/source_data/spatial_validation/map_input_territories/input_territory_scores_by_animal.csv",
    "results/spatial_validation/map_input_territories/global/tables/input_territory_scores_by_animal.csv", "Figure 2j"),
  c("results/source_data/spatial_validation/map_input_territories/input_territory_tests.csv",
    "results/spatial_validation/map_input_territories/global/tables/input_territory_tests.csv", "Figure 2j"),
  c("results/source_data/spatial_validation/map_input_territories/input_territory_sensitivity.csv",
    "results/spatial_validation/map_input_territories/global/tables/input_territory_sensitivity.csv", "Figure 2j"),
  c("results/source_data/spatial_validation/map_input_territories/input_territory_protein_contrasts.csv",
    "results/spatial_validation/map_input_territories/global/tables/input_territory_protein_contrasts.csv", "Figure 2j"),
  c("results/source_data/spatial_validation/map_afferent_sources/afferent_source_scores_by_animal.csv",
    "results/spatial_validation/map_afferent_sources/global/tables/afferent_source_scores_by_animal.csv", "Figure 2k"),
  c("results/source_data/spatial_validation/map_afferent_sources/afferent_source_contrasts.csv",
    "results/spatial_validation/map_afferent_sources/global/tables/afferent_source_contrasts.csv", "Figure 2k"),
  c("results/source_data/spatial_validation/map_afferent_sources/afferent_source_sets.csv",
    "results/spatial_validation/map_afferent_sources/global/tables/afferent_source_sets.csv", "Figure 2k"),
  c("results/source_data/spatial_validation/compare_lamina_synapses/inhibitory_share_by_animal.csv",
    "results/spatial_validation/compare_lamina_synapses/global/tables/inhibitory_share_by_animal.csv", "Figure 2l"),
  c("results/source_data/spatial_validation/compare_lamina_synapses/inhibitory_share_contrasts.csv",
    "results/spatial_validation/compare_lamina_synapses/global/tables/inhibitory_share_contrasts.csv", "Figure 2l"),
  c("results/source_data/differential_abundance/build_sus_res_dap_atlas/sus_res_dap_counts.csv",
    "results/differential_abundance/build_sus_res_dap_atlas/global/tables/sus_res_dap_counts.csv", "Figure 3a"),
  c("results/tables/11_spatial_systems/atlas/protein_spatial_cell_affinity.csv",
    "results/spatial_validation/build_protein_spatial_atlas/global/tables/protein_spatial_cell_affinity.csv",
    "Figure 3a (generation checks)"),
  c("results/tables/11_spatial_systems/bilateral/bilateral_spatial_identity_summary.csv",
    "results/spatial_validation/quantify_bilateral_spatial_identity/global/tables/bilateral_spatial_identity_summary.csv",
    "Extended Data Fig. 6a"),
  c("results/tables/11_spatial_systems/precision/bilateral_precision_gain.csv",
    "results/spatial_validation/decompose_bilateral_variance/global/tables/bilateral_precision_gain.csv", "Extended Data Fig. 6b"),
  c("results/tables/manuscript_candidates/spatial_v6/figure2_spatial_fingerprint_scores.csv",
    "results/differential_abundance/build_control_fingerprint/global/tables/figure2_spatial_fingerprint_scores.csv",
    "Extended Data Fig. 6c"),
  c("results/tables/manuscript_candidates/spatial_v6/figure2_spatial_fingerprint_proteins.csv",
    "results/differential_abundance/build_control_fingerprint/global/tables/figure2_spatial_fingerprint_proteins.csv",
    "Extended Data Fig. 6e"),
  c("results/tables/manuscript_candidates/spatial_v6/figure2_spatial_fingerprint_selection.csv",
    "results/differential_abundance/build_control_fingerprint/global/tables/figure2_spatial_fingerprint_selection.csv",
    "Extended Data Fig. 6c, 6e (selection)"),
  c("results/source_data/03_qc_exploration/04e_control_compartment_abundance_publication_figures/global/figure2d_compact_recognizable_markers_v2_source_data.csv",
    "results/qc/render_compartment_abundance_figures/global/tables/source_data/figure2d_compact_recognizable_markers_v2_source_data.csv",
    "Extended Data Fig. 6f"),
  c("results/tables/11_spatial_systems/ca2_slm_robustness/CA2_SLM_sample_context.csv",
    "results/spatial_validation/audit_ca2_slm_robustness/global/tables/CA2_SLM_sample_context.csv", "Extended Data Fig. 7b"),
  c("results/tables/11_spatial_systems/ca2_slm_robustness/CA2_SLM_normalization_bias_context.csv",
    "results/spatial_validation/audit_ca2_slm_robustness/global/tables/CA2_SLM_normalization_bias_context.csv",
    "Extended Data Fig. 7c"),
  c("results/tables/11_spatial_systems/ca2_slm_robustness/CA2_SLM_DAP_robustness.csv",
    "results/spatial_validation/audit_ca2_slm_robustness/global/tables/CA2_SLM_DAP_robustness.csv",
    "Figure 3a; Extended Data Fig. 7d, 10d"),
  c("results/source_data/spatial_validation/describe_proteomic_animals/acquisition_missingness.csv",
    "results/spatial_validation/describe_proteomic_animals/global/tables/acquisition_missingness.csv",
    "Extended Data Fig. 7 (all units, design)"),
  c("results/source_data/spatial_validation/describe_proteomic_animals/compartment_pca_terms.csv",
    "results/spatial_validation/describe_proteomic_animals/global/tables/compartment_pca_terms.csv",
    "Extended Data Fig. 7 (all units, design)"),
  c("results/source_data/spatial_validation/describe_proteomic_animals/proteomic_animal_design.csv",
    "results/spatial_validation/describe_proteomic_animals/global/tables/proteomic_animal_design.csv",
    "Extended Data Fig. 7 (all units, design)"),
  c("results/source_data/spatial_validation/describe_proteomic_animals/ca2_slm_missingness_by_group.csv",
    "results/spatial_validation/describe_proteomic_animals/global/tables/ca2_slm_missingness_by_group.csv",
    "Extended Data Fig. 7b (CA2 SLM missingness by group)"),
  c("results/tables/10_biological_integration/gsea_wgcna_concordance/global/ontology_aware_gsea_theme_assignments_all_contrasts.csv",
    "results/integration/test_enrichment_module_concordance/global/tables/ontology_aware_gsea_theme_assignments_all_contrasts.csv",
    "Extended Data Fig. 8a-e"),
  c("results/source_data/spatial_validation/describe_proteomic_animals/exemplar_proteins_by_animal.csv",
    "results/spatial_validation/describe_proteomic_animals/global/tables/exemplar_proteins_by_animal.csv", "Extended Data Fig. 8c-e"),
  c("results/tables/11_spatial_systems/networks/CON_spatial_molecular_similarity_matrix.csv",
    "results/spatial_validation/test_network_group_organization/global/tables/CON_spatial_molecular_similarity_matrix.csv",
    "Extended Data Fig. 9a"),
  c("results/tables/11_spatial_systems/networks/animal_network_distance_from_CON.csv",
    "results/spatial_validation/test_network_group_organization/global/tables/animal_network_distance_from_CON.csv",
    "Extended Data Fig. 9b"),
  c("results/tables/11_spatial_systems/networks/network_global_multivariate_test.csv",
    "results/spatial_validation/test_network_group_organization/global/tables/network_global_multivariate_test.csv",
    "Extended Data Fig. 9b"),
  c("results/tables/11_spatial_systems/networks/CON_spatial_molecular_similarity_matrix_all_acquisitions.csv",
    "results/spatial_validation/test_network_group_organization/global/tables/CON_spatial_molecular_similarity_matrix_all_acquisitions.csv",
    "Extended Data Fig. 9a (check, every acquisition)"),
  c("results/tables/11_spatial_systems/networks/animal_network_distance_from_CON_all_acquisitions.csv",
    "results/spatial_validation/test_network_group_organization/global/tables/animal_network_distance_from_CON_all_acquisitions.csv",
    "Extended Data Fig. 9b (check, every acquisition)"),
  c("results/tables/11_spatial_systems/networks/network_global_multivariate_test_all_acquisitions.csv",
    "results/spatial_validation/test_network_group_organization/global/tables/network_global_multivariate_test_all_acquisitions.csv",
    "Extended Data Fig. 9b (check, every acquisition)"),
  c("results/source_data/spatial_validation/couple_network_edges_to_outcomes/edge_outcome_correlations.csv",
    "results/spatial_validation/couple_network_edges_to_outcomes/global/tables/edge_outcome_correlations.csv", "Extended Data Fig. 9c"),
  c("results/source_data/spatial_validation/couple_network_edges_to_outcomes/edge_outcome_values.csv",
    "results/spatial_validation/couple_network_edges_to_outcomes/global/tables/edge_outcome_values.csv", "Extended Data Fig. 9c"),
  c("results/source_data/spatial_validation/couple_network_edges_to_outcomes/edge_outcome_correlations_without_shallow_ca2_slm.csv",
    "results/spatial_validation/couple_network_edges_to_outcomes/global/tables/edge_outcome_correlations_without_shallow_ca2_slm.csv", "Extended Data Fig. 9c"),
  c("results/source_data/spatial_validation/compare_external_stress_studies/external_concordance_signatures.csv",
    "results/spatial_validation/compare_external_stress_studies/global/tables/external_concordance_signatures.csv",
    "Extended Data Fig. 10a,b"),
  c("results/source_data/spatial_validation/compare_external_stress_studies/external_concordance_omnibus.csv",
    "results/spatial_validation/compare_external_stress_studies/global/tables/external_concordance_omnibus.csv",
    "Extended Data Fig. 10a,b"),
  c("results/source_data/spatial_validation/compare_external_stress_studies/external_signature_agreement.csv",
    "results/spatial_validation/compare_external_stress_studies/global/tables/external_signature_agreement.csv",
    "Extended Data Fig. 10a,b"),
  c("results/source_data/spatial_validation/test_stress_exposure/stress_exposure_panel_by_animal.csv",
    "results/spatial_validation/test_stress_exposure/global/tables/stress_exposure_panel_by_animal.csv", "Extended Data Fig. 10c"),
  c("results/source_data/spatial_validation/test_stress_exposure/stress_exposure_panel_tests.csv",
    "results/spatial_validation/test_stress_exposure/global/tables/stress_exposure_panel_tests.csv", "Extended Data Fig. 10c"),
  c("results/source_data/spatial_validation/test_stress_exposure/stress_exposure_unit_summary.csv",
    "results/spatial_validation/test_stress_exposure/global/tables/stress_exposure_unit_summary.csv", "Extended Data Fig. 10c"),
  c("results/source_data/spatial_validation/test_unit_specificity/unit_specificity_summary.csv",
    "results/spatial_validation/test_unit_specificity/global/tables/unit_specificity_summary.csv", "Extended Data Fig. 10d"),
  c("results/source_data/spatial_validation/test_unit_specificity/unit_specificity_ca2_slm_proteins.csv",
    "results/spatial_validation/test_unit_specificity/global/tables/unit_specificity_ca2_slm_proteins.csv", "Extended Data Fig. 10d")
), function(x) data.frame(declared = x[[1]], source = x[[2]], used_by = x[[3]], stringsAsFactors = FALSE)))
if (anyDuplicated(WORK$declared)) stop("Duplicated declared path in WORK.", call. = FALSE)

# ---------------------------------------------------------------- run records
HELPER_DIRS <- c(spatial_validation = "spatial", qc = "qc", differential_abundance = "differential_abundance")
code_unchanged <- function(commit, script, area) {
  code <- paste(readLines(file.path(p_root, script), warn = FALSE), collapse = "\n")
  hd <- file.path(p_root, "R", HELPER_DIRS[[area]])
  helpers <- if (dir.exists(hd)) file.path("R", HELPER_DIRS[[area]],
    Filter(function(f) grepl(f, code, fixed = TRUE), list.files(hd, pattern = "[.]R$"))) else character()
  system2("git", c("-C", shQuote(p_root), "diff", "--quiet", commit, "HEAD", "--", script, helpers)) == 0L
}
pipeline_rows <- NULL
pipeline_row <- function(script) {   # the newest launcher row of a script
  if (is.null(pipeline_rows)) {
    fs <- list.files(file.path(p_root, "results", "logs", "pipeline"), pattern = "^pipeline_manifest_.*[.]csv$", full.names = TRUE)
    pipeline_rows <<- do.call(rbind, lapply(fs, function(f) {
      d <- utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE)
      d[, intersect(c("script", "status", "started_at", "finished_at", "git_commit"), names(d)), drop = FALSE]
    }))
  }
  d <- pipeline_rows[pipeline_rows$script == script & nzchar(pipeline_rows$finished_at), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d$finished <- as.POSIXct(sub(" [A-Z]{3,4}$", "", d$finished_at), tz = "Europe/Berlin")
  d$started <- as.POSIXct(sub(" [A-Z]{3,4}$", "", d$started_at), tz = "Europe/Berlin")
  d[which.max(d$finished), , drop = FALSE]
}
# Returns how the table's run is on record; stops when it is not.
run_checked <- function(source, file_sha) {
  m <- regmatches(source, regexec("^results/(spatial_validation|qc|differential_abundance)/([^/]+)/global/tables/", source))[[1]]
  if (!length(m)) return(NA_character_)
  area <- m[2]; step <- m[3]
  script <- file.path("analysis", area, paste0(step, ".R"))
  mdir <- file.path(p_root, "results", area, step, "global", "manifests")
  man_path <- file.path(mdir, "run_manifest.yml")
  if (!file.exists(man_path)) {   # another manifest of the step that lists this table (e.g. an opt-in renderer entry)
    cand <- list.files(mdir, pattern = "manifest[.]yml$", full.names = TRUE)
    cand <- cand[vapply(cand, function(f) any(grepl(basename(source), readLines(f, warn = FALSE), fixed = TRUE)), logical(1))]
    if (length(cand)) man_path <- cand[[which.max(file.mtime(cand))]]
  }
  if (file.exists(man_path)) {
    man <- yaml::read_yaml(man_path)
    if (!code_unchanged(man$git_commit, script, area))
      stop(script, " changed since its last run (", man$git_commit, "); rerun it before importing.", call. = FALSE)
    prov <- man$parameters$provenance
    if (is.null(prov)) return(paste0("run manifest ", basename(man_path), " (no output hash)"))
    if (!identical(prov$code_uncommitted, FALSE))
      stop(script, " last ran with uncommitted code (or an unknown state); rerun it at a commit.", call. = FALSE)
    if (!identical(prov$output_sha256[[basename(source)]], file_sha))
      stop(source, " is not the table its run wrote (run manifest).", call. = FALSE)
    return(paste0("run manifest ", basename(man_path), " (output hash)"))
  }
  row <- pipeline_row(script)
  if (is.null(row)) stop(script, " has no run on record (no run manifest, no pipeline manifest row).", call. = FALSE)
  if (!identical(row$status, "passed"))
    stop(script, "'s last pipeline run did not pass (", row$status, "); rerun it before importing.", call. = FALSE)
  if (!code_unchanged(row$git_commit, script, area))
    stop(script, " changed since its last run (", row$git_commit, "); rerun it before importing.", call. = FALSE)
  mt <- file.mtime(file.path(p_root, source))
  if (is.na(mt) || mt < row$started - 120 || mt > row$finished + 120)
    stop(source, " was not written by the last pipeline run of ", script, " (", row$started_at, " - ", row$finished_at, ").",
         call. = FALSE)
  "pipeline manifest (written during the run; no output hash)"
}
# An integration step writes manifests/run_status.yml: "completed" only when the run finished, with the SHA-256 of each
# table it wrote. results/integration/<step>/<scope>/tables/ names the step; the inventories are copies of
# build_display_selection_inventories tables (same file names). Mirrors tests/testthat/test-primary-input-run-status.R.
integration_checked <- function(source, file_sha) {
  if (grepl("^results/integration/[^/]+/[^/]+/tables/", source)) {
    parts <- strsplit(source, "/", fixed = TRUE)[[1]]
    owner <- parts[[3]]; scope <- parts[[4]]
  } else if (startsWith(source, "exports/publication_source_data/supplementary_selection_inventories/")) {
    owner <- "build_display_selection_inventories"; scope <- "global"
  } else return(NA_character_)
  path <- file.path(p_root, "results", "integration", owner, scope, "manifests", "run_status.yml")
  if (!file.exists(path)) stop(owner, " has no run status; rerun it before importing.", call. = FALSE)
  status <- yaml::read_yaml(path)
  if (!identical(status$status, "completed"))
    stop(owner, "'s last run did not complete (", format(status$status), "); rerun it before importing.", call. = FALSE)
  if (!identical(status$tables_sha256[[basename(source)]], file_sha))
    stop(source, " is not a table of ", owner, "'s last completed run (run_status.yml).", call. = FALSE)
  "run status (output hash)"
}
# The run statistics are a raw delivery (gitignored in pRoteomics); they must be the file the sample QC runs read.
raw_checked <- function(source) {
  if (!identical(source, "data/raw/pg_matrix/quicksearch.stats.annotated.xlsx")) return(NA_character_)
  md5 <- unname(tools::md5sum(file.path(p_root, source)))
  mans <- Sys.glob(file.path(p_root, "results", "qc", "assess_sample_quality", "*", "manifests", "run_manifest.yml"))
  rec <- vapply(mans, function(f) { h <- yaml::read_yaml(f)$input_hashes$qc_stats; if (is.null(h)) NA_character_ else h }, "")
  if (!length(rec) || anyNA(rec) || !all(rec == md5))
    stop(source, " is not the run-statistics file the sample QC runs read (assess_sample_quality input_hashes).", call. = FALSE)
  "raw input (MD5 = sample QC input)"
}

# ---------------------------------------------------------------- checks: nothing is copied unless every input passes
src_sha <- character(nrow(WORK)); record <- character(nrow(WORK))
for (i in seq_len(nrow(WORK))) {
  src <- file.path(p_root, WORK$source[i])
  if (!file.exists(src)) stop("Missing in the primary tree: ", WORK$source[i], call. = FALSE)
  src_sha[i] <- sha(src)
  r <- c(run_checked(WORK$source[i], src_sha[i]), integration_checked(WORK$source[i], src_sha[i]), raw_checked(WORK$source[i]))
  r <- r[!is.na(r)]
  if (length(r) != 1L) stop("No run record rule for ", WORK$source[i], call. = FALSE)
  record[i] <- r
}
id <- "supplementary_selection_inventories"
pm <- utils::read.csv(file.path(p_root, "exports", "publication_source_data", "manifest.csv"), stringsAsFactors = FALSE)
pm <- pm[pm$publication_id == id, , drop = FALSE]
if (!nrow(pm)) stop("The primary tree has not exported ", id, " (tools/export_publication_source_data.R).", call. = FALSE)
mf <- repo_path("source_data", "pRoteomics", "manifest.csv")
m <- utils::read.csv(mf, stringsAsFactors = FALSE)
old_rows <- m[m$publication_id == id, , drop = FALSE]
if (!setequal(basename(old_rows$exported_file), basename(pm$exported_file))) stop("The ", id, " file set changed; review by hand.", call. = FALSE)
for (i in seq_len(nrow(pm))) {
  if (!identical(sha(file.path(p_root, pm$exported_file[i])), pm$sha256[i]))
    stop("Primary-tree export differs from its manifest: ", pm$exported_file[i], call. = FALSE)
  integration_checked(pm$exported_file[i], pm$sha256[i])
}
if (check_only) {
  cat("all", nrow(WORK) + nrow(pm), "inputs pass the import checks at", rev, "(", TREE, "; nothing copied)\n")
  print(table(record), row.names = FALSE)
  quit(save = "no")
}

# ---------------------------------------------------------------- copies to the declared paths
for (i in seq_len(nrow(WORK))) {
  src <- file.path(p_root, WORK$source[i]); dst <- repo_path(WORK$declared[i])
  new <- src_sha[i]; old <- sha(dst)
  if (!identical(new, old)) {
    dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(src, dst, overwrite = TRUE) || !identical(sha(dst), new)) stop("Copy failed: ", WORK$declared[i], call. = FALSE)
  }
  rows[[length(rows) + 1L]] <- data.frame(declared_path = WORK$declared[i], used_by = WORK$used_by[i], source_tree = TREE,
    source_path = WORK$source[i], source_commit = rev, run_record = record[i], sha256 = new, previous_sha256 = old,
    stringsAsFactors = FALSE)
}

# ---------------------------------------------------------------- source-data bundle: selection inventories (tracked)
dest_dir <- repo_path("source_data", "pRoteomics", id)
for (i in seq_len(nrow(pm))) {
  src <- file.path(p_root, pm$exported_file[i]); dst <- file.path(dest_dir, basename(pm$exported_file[i]))
  old <- sha(dst)
  if (!identical(old, pm$sha256[i]) && (!file.copy(src, dst, overwrite = TRUE) || !identical(sha(dst), pm$sha256[i])))
    stop("Copy failed: ", dst, call. = FALSE)
  rows[[length(rows) + 1L]] <- data.frame(declared_path = paste0("source_data/pRoteomics/", id, "/", basename(dst)), used_by = "Figure 3b-g; supplementary inventories",
    source_tree = TREE, source_path = pm$exported_file[i], source_commit = pm$source_commit[i], run_record = "run status (output hash)",
    sha256 = pm$sha256[i], previous_sha256 = old_rows$sha256[match(pm$exported_file[i], old_rows$exported_file)], stringsAsFactors = FALSE)
}
pm <- pm[match(old_rows$exported_file, pm$exported_file), names(m)]
m[m$publication_id == id, ] <- pm   # replace the identity's rows in place, keeping row order
write_lf <- function(x, path) { con <- file(path, "wb"); on.exit(close(con)); utils::write.csv(x, con, row.names = FALSE) }   # LF, as committed
write_lf(m, mf)

# ---------------------------------------------------------------- record
rec <- do.call(rbind, rows)
prev <- repo_path("provenance", "source_manifests", "primary_inputs.csv")
if (file.exists(prev)) {   # keep the first previous_sha256 (the earlier import from the same tree) across re-runs
  p0 <- utils::read.csv(prev, stringsAsFactors = FALSE)
  k <- match(rec$declared_path, p0$declared_path)
  same_tree <- !is.na(k) & p0$source_tree[ifelse(is.na(k), 1L, k)] == TREE
  rec$previous_sha256[same_tree] <- p0$previous_sha256[k[same_tree]]
}
write_lf(rec, prev)
cat("imported from", rev, "(", TREE, "):", sum(rec$sha256 != rec$previous_sha256, na.rm = TRUE), "of", nrow(rec),
    "inputs changed ->", prev, "\n")
print(rec[, c("declared_path", "run_record", "previous_sha256", "sha256")], row.names = FALSE)
