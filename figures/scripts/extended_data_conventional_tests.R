#!/usr/bin/env Rscript
# Extended Data candidates for the conventional behaviour tests and the physiology (manuscript candidates, not promoted).
#   Extended Data 2  conventional behaviour tests, females and males separately:
#     a  the main readout of each test (dots, batch-adjusted mean and 95% interval, brackets where adjusted p < 0.05)
#     b  Cohen's d of the main readouts and of every measure with an adjusted p < 0.05 (all 87 measures: Supplementary)
#     c  locomotion index by group (exploratory)          d  Cohen's d of distance travelled per session (exploratory)
#   Extended Data 11  physiology and heterogeneity, females and males separately:
#     a  the main physiology readouts (four are CombZ components: legend)    b  d of the main readouts and the significant measures
#     c  CombZ of CON and SIS animals with the CON mean and 1 CON SD           d  spread of CombZ batch by batch (SD ratio; home cages in the legend)
#     e  spread SIS / CON (SD ratio) of CombZ, its components and the test readouts
#     and plasma cytokines from the pinned Olink bundle (config/olink_bundle.yml; R/panels/olink_panels.R):
#     f  SIS - CON of every analysed assay (volcano)   g  the assays that pass the RES vs SUS follow-up, every animal
#     h  RES - SUS within the stressed animals (follow-up, exploratory; volcano)
#   Extended Data 12  the analysed automated (SLEAP) values against manual (BORIS) scoring of the batch 1 animals (males):
#     a  plus maze   b  novel object   c  social tests (identity line, stored Pearson r)
#     and the habituation trials (bundle v13 on), females and males separately:
#     d  side preference and contact before the stimulus (dots, means, brackets as on Extended Data 2)   e  d of all 24 habituation measures
# Reads the pinned SISanalyzer bundle (config/conventional_bundle.yml) and, for Extended Data 3f-h, the pinned Olink
# bundle (config/olink_bundle.yml), and draws them; no statistic is computed here.

source(file.path("R", "paths.R"))
source(repo_path("R", "conventional_bundle.R"))
source(repo_path("R", "panels", "conventional_tests_panels.R"))
source(repo_path("R", "olink_bundle.R"))
source(repo_path("R", "panels", "olink_panels.R"))

CT_W_MM <- 183
CT_H_MM <- 170
CT_H1_MM <- 168   # Extended Data 1: the validation band (64 mm) and the habituation band
CT_GEN <- "conventional_tests_v1"
CT_ED3_BANDS <- c(62, 70, 38)    # Extended Data 3: a | b-e | f-h (plasma cytokines, added 2026-12-09); b-e was 108
CT_OLK_WIDTHS <- c(1.15, 1, 1.15)

ct_save <- function(sheet, stem, h = CT_H_MM) {
  ggplot2::ggsave(paste0(stem, ".svg"), sheet, device = svglite::svglite, width = CT_W_MM, height = h, units = "mm", bg = "white")
  ggplot2::ggsave(paste0(stem, ".pdf"), sheet, device = grDevices::cairo_pdf, width = CT_W_MM, height = h, units = "mm", bg = "white")
  ggplot2::ggsave(paste0(stem, ".png"), sheet, device = ragg::agg_png, width = CT_W_MM, height = h, units = "mm", dpi = 300, bg = "white")
}

ct_tag <- function(sheet, P) sheet + patchwork::plot_annotation(tag_levels = "a") &
  ggplot2::theme(plot.tag = ggplot2::element_text(size = P$typography$panel_label_pt, face = "bold", family = P$typography$family, colour = "black"))

ct_render <- function(out) {
  for (pkg in c("ggplot2", "patchwork", "svglite", "ragg", "yaml", "ggrepel", "scales"))
    if (!requireNamespace(pkg, quietly = TRUE)) stop("Required plotting package is unavailable: ", pkg, call. = FALSE)
  if (file.exists(out)) stop("Candidate output already exists: ", out, call. = FALSE)
  pin <- ctp_pin(); ctp_verify(pin); X <- ct_read(pin); P <- X$P
  opin <- olk_pin(); olk_verify(opin); O <- olk_read(opin)
  cand <- olk_candidates(O); stopifnot(nrow(cand) > 0L, length(unique(cand$sex)) == 1L)
  b_main <- X$measures$id[X$measures$domain == "Behaviour" & X$measures$main]
  p_main <- X$measures$id[X$measures$domain == "Physiology" & X$measures$main]
  b_sel <- ct_selected_behaviour(X); p_sel <- ct_selected_physiology(X)
  h_ids <- ct_habituation_ids(X)
  stopifnot(length(b_main) == 5L, length(p_main) == 5L, length(h_ids) == 24L, all(CT_HAB_KEY %in% h_ids), !any(h_ids %in% c(b_sel, p_sel)))

  # heatmaps are freed from axis alignment: their fixed-aspect tiles would otherwise pull the neighbouring axis titles across
  ed10 <- ct_tag(ct_dots(X, b_main) /
    (patchwork::wrap_elements(full = ct_heatmap(X, b_sel)) | (ct_loco_index(X) / patchwork::wrap_elements(full = ct_loco_sessions(X)) + patchwork::plot_layout(heights = c(1, .8))) +
       patchwork::plot_layout(widths = c(.8, 1.2))) +
    patchwork::plot_layout(heights = c(62, 108)), P)
  R3 <- olk_row(O, P)   # plasma cytokines, f-h, in the band under a-e (2026-12-09)
  ed11 <- ct_tag(ct_dots(X, p_main) /
    (patchwork::wrap_elements(full = ct_heatmap(X, p_sel)) |
       ((patchwork::wrap_elements(full = ct_combz_spread(X)) | patchwork::wrap_elements(full = ct_spread_batches(X))) / patchwork::wrap_elements(full = ct_ratio_forest(X)) +
          patchwork::plot_layout(heights = c(1, 1.05))) +
       patchwork::plot_layout(widths = c(.8, 1.2))) /
    ((R3$f | R3$g | R3$h) + patchwork::plot_layout(widths = CT_OLK_WIDTHS)) +
    patchwork::plot_layout(heights = CT_ED3_BANDS), P)
  ed12 <- ct_tag(ct_validation(X) /   # a-c males only, which the legend states
    ((ct_dots(X, CT_HAB_KEY, ncol = 2) | patchwork::wrap_elements(full = ct_heatmap(X, h_ids))) + patchwork::plot_layout(widths = c(.9, 1.1))) +
    patchwork::plot_layout(heights = c(64, 104)), P)

  dir.create(out, recursive = TRUE)
  ct_save(ed10, file.path(out, "conventional_tests_page")); ct_save(ed11, file.path(out, "physiology_page"))
  ct_save(ed12, file.path(out, "scoring_validation_page"), h = CT_H1_MM)   # a-c: square panels, their band follows the width

  # per-panel source data: the bundle rows each panel draws, plus the stored rows its legend quotes
  w <- function(x, f) utils::write.csv(x, file.path(out, f), row.names = FALSE, na = "")
  dots <- function(ids) { d <- lapply(CT_SEXES, function(s) ct_dot_data(X, ids, s))
    list(values = do.call(rbind, lapply(d, function(z) z$points[c("Animal", "Sex", "Batch", "Condition", "Group", "id", "value")])),
         means = do.call(rbind, lapply(d, function(z) z$means[c("Sex", "id", "Group", "n", "mean", "lower", "upper")])),
         brackets = do.call(rbind, lapply(d, function(z) z$brackets[c("Sex", "id", "comparison", "d", "adj_p")]))) }
  heat <- function(ids) { z <- ct_heatmap_data(X, ids)$cells; z$name <- X$measures$label[match(z$id, X$measures$id)]
    z[c("Sex", "id", "label", "name", "comparison", "d", "adj_p", "significant")] }   # label as drawn, name in full
  a10 <- dots(b_main); w(a10$values, "ed10a_values.csv"); w(a10$means, "ed10a_group_means.csv"); w(a10$brackets, "ed10a_brackets.csv")
  w(heat(b_sel), "ed10b_heatmap.csv")
  c10 <- dots("loco_index"); w(c10$values, "ed10c_values.csv"); w(c10$means, "ed10c_group_means.csv")
  w(X$contrasts[X$contrasts$id == "loco_index", ], "ed10c_contrasts.csv"); w(X$loco_int, "ed10c_interaction.csv")
  w(ct_loco_sessions_data(X)[c("Session", "Sex", "comparison", "d")], "ed10d_sessions.csv")
  a11 <- dots(p_main); w(a11$values, "ed11a_values.csv"); w(a11$means, "ed11a_group_means.csv"); w(a11$brackets, "ed11a_brackets.csv")
  w(heat(p_sel), "ed11b_heatmap.csv")
  w(X$values[X$values$id == "CombZ", ], "ed11c_combz_values.csv"); w(X$tails, "ed11c_combz_tails.csv")
  w(X$het_batches[X$het_batches$Measure == CT_COMBZ, ], "ed11d_batches.csv"); w(X$het_both[X$het_both$Measure == CT_COMBZ, ], "ed11d_both_sexes.csv"); w(X$het_home[X$het_home$Measure == CT_COMBZ, ], "ed11d_home_cages.csv")
  w(X$het, "ed11e_spread.csv"); w(X$het_both, "ed11e_both_sexes.csv"); w(X$het_home, "ed11e_home_cages.csv")
  vol <- function(which) { v <- olk_volcano_data(O, which)
    full <- if (which == "main") O$contrasts[O$contrasts$comparison == "SIS - CON", ] else O$fu
    merge(v, full[setdiff(names(full), c("comparison", "estimate", "p", "adj_p", "p_adjusted", "significant"))], by = c("sex", "assay"), sort = FALSE) }
  w(vol("main"), "ed11f_volcano.csv")
  gd <- olk_dot_data(O, cand$assay, cand$sex[1]); ga <- cand$assay; gs <- cand$sex[1]
  w(gd$points[c("animal", "sex", "batch", "condition", "group", "iss", "plate", "flagged", "assay", "npx")], "ed11g_values.csv")
  w(gd$means[c("sex", "assay", "group", "n", "mean", "se", "df", "lower", "upper")], "ed11g_group_means.csv")
  w(gd$brackets[c("assay", "comparison", "kind", "d", "adj_p")], "ed11g_brackets.csv")
  w(O$contrasts[O$contrasts$assay %in% ga & O$contrasts$sex == gs, ], "ed11g_contrasts.csv")
  w(O$fu[O$fu$assay %in% ga, ], "ed11g_followup.csv"); w(O$fu_iss[O$fu_iss$assay %in% ga, ], "ed11g_iss.csv")
  w(O$fu_batches, "ed11g_batches.csv"); w(O$fu_checks, "ed11g_checks.csv"); w(O$sex_diff[O$sex_diff$assay %in% ga, ], "ed11g_sex_difference.csv")
  w(vol("followup"), "ed11h_volcano.csv")
  d12 <- dots(CT_HAB_KEY); w(d12$values, "ed12d_values.csv"); w(d12$means, "ed12d_group_means.csv"); w(d12$brackets, "ed12d_brackets.csv")
  w(heat(h_ids), "ed12e_heatmap.csv")
  V <- ct_validation_data(X); w(V$points[c("block", "metric", "title", "unit", "calibrated_on_these_animals", "manual_source", "Code", "Animal", "boris", "sleap")], "ed12_validation_pairs.csv"); w(X$agree, "ed12_agreement.csv")

  bundle <- ctp_dir(pin)
  inputs <- c(file.path(bundle, c("00_manifest.csv", CTP_REQUIRED_FILES)), repo_path(CTP_PIN_FILE), repo_path("config", "manuscript_palette.yml"),
              file.path(olk_dir(opin), c("00_manifest.csv", OLK_REQUIRED_FILES)), repo_path(OLK_PIN_FILE),
              repo_path("R", "conventional_bundle.R"), repo_path("R", "panels", "conventional_tests_panels.R"),
              repo_path("R", "olink_bundle.R"), repo_path("R", "panels", "olink_panels.R"), repo_path("figures", "scripts", "extended_data_conventional_tests.R"))
  rel <- substring(normalizePath(inputs, winslash = "/"), nchar(normalizePath(repo_path(), winslash = "/")) + 2L)
  w(data.frame(path = rel, sha256 = unname(tools::sha256sum(inputs))), "render_inputs.csv")
  files <- setdiff(list.files(out, full.names = TRUE), file.path(out, "render_manifest.csv"))
  w(data.frame(file = basename(files), sha256 = unname(tools::sha256sum(files))), "render_manifest.csv")
  invisible(list(ed10 = ed10, ed11 = ed11, ed12 = ed12))
}

# ------------------------------------------------------------------ publication layer (tools/promote_manuscript_render.R)
# The three pages under their publication identities: the assembled page, one source-data table per panel (the panel's tables
# stacked, column "table"), a run manifest per identity and one producer render record, all naming the commit and whether the
# code was clean, so that the promotion tool refuses a render of other or uncommitted code.
# publication ids follow figures/contracts/figure_contract.yml (Extended Data 1-3 since the renumbering of 2026-10-20)
CT_PUB <- c(extended_data_01 = "scoring_validation_page", extended_data_02 = "conventional_tests_page", extended_data_03 = "physiology_page")
CT_PANEL_TABLES <- list(
  extended_data_02 = list(a = c("ed10a_values", "ed10a_group_means", "ed10a_brackets"), b = "ed10b_heatmap",
                          c = c("ed10c_values", "ed10c_group_means", "ed10c_contrasts", "ed10c_interaction"), d = "ed10d_sessions"),
  extended_data_03 = list(a = c("ed11a_values", "ed11a_group_means", "ed11a_brackets"), b = "ed11b_heatmap", c = c("ed11c_combz_values", "ed11c_combz_tails"),
                          d = c("ed11d_batches", "ed11d_both_sexes", "ed11d_home_cages"), e = c("ed11e_spread", "ed11e_both_sexes", "ed11e_home_cages"),
                          f = "ed11f_volcano", g = c("ed11g_values", "ed11g_group_means", "ed11g_brackets", "ed11g_contrasts", "ed11g_followup",
                                                     "ed11g_iss", "ed11g_batches", "ed11g_checks", "ed11g_sex_difference"), h = "ed11h_volcano"),
  extended_data_01 = list(a = "Plus maze", b = "Novel object", c = "Social tests", d = c("ed12d_values", "ed12d_group_means", "ed12d_brackets"), e = "ed12e_heatmap"))
CT_RECORD <- c("logs", "manuscript_figures", "conventional_tests", "render_record.yml")

ct_stack <- function(tabs) { tabs <- Filter(function(x) nrow(x) > 0, tabs); cols <- unique(unlist(lapply(tabs, names)))
  do.call(rbind, lapply(tabs, function(x) { for (k in setdiff(cols, names(x))) x[[k]] <- NA; x[cols] })) }
ct_panel_source_data <- function(dir, pid, out) {
  rd <- function(f) utils::read.csv(file.path(dir, paste0(f, ".csv")), check.names = FALSE, stringsAsFactors = FALSE)
  vapply(names(CT_PANEL_TABLES[[pid]]), function(p) { spec <- CT_PANEL_TABLES[[pid]][[p]]
    tab <- if (pid == "extended_data_01" && p %in% c("a", "b", "c")) {
      pr <- rd("ed12_validation_pairs"); ag <- rd("ed12_agreement"); assay <- c(`Plus maze` = "EPM", `Novel object` = "NOR", `Social tests` = "SocP")[[spec]]
      ct_stack(list(cbind(table = "pairs", pr[pr$block == spec, ]), cbind(table = "agreement", ag[ag$assay == assay, ])))
    } else ct_stack(lapply(spec, function(f) { x <- rd(f); if (nrow(x)) cbind(table = sub("^ed[0-9]+[a-h]_", "", f), x) else x }))
    f <- file.path(out, paste0(pid, p, "_source_data.csv")); utils::write.csv(tab, f, row.names = FALSE, na = ""); f }, "")
}

ct_publish <- function() {
  code <- git_code_state(); pin <- ctp_pin(); opin <- olk_pin()
  tmp <- tempfile("ct_publish_"); ct_render(tmp)
  root <- normalizePath(repo_path(), winslash = "/"); rel <- function(p) substring(normalizePath(p, winslash = "/"), nchar(root) + 2L)
  sha <- function(p) unname(tools::sha256sum(p)); entry <- function(p, role) list(role = role, input_relative_path = rel(p), sha256 = sha(p))
  bundle <- file.path(ctp_dir(pin), c("00_manifest.csv", CTP_REQUIRED_FILES)); drawn <- character()
  olk_files <- file.path(olk_dir(opin), c("00_manifest.csv", OLK_REQUIRED_FILES))   # Extended Data 3 only
  for (pid in names(CT_PUB)) {
    asm <- path_results("figures", "manuscript", pid, "assembled"); sdd <- path_results("source_data", "manuscript", pid)
    unlink(c(asm, sdd), recursive = TRUE); dir.create(asm, recursive = TRUE); dir.create(sdd, recursive = TRUE)
    pages <- file.path(asm, paste0(pid, c(".svg", ".pdf", ".png")))
    if (!all(file.copy(file.path(tmp, paste0(CT_PUB[[pid]], c(".svg", ".pdf", ".png"))), pages))) stop("page copy failed: ", pid, call. = FALSE)
    csvs <- ct_panel_source_data(tmp, pid, sdd); drawn <- c(drawn, pages)
    log_dir <- path_results("logs", "manuscript_figures", pid); dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
    yaml::write_yaml(list(timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), manuscript_layer = "figures/scripts/extended_data_conventional_tests.R --publication",
      publication_id = pid, sisanalyzer_bundle_id = pin$bundle_id, olink_bundle_id = if (pid == "extended_data_03") opin$bundle_id,
      render_git_commit = code$commit, render_code_clean = code$code_clean, repository_root_at_render = root,
      inputs = c(lapply(pages, entry, role = "figure_source"), lapply(bundle, entry, role = "source_bundle"),
                 if (pid == "extended_data_03") lapply(olk_files, entry, role = "source_bundle")),
      outputs = lapply(unname(c(pages, csvs)), function(p) list(path = normalizePath(p, winslash = "/"), sha256 = sha(p)))), file.path(log_dir, "run_manifest.yml"))
    cat(pid, "->", rel(asm), "+", length(csvs), "source-data tables\n")
  }
  rec <- do.call(path_results, as.list(CT_RECORD)); dir.create(dirname(rec), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(list(timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), producer = "figures/scripts/extended_data_conventional_tests.R",
    sisanalyzer_bundle_id = pin$bundle_id, sisanalyzer_bundle_manifest_sha256 = pin$manifest_sha256,
    olink_bundle_id = opin$bundle_id, olink_bundle_manifest_sha256 = opin$manifest_sha256,
    render_git_commit = code$commit, render_code_clean = code$code_clean, render_code_dirty = code$dirty,
    files = lapply(drawn, function(p) list(path = rel(p), sha256 = sha(p)))), rec)
  cat("render record", rel(rec), "at", substr(code$commit, 1, 7), if (isTRUE(code$code_clean)) "(clean code)\n" else "(UNCOMMITTED CODE)\n")
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) > 1L || (length(args) == 1L && !nzchar(args[[1]])))
    stop("Usage: Rscript figures/scripts/extended_data_conventional_tests.R [new_output_directory | --publication]", call. = FALSE)
  if (identical(args, "--publication")) ct_publish() else
    ct_render(if (length(args)) args[[1]] else repo_path("results", "figures", "manuscript_candidates", CT_GEN))
}
