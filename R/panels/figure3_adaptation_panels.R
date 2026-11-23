# Figure 3 adaptation architecture.
#
# This layer is deliberately downstream-only. It reads frozen GO/GSEA and
# protein-level publication-source exports, computes descriptive programme
# summaries, and renders them. It does not refit enrichment, differential
# abundance, or any other inferential model.
#
# The programmes are the seven manuscript_go_themes_v3 rows read from
# f9_atlas_themes(), the registry the ED6 atlases also use, so Figure 3b is the
# same theme aggregation as the SUS-RES atlas it replaced. programme_id keeps
# the identifiers the frozen figure_03_adaptation selection was exported with.

f3a_programmes <- function() {
  themes <- f9_atlas_themes()
  ids <- c(rna_processing_splicing_rnp = "rna_rnp",
           ribosome_translation = "ribosome_translation",
           chromatin_organization = "chromatin_nuclear",
           mitochondrial_respiration_oxphos = "mitochondria_oxphos",
           synaptic_signaling_vesicle = "synapse_vesicle",
           neuron_projection_development = "neuron_projection",
           autophagy_lysosome_endosome = "autophagy_endolysosomal")
  colours <- c(rna_processing_splicing_rnp = "#6F8FA8",
               ribosome_translation = "#A9853D",
               chromatin_organization = "#556B5D",
               mitochondrial_respiration_oxphos = "#B45F4B",
               synaptic_signaling_vesicle = "#315B7D",
               neuron_projection_development = "#743100",
               autophagy_lysosome_endosome = "#7B6A91")
  if (!setequal(themes$theme_id, names(ids)))
    stop("Figure 3 programme ids do not cover the v3 theme registry.",
         call. = FALSE)
  data.frame(
    programme_id = unname(ids[themes$theme_id]),
    source_theme_id = themes$theme_id,
    programme_label = themes$label,
    programme_short = themes$label,
    programme_order = seq_len(nrow(themes)),
    colour = unname(colours[themes$theme_id]),
    stringsAsFactors = FALSE)
}

f3a_exemplars <- function() {
  data.frame(
    exemplar = 1:3,
    programme_id = c("synapse_vesicle", "rna_rnp", "mitochondria_oxphos"),
    dataset = c("neuron_neuropil", "neuron_soma", "microglia"),
    spatial_unit = c("CA3_sr", "CA2_sp", "CA1"),
    term_id = c("GO:0099536", "GO:0006397", "GO:0006119"),
    location_label = c("Neuropil CA3 SR", "Soma CA2", "Microglia ROI CA1"),
    stringsAsFactors = FALSE)
}

f3a_compartment_label <- function(dataset) {
  unname(c(neuron_neuropil = "Neuropil", neuron_soma = "Soma",
           microglia = "Microglia ROI")[dataset])
}

f3a_unit_label <- function(x) {
  toupper(gsub("_", " ", x, fixed = TRUE))
}

f3a_programme_terms <- function(inventory) {
  req <- c("dataset", "spatial_unit", "contrast", "GO_ID",
           "GO_description", "NES", "BH_FDR", "theme_id",
           "theme_claim_eligible")
  if (!all(req %in% names(inventory)))
    stop("Figure 3 adaptation inventory schema mismatch.", call. = FALSE)
  # The inventory collapses a term assigned to two themes into one row with
  # "a;b", so each theme is matched as a whole ;-delimited entry. Claim
  # eligibility is required as in f9_atlas_cells().
  eligible <- inventory$theme_claim_eligible %in% TRUE
  programmes <- f3a_programmes()
  out <- lapply(seq_len(nrow(programmes)), function(i) {
    p <- programmes[i, , drop = FALSE]
    in_theme <- grepl(paste0("(^|;)", p$source_theme_id[[1]], "($|;)"),
                      as.character(inventory$theme_id))
    z <- inventory[in_theme & eligible, , drop = FALSE]
    if (!nrow(z)) stop("No terms mapped to programme: ", p$programme_id,
                       call. = FALSE)
    z$programme_id <- p$programme_id[[1]]
    z$programme_label <- p$programme_label[[1]]
    z$programme_short <- p$programme_short[[1]]
    z$programme_order <- p$programme_order[[1]]
    z$programme_colour <- p$colour[[1]]
    z
  })
  z <- do.call(rbind, out)
  z <- z[!duplicated(z[c("programme_id", "dataset", "spatial_unit",
                         "contrast", "GO_ID")]), , drop = FALSE]
  rownames(z) <- NULL
  z
}

f3a_programme_cells <- function(inventory) {
  z <- f3a_programme_terms(inventory)
  key <- paste(z$programme_id, z$dataset, z$spatial_unit, z$contrast,
               sep = "\r")
  cells <- do.call(rbind, lapply(split(seq_len(nrow(z)), key), function(ix) {
    w <- z[ix, , drop = FALSE]
    data.frame(
      programme_id = w$programme_id[[1]],
      programme_label = w$programme_label[[1]],
      programme_short = w$programme_short[[1]],
      programme_order = w$programme_order[[1]],
      programme_colour = w$programme_colour[[1]],
      dataset = w$dataset[[1]],
      compartment = f3a_compartment_label(w$dataset[[1]]),
      spatial_unit = w$spatial_unit[[1]],
      spatial_unit_label = f3a_unit_label(w$spatial_unit[[1]]),
      contrast = w$contrast[[1]],
      median_NES = stats::median(w$NES, na.rm = TRUE),
      n_fdr_supported = sum(is.finite(w$BH_FDR) & w$BH_FDR < 0.05),
      n_constituent_terms = length(unique(w$GO_ID)),
      stringsAsFactors = FALSE)
  }))
  rownames(cells) <- NULL
  cells
}

f3a_adaptation_states <- function(inventory) {
  cells <- f3a_programme_cells(inventory)
  keys <- c("programme_id", "programme_label", "programme_short",
            "programme_order", "programme_colour", "dataset", "compartment",
            "spatial_unit", "spatial_unit_label")
  res <- cells[cells$contrast == "RES - CON", c(keys, "median_NES",
                                                 "n_fdr_supported",
                                                 "n_constituent_terms")]
  sus <- cells[cells$contrast == "SUS - CON", c(keys, "median_NES",
                                                 "n_fdr_supported",
                                                 "n_constituent_terms")]
  names(res)[match(c("median_NES", "n_fdr_supported", "n_constituent_terms"),
                   names(res))] <- c("RES_CON_median_NES", "RES_CON_n_fdr",
                                    "RES_CON_n_terms")
  names(sus)[match(c("median_NES", "n_fdr_supported", "n_constituent_terms"),
                   names(sus))] <- c("SUS_CON_median_NES", "SUS_CON_n_fdr",
                                    "SUS_CON_n_terms")
  states <- merge(res, sus, by = keys, all = TRUE, sort = FALSE)
  if (anyNA(states[c("RES_CON_median_NES", "SUS_CON_median_NES",
                     "RES_CON_n_fdr", "SUS_CON_n_fdr")]))
    stop("Incomplete RES-CON/SUS-CON programme-context pairing.", call. = FALSE)
  res_supported <- states$RES_CON_n_fdr > 0L
  sus_supported <- states$SUS_CON_n_fdr > 0L
  same_direction <- sign(states$RES_CON_median_NES) ==
    sign(states$SUS_CON_median_NES)

  # Transparent five-state classification:
  #   neither arm has an FDR-supported constituent term -> little detectable;
  #   only one supported arm -> that outcome-specific remodelling state;
  #   both arms supported -> shared/parallel when the programme medians have
  #   the same sign, divergent/opposing when their signs differ.
  states$adaptation_pattern <- ifelse(
    !res_supported & !sus_supported, "little detectable adaptation",
    ifelse(res_supported & !sus_supported, "resilience-specific remodeling",
      ifelse(!res_supported & sus_supported, "susceptibility-specific remodeling",
        ifelse(same_direction, "shared / parallel", "divergent / opposing"))))
  states$support_status <- ifelse(
    res_supported & sus_supported, "both control contrasts supported",
    ifelse(res_supported, "RES-CON supported only",
      ifelse(sus_supported, "SUS-CON supported only",
             "neither control contrast supported")))
  states$classification_rule <- paste0(
    "FDR support is any constituent GO term with BH FDR < 0.05 in the named ",
    "control contrast; direction is the sign of the median NES across all ",
    "mapped constituent terms. Non-support is labelled little detectable, ",
    "never passive.")
  ex <- f3a_exemplars()
  states$exemplar <- NA_integer_
  for (i in seq_len(nrow(ex))) {
    hit <- states$programme_id == ex$programme_id[[i]] &
      states$dataset == ex$dataset[[i]] &
      states$spatial_unit == ex$spatial_unit[[i]]
    states$exemplar[hit] <- ex$exemplar[[i]]
  }
  states
}

# Figure 3a: SUS-RES proteins with BH FDR < 0.05 per unit (the Figure 3 limma model) and, in CA2 SLM only, the
# robustness audit. Built from the imported tables of the primary pRoteomics tree (2026-11-23, eight animals; until then a
# hand-derived frozen table): the audit covers CA2 SLM alone, so FDR-supported proteins in other units are "not screened"
# (a dash), never counted as qualified.
F3A_UNITS <- data.frame(
  dataset = rep(c("neuron_neuropil", "neuron_soma", "microglia"), c(10L, 4L, 4L)),
  unit = c("CA1_so", "CA1_sr", "CA1_slm", "CA2_so", "CA2_sr", "CA2_slm", "CA3_so", "CA3_sr", "DG_mo", "DG_po",
           "CA1_sp", "CA2_sp", "CA3_sp", "DG_sg", "CA1", "CA2", "CA3", "DG"),
  display = c("CA1 SO", "CA1 SR", "CA1 SLM", "CA2 SO", "CA2 SR", "CA2 SLM", "CA3 SO", "CA3 SR", "DG MO", "DG PO",
              "CA1", "CA2", "CA3", "DG", "CA1", "CA2", "CA3", "DG"),
  xpos = 1:18, stringsAsFactors = FALSE)

f3a_dap_table <- function(panel) {
  counts <- hv_read_csv(repo_path(panel$primary_source))
  rob_path <- grep("CA2_SLM_DAP_robustness", unlist(panel$input_dependencies), value = TRUE, fixed = TRUE)
  if (length(rob_path) != 1L) stop("f3a_dap_burden: the CA2 SLM robustness audit is not declared once.", call. = FALSE)
  rob <- hv_read_csv(repo_path(rob_path))
  key <- ifelse(counts$dataset == "microglia", counts$spatial_unit, counts$route_unit)
  k <- match(paste(F3A_UNITS$dataset, F3A_UNITS$unit), paste(counts$dataset, key))
  if (nrow(counts) != 18L || anyNA(k)) stop("f3a_dap_burden: the SUS-RES counts do not cover the 18 units.", call. = FALSE)
  z <- F3A_UNITS
  z$canonical <- as.integer(counts$n_DAP_FDR05[k])
  slm <- z$dataset == "neuron_neuropil" & z$unit == "CA2_slm"
  cls <- as.character(rob$CA2_SLM_robustness_class)
  if (length(cls) != z$canonical[slm] || !all(cls %in% names(f9_qc_class_labels)))
    stop("f3a_dap_burden: the CA2 SLM audit (", length(cls), " proteins) does not match the CA2 SLM count (",
         z$canonical[slm], ").", call. = FALSE)
  n_cls <- function(x) sum(cls == x)
  z$robustness_qualified <- ifelse(z$canonical == 0L, 0L, NA_integer_)
  z$robustness_qualified[slm] <- n_cls("robust_to_missingness_and_QC")
  z$screening <- ifelse(slm, "CA2 SLM robustness audit", ifelse(z$canonical == 0L, "no FDR-supported protein", "not screened"))
  z$screen_note <- ifelse(slm, sprintf("CA2 SLM robustness audit: %d robustness-qualified", z$robustness_qualified),
                          ifelse(z$canonical == 0L, "no FDR-supported protein",
                                 "not screened (no robustness audit outside CA2 SLM)"))
  z$reading <- sprintf(paste0(
    "%d of 18 spatial units have no FDR-supported SUS-RES protein. %d FDR-supported in total, %d of them in CA2 SLM: ",
    "%d robustness-qualified, %d imputation-sensitive, %d depth-sensitive and %d with insufficient observed data. ",
    "The %d in other units were not screened."),
    sum(z$canonical == 0L), sum(z$canonical), z$canonical[slm], n_cls("robust_to_missingness_and_QC"),
    n_cls("supported_but_QC_sensitive"), n_cls("not_claimable_due_to_QC"), n_cls("insufficient_observed_data"),
    sum(z$canonical[!slm]))
  z
}

f3a_dap_burden <- function(panel, svg_path, csv_path, w_mm, h_mm) {
  z <- f3a_dap_table(panel)
  fam <- hf_fam()
  long <- rbind(
    data.frame(xpos = z$xpos, row = 2L, n = z$canonical),
    data.frame(xpos = z$xpos, row = 1L, n = z$robustness_qualified))
  long$label <- ifelse(is.na(long$n), "\u2013", as.character(long$n))
  long$colour <- ifelse(is.na(long$n) | long$n == 0L, "grey76",
                        ifelse(long$row == 2L, "grey12", "#B45F4B"))
  labs <- data.frame(
    row = c(2, 1),
    label = c(sprintf("FDR-supported DAPs (%d)", sum(z$canonical)),
              sprintf("Robustness-qualified (%d)", sum(z$robustness_qualified, na.rm = TRUE))))
  p <- ggplot2::ggplot(long, ggplot2::aes(xpos, row)) +
    ggplot2::geom_tile(fill = "grey97", colour = "white", linewidth = 0.3) +
    ggplot2::geom_text(ggplot2::aes(label = label), colour = long$colour,
                       family = fam, size = hf_sz(5.2),
                       fontface = ifelse(!is.na(long$n) & long$n > 0, "bold", "plain")) +
    ggplot2::geom_text(data = labs,
      ggplot2::aes(x = -3.2, y = row, label = label), inherit.aes = FALSE,
      hjust = 0, family = fam, size = hf_sz(5.0), colour = "grey18") +
    ggplot2::scale_x_continuous(limits = c(-3.4, 18.5), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(0.45, 2.55), expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = NULL) + hf_theme_tile() +
    ggplot2::theme(axis.text = ggplot2::element_blank(),
                   plot.margin = ggplot2::margin(0.5, 1, 0, 1, "mm"))
  z$summary_rule <- paste0(
    "SUS-RES proteins with BH FDR < 0.05 per unit (limma, the Figure 3 model); robustness audit in CA2 SLM only; ",
    "FDR-supported proteins in other units were not screened (robustness_qualified NA, drawn as a dash); ",
    "no new differential analysis.")
  write_csv_safe(z, csv_path)
  hv_save_panel(p, svg_path, w_mm, h_mm)
  invisible(list(status = "ok"))
}

f3a_atlas <- function(panel, svg_path, csv_path, w_mm, h_mm) {
  inv <- hv_read_csv(repo_path(panel$primary_source))
  cells <- f3a_programme_cells(inv)
  cells <- cells[cells$contrast == "SUS - RES", , drop = FALSE]
  programmes <- f3a_programmes()
  cells$programme_label <- factor(cells$programme_label,
    levels = rev(programmes$programme_label))
  ds_levels <- c("neuron_neuropil", "neuron_soma", "microglia")
  cells$compartment <- factor(cells$compartment,
    levels = f3a_compartment_label(ds_levels))
  unit_order <- c("CA1_so", "CA1_sr", "CA1_slm", "CA2_so", "CA2_sr",
                  "CA2_slm", "CA3_so", "CA3_sr", "DG_mo", "DG_po",
                  "CA1_sp", "CA2_sp", "CA3_sp", "DG_sg",
                  "CA1", "CA2", "CA3", "DG")
  cells$spatial_unit_label <- factor(cells$spatial_unit_label,
    levels = f3a_unit_label(unit_order))
  ex <- f3a_exemplars()
  cells$exemplar <- NA_integer_
  for (i in seq_len(nrow(ex))) {
    hit <- cells$programme_id == ex$programme_id[[i]] &
      cells$dataset == ex$dataset[[i]] &
      cells$spatial_unit == ex$spatial_unit[[i]]
    cells$exemplar[hit] <- ex$exemplar[[i]]
  }
  # Square tiles with an even gap (house style), the three compartments a gap
  # apart, and the headers on top: compartment, then region over its layers
  # (neuropil) or one region per column (soma, microglia-enriched ROI).
  tile <- hv_tile()
  ny <- nlevels(cells$programme_label)
  lay <- sg_atlas_layout(cells$spatial_unit, cells$dataset, ny)
  cells$xpos <- lay$x_of(cells$spatial_unit, cells$dataset)
  cells$ypos <- as.integer(cells$programme_label)
  if (anyNA(cells$xpos)) stop("f3a_atlas: a cell has no place in the spatial order.", call. = FALSE)
  supported <- cells[cells$n_fdr_supported > 0, , drop = FALSE]
  selected <- cells[!is.na(cells$exemplar), , drop = FALSE]
  fam <- hf_fam()
  p <- ggplot2::ggplot(cells, ggplot2::aes(xpos, ypos)) +
    ggplot2::geom_tile(ggplot2::aes(fill = median_NES), width = tile, height = tile) +
    ggplot2::geom_point(data = supported,
      ggplot2::aes(size = n_fdr_supported), shape = 16, colour = "grey15",
      alpha = 0.9) +
    ggplot2::geom_tile(data = selected, width = tile, height = tile, fill = NA,
                       colour = "black", linewidth = 0.65) +
    # The exemplar number sits in the outlined cell's top-left corner, so the
    # cell's own count dot stays visible and keeps its area meaning.
    ggplot2::geom_label(data = selected,
      ggplot2::aes(label = exemplar), family = fam, fontface = "bold",
      size = hf_sz(4.6), colour = "black", fill = scales::alpha("white", 0.9),
      linewidth = 0, label.padding = ggplot2::unit(0.08, "mm"),
      nudge_x = -0.30, nudge_y = 0.22) +
    sg_atlas_headers(lay, fam, hf_sz(5.0), hf_sz(5.4)) +
    # the manuscript's fixed NES limit (palette v3.2), shared with ED9 and the
    # cards: a median NES beyond it takes full colour, the sidecar keeps it
    hv_diverging(measure = "nes", name = "Median NES\n(SUS \u2212 RES)") +
    ggplot2::scale_size_area(
      name = "FDR-supported\nGO terms",
      breaks = c(1, 5, 10, 20), limits = c(1, max(supported$n_fdr_supported)),
      max_size = 2.5) +
    # colourbar above the dot-size key, pinned: unpinned, ggplot orders the two
    # guides by a hash of their content, so a label change can swap them
    ggplot2::guides(fill = ggplot2::guide_colourbar(
                      order = 1,
                      theme = ggplot2::theme(legend.key.height = grid::unit(26, "pt"))),
                    size = ggplot2::guide_legend(order = 2)) +
    ggplot2::scale_x_continuous(expand = c(0, 0)) +
    ggplot2::scale_y_continuous(breaks = seq_len(ny), labels = levels(cells$programme_label),
                                expand = c(0, 0)) +
    ggplot2::coord_fixed(ratio = 1, xlim = lay$xlim, ylim = lay$ylim, clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) + hf_theme_tile() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(size = HF_MIN_PT, colour = "grey15"),
      legend.position = "right",
      legend.title = ggplot2::element_text(size = HF_MIN_PT),
      legend.text = ggplot2::element_text(size = HF_MIN_PT),
      legend.justification = "top",
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      legend.spacing.y = ggplot2::unit(4, "pt"),
      plot.margin = ggplot2::margin(0.5, 1, 0.5, 1, "mm"))
  cells$atlas_summary <- paste0(
    "median NES across mapped constituent terms; dot size is the number with ",
    "BH FDR < 0.05; outlined 1-3 cells link to exemplar cards")
  # the colour limit this panel draws, recorded so the audits compare it with
  # the other NES panels (ED6 a/b record theirs the same way)
  cells$shared_NES_scale_limit <- hv_diverging_limit("nes")
  write_csv_safe(cells, csv_path)
  hv_save_panel(p, svg_path, w_mm, h_mm)
  invisible(list(status = "ok"))
}

f3a_state_map <- function(panel, svg_path, csv_path, w_mm, h_mm) {
  inv <- hv_read_csv(repo_path(panel$primary_source))
  z <- f3a_adaptation_states(inv)
  programmes <- f3a_programmes()
  cols <- stats::setNames(programmes$colour, programmes$programme_short)
  z$programme_short <- factor(z$programme_short,
                              levels = programmes$programme_short)
  z$compartment <- factor(z$compartment,
    levels = c("Neuropil", "Soma", "Microglia ROI"))
  z$supported_any <- z$RES_CON_n_fdr > 0 | z$SUS_CON_n_fdr > 0
  lim <- ceiling(max(abs(c(z$RES_CON_median_NES, z$SUS_CON_median_NES))) /
                   0.25) * 0.25 + 0.5
  # No region labels in the square (2026-10-30): at this size they overlapped
  # each other and the points. The legend names the sign quadrants (same sign:
  # shared / parallel; opposite sign: divergent / opposing) and the grey square
  # (both medians within 0.35 of zero).
  ex <- z[!is.na(z$exemplar), , drop = FALSE]
  # Each exemplar number takes the diagonal position just outside its ring
  # that has the fewest other points near it and stays inside the panel.
  off <- 0.36
  cand <- expand.grid(dx = c(-off, off), dy = c(off, -off))
  pick <- lapply(seq_len(nrow(ex)), function(i) {
    x <- ex$RES_CON_median_NES[[i]] + cand$dx
    y <- ex$SUS_CON_median_NES[[i]] + cand$dy
    crowd <- vapply(seq_along(x), function(k)
      sum((z$RES_CON_median_NES - x[[k]])^2 +
            (z$SUS_CON_median_NES - y[[k]])^2 < 0.3^2), numeric(1))
    crowd[abs(x) > lim - 0.3 | abs(y) > lim - 0.3] <- Inf
    k <- which.min(crowd)
    c(x[[k]], y[[k]])
  })
  ex$label_x <- vapply(pick, `[[`, numeric(1), 1L)
  ex$label_y <- vapply(pick, `[[`, numeric(1), 2L)
  fam <- hf_fam()
  p <- ggplot2::ggplot(z, ggplot2::aes(RES_CON_median_NES,
                                       SUS_CON_median_NES)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.25) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey75", linewidth = 0.25) +
    ggplot2::annotate("rect", xmin = -0.35, xmax = 0.35,
      ymin = -0.35, ymax = 0.35, fill = "grey95", colour = NA) +
    ggplot2::geom_point(ggplot2::aes(colour = programme_short,
                                    shape = compartment,
                                    alpha = supported_any),
                        size = 1.65, stroke = 0.35) +
    ggplot2::geom_point(data = ex,
      shape = 21, fill = NA, colour = "black", size = 3.0, stroke = 0.65) +
    ggplot2::geom_label(data = ex,
      ggplot2::aes(label_x, label_y, label = exemplar), colour = "black",
      family = fam, fontface = "bold", size = hf_sz(4.8),
      fill = scales::alpha("white", 0.85), linewidth = 0,
      label.padding = ggplot2::unit(0.2, "mm")) +
    ggplot2::scale_colour_manual(values = cols, name = "GO programme") +
    ggplot2::scale_shape_manual(values = c(16, 17, 15), name = "Compartment") +
    ggplot2::scale_alpha_manual(values = c("FALSE" = 0.28, "TRUE" = 0.88),
      guide = "none") +
    ggplot2::scale_x_continuous(labels = hv_minus_labels) +
    ggplot2::scale_y_continuous(labels = hv_minus_labels) +
    ggplot2::coord_equal(xlim = c(-lim, lim), ylim = c(-lim, lim),
                         expand = FALSE) +
    ggplot2::labs(x = "Median NES (RES − CON)",
                  y = "Median NES (SUS − CON)") + hf_theme(grid = "both") +
    ggplot2::theme(
      axis.text = ggplot2::element_text(size = HF_MIN_PT),
      axis.title = ggplot2::element_text(size = hf_pt(5.2)),
      # the keys stacked below the square, as the narrow left column of the
      # page needs (2026-10-20)
      legend.position = "bottom",
      legend.box = "vertical",
      legend.direction = "vertical",
      legend.box.just = "left",
      legend.title = ggplot2::element_text(size = HF_MIN_PT),
      legend.text = ggplot2::element_text(size = HF_MIN_PT),
      legend.key.height = ggplot2::unit(2.2, "mm"),
      legend.spacing.y = ggplot2::unit(1, "mm"),
      legend.justification = "left",
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      plot.margin = ggplot2::margin(0.5, 1, 0.5, 1, "mm"))
  write_csv_safe(z, csv_path)
  hv_save_panel(p, svg_path, w_mm, h_mm)
  invisible(list(status = "ok"))
}

f3a_pattern_burden <- function(panel, svg_path, csv_path, w_mm, h_mm) {
  inv <- hv_read_csv(repo_path(panel$primary_source))
  z <- f3a_adaptation_states(inv)
  patterns <- c("resilience-specific remodeling",
                "susceptibility-specific remodeling", "shared / parallel",
                "divergent / opposing", "little detectable adaptation")
  # The five columns are ~6 mm apart, narrower than any two-line label, so
  # the class names are slanted rather than stacked.
  short <- c("RES-specific", "SUS-specific", "Shared / parallel",
             "Divergent / opposing", "Little detectable")
  compartments <- c("Neuropil", "Soma", "Microglia ROI")
  grid <- expand.grid(compartment = compartments,
                      adaptation_pattern = patterns,
                      stringsAsFactors = FALSE)
  tab <- as.data.frame(table(z$compartment, z$adaptation_pattern),
                       stringsAsFactors = FALSE)
  names(tab) <- c("compartment", "adaptation_pattern", "n")
  out <- merge(grid, tab, by = c("compartment", "adaptation_pattern"),
               all.x = TRUE, sort = FALSE)
  out$n[is.na(out$n)] <- 0L
  totals <- aggregate(n ~ compartment, out, sum)
  out$total_programme_contexts <- totals$n[match(out$compartment,
                                                  totals$compartment)]
  out$fraction <- out$n / out$total_programme_contexts
  out$pattern_short <- short[match(out$adaptation_pattern, patterns)]
  out$pattern_short <- factor(out$pattern_short, levels = short)
  out$compartment <- factor(out$compartment, levels = rev(compartments))
  out$classification_rule <- unique(z$classification_rule)[[1]]
  # Pattern fills follow the group palette (v3): an arm that remodels in one
  # stressed group takes that group's colour; the shared and the opposing arm
  # take neutral hues that no group or GO programme (panel c) uses; "little
  # detectable" is a pale grey. Symbols carry no outline (house style).
  gc <- hv_group_colours()
  fills <- c(gc[["RES"]], gc[["SUS"]], "#708A75", "#3D3D3D", "grey88")
  ink <- c("black", "black", "black", "white", "black")
  out$count_ink <- ink[match(out$adaptation_pattern, patterns)]
  p <- ggplot2::ggplot(out, ggplot2::aes(pattern_short, compartment)) +
    ggplot2::geom_point(ggplot2::aes(size = fraction, colour = adaptation_pattern),
                        shape = 16, alpha = 0.9) +
    ggplot2::geom_text(data = out[out$count_ink == "black", , drop = FALSE],
                       ggplot2::aes(label = n), colour = "black",
                       family = hf_fam(), size = hf_sz(4.7)) +
    ggplot2::geom_text(data = out[out$count_ink == "white", , drop = FALSE],
                       ggplot2::aes(label = n), colour = "white",
                       family = hf_fam(), size = hf_sz(4.7)) +
    ggplot2::scale_colour_manual(values = stats::setNames(fills, patterns),
                                 guide = "none") +
    ggplot2::scale_size_area(max_size = 7, limits = c(0, 1),
      breaks = c(0.25, 0.5, 0.75), labels = scales::percent,
      name = "Fraction") +
    ggplot2::guides(size = ggplot2::guide_legend(
      override.aes = list(colour = "grey60"))) +
    ggplot2::labs(x = NULL, y = NULL) + hf_theme(grid = "none") +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(size = HF_MIN_PT, angle = 35,
                                          hjust = 1, vjust = 1),
      axis.text.y = ggplot2::element_text(size = HF_MIN_PT),
      axis.ticks = ggplot2::element_blank(),
      legend.position = "right",
      legend.title = ggplot2::element_text(size = HF_MIN_PT),
      legend.text = ggplot2::element_text(size = HF_MIN_PT),
      legend.key.width = ggplot2::unit(3, "mm"),
      legend.box.spacing = ggplot2::unit(0.5, "mm"),
      plot.margin = ggplot2::margin(1, 0.5, 0.5, 0.5, "mm"))
  write_csv_safe(out[, setdiff(names(out), "count_ink"), drop = FALSE], csv_path)
  hv_save_panel(p, svg_path, w_mm, h_mm)
  invisible(list(status = "ok"))
}

f3a_card_data <- function(inventory, exemplar_id, n_terms = 3L) {
  ex <- f3a_exemplars()
  ex <- ex[ex$exemplar == exemplar_id, , drop = FALSE]
  if (nrow(ex) != 1L) stop("Unknown Figure 3 exemplar: ", exemplar_id,
                           call. = FALSE)
  z <- f3a_programme_terms(inventory)
  z <- z[z$programme_id == ex$programme_id & z$dataset == ex$dataset &
           z$spatial_unit == ex$spatial_unit, , drop = FALSE]
  sr <- z[z$contrast == "SUS - RES", , drop = FALSE]
  sr <- sr[order(sr$BH_FDR, -abs(sr$NES), sr$GO_ID), , drop = FALSE]
  chosen <- unique(c(ex$term_id, sr$GO_ID))
  chosen <- utils::head(chosen, n_terms)
  out <- z[z$GO_ID %in% chosen &
             z$contrast %in% c("RES - CON", "SUS - CON", "SUS - RES"),
           , drop = FALSE]
  if (nrow(out) != 3L * length(chosen) ||
      anyDuplicated(out[c("GO_ID", "contrast")]))
    stop("Exemplar card lacks an exact three-contrast term set.", call. = FALSE)
  out$term_order <- match(out$GO_ID, chosen)
  out$curve_term <- out$GO_ID == ex$term_id
  out$exemplar <- exemplar_id
  out$location_label <- ex$location_label
  out
}

f3a_exemplar_card <- function(panel, svg_path, csv_path, w_mm, h_mm) {
  inv <- hv_read_csv(repo_path(panel$primary_source))
  idx <- as.integer(panel$exemplar)
  z <- f3a_card_data(inv, idx)
  ex <- f3a_exemplars()[f3a_exemplars()$exemplar == idx, , drop = FALSE]
  programmes <- f3a_programmes()
  prog <- programmes[programmes$programme_id == ex$programme_id, , drop = FALSE]
  contrast_order <- c("RES - CON", "SUS - CON", "SUS - RES")
  z$contrast <- factor(z$contrast, levels = contrast_order,
                       labels = c("R−C", "S−C", "S−R"))
  desc <- unique(z[c("GO_ID", "GO_description", "term_order", "curve_term")])
  desc <- desc[order(desc$term_order), , drop = FALSE]
  desc$term_label <- vapply(desc$GO_description, function(x)
    paste(utils::head(strwrap(x, width = 24L), 2L), collapse = "\n"),
    character(1))
  # the term the curve beside the card shows is set in bold
  desc$term_label <- gsub("\n", "<br>", desc$term_label, fixed = TRUE)
  desc$term_label[desc$curve_term] <- paste0("**", desc$term_label[desc$curve_term], "**")
  z$term_label <- desc$term_label[match(z$GO_ID, desc$GO_ID)]
  z$term_label <- factor(z$term_label, levels = rev(desc$term_label))
  z$supported <- is.finite(z$BH_FDR) & z$BH_FDR < 0.05
  tile <- hv_tile()
  p <- ggplot2::ggplot(z, ggplot2::aes(contrast, term_label)) +
    ggplot2::geom_tile(ggplot2::aes(fill = NES), width = tile, height = tile) +
    ggplot2::geom_tile(data = z[z$supported, , drop = FALSE], fill = NA,
                       colour = "black", linewidth = 0.55, width = tile, height = tile) +
    # black: at least 5:1 also on the saturated blue end
    ggplot2::geom_text(ggplot2::aes(label = hv_minus(sprintf("%.1f", NES))),
                       family = hf_fam(), size = hf_sz(4.8), colour = "black") +
    # the same fixed NES limit as the atlas (palette v3.2): a term beyond it
    # takes full colour, and every tile prints its NES
    hv_diverging(measure = "nes", name = "NES") +
    ggplot2::coord_fixed(ratio = 1) +
    ggplot2::labs(x = NULL, y = NULL) +
    hf_theme_tile() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(size = HF_MIN_PT, face = "bold"),
      axis.text.y = ggtext::element_markdown(size = HF_MIN_PT, lineheight = 0.95,
                                             family = hf_fam()),
      legend.position = "none",
      plot.margin = ggplot2::margin(0.5, 1, 0.5, 1, "mm"))
  # the colour limit the tiles draw (no colourbar: the printed NES disclose it)
  z$shared_NES_strip_limit <- hv_diverging_limit("nes")
  write_csv_safe(z, csv_path)
  hv_save_panel(p, svg_path, w_mm, h_mm)
  invisible(list(status = "ok"))
}

#' The header of an exemplar row: its number in the programme colour and the
#' context and programme it shows (the cards, curves and proteins beside it
#' carry no title of their own).
f3a_row_header <- function(panel, svg_path, csv_path, w_mm, h_mm) {
  idx <- as.integer(panel$exemplar)
  ex <- f3a_exemplars()[f3a_exemplars()$exemplar == idx, , drop = FALSE]
  prog <- f3a_programmes()
  prog <- prog[prog$programme_id == ex$programme_id, , drop = FALSE]
  fam <- hf_fam()
  # x in millimetres from the box's left edge, clear of the panel letter
  p <- ggplot2::ggplot() +
    ggplot2::annotate("point", x = 6, y = 0.5, shape = 21, size = 3.4, stroke = 0.5,
                      colour = prog$colour, fill = "white") +
    ggplot2::annotate("text", x = 6, y = 0.5, label = idx, family = fam,
                      fontface = "bold", size = hf_sz(5.2), colour = prog$colour) +
    ggplot2::annotate("text", x = 8.6, y = 0.5, hjust = 0, family = fam,
                      fontface = "bold", size = hf_sz(5.6), colour = "grey10",
                      label = paste(ex$location_label, prog$programme_label)) +
    ggplot2::coord_cartesian(xlim = c(0, w_mm), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void(base_family = fam)
  write_csv_safe(data.frame(exemplar = idx, context = ex$location_label,
                            programme = prog$programme_label, term_id = ex$term_id,
                            stringsAsFactors = FALSE), csv_path)
  hv_save_panel(p, svg_path, w_mm, h_mm)
  invisible(list(status = "ok"))
}

#' An empty box: the space for a schematic drawn by hand.
f3a_blank <- function(panel, svg_path, csv_path, w_mm, h_mm) {
  p <- ggplot2::ggplot() + ggplot2::theme_void()
  write_csv_safe(data.frame(panel = as.character(panel$id),
                            note = "space for a schematic drawn by hand; no data",
                            stringsAsFactors = FALSE), csv_path)
  hv_save_panel(p, svg_path, w_mm, h_mm)
  invisible(list(status = "ok"))
}

f3a_curve <- function(panel, svg_path, csv_path, w_mm, h_mm) {
  idx <- as.integer(panel$exemplar)
  ex <- f3a_exemplars()[f3a_exemplars()$exemplar == idx, , drop = FALSE]
  src <- repo_path("source_data", "pRoteomics", "figure_03_adaptation")
  selection <- hv_read_csv(file.path(src, "selection.csv"))
  curves <- hv_read_csv(file.path(src, "running_enrichment_curves.csv"))
  s <- selection[selection$GO_ID == ex$term_id &
                   selection$dataset == ex$dataset &
                   selection$spatial_unit == ex$spatial_unit, , drop = FALSE]
  z <- curves[curves$GO_ID == ex$term_id, , drop = FALSE]
  z <- z[order(z$rank), , drop = FALSE]
  if (nrow(s) != 1L || nrow(z) != s$n_ranked || sum(z$peak) != 1L)
    stop("Frozen enrichment curve does not match exemplar ", idx, ".",
         call. = FALSE)
  programmes <- f3a_programmes()
  prog <- programmes[programmes$programme_id == ex$programme_id, , drop = FALSE]
  ticks <- z[z$hit, , drop = FALSE]
  curve <- ggplot2::ggplot(z, ggplot2::aes(rank, running_ES)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey72", linewidth = 0.25) +
    ggplot2::geom_line(colour = prog$colour, linewidth = 0.55) +
    ggplot2::geom_vline(xintercept = s$peak_rank, colour = "grey55",
                        linewidth = 0.25, linetype = "22") +
    ggplot2::scale_x_continuous(limits = c(1, s$n_ranked),
      breaks = c(1, s$n_ranked), labels = c("SUS", "RES"),
      expand = c(0, 0)) +
    ggplot2::scale_y_continuous(labels = hv_minus_labels) +
    ggplot2::labs(title = paste0(s$GO_description, "  (", s$GO_ID, ")"),
      subtitle = f9_curve_stat_label(s$NES, s$BH_FDR),
      x = NULL, y = "Running ES") + hf_theme(grid = "none") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = hf_pt(5.2), face = "bold",
                                         margin = ggplot2::margin(b = 1.2)),
      plot.subtitle = ggplot2::element_text(size = HF_MIN_PT, colour = "grey40"),
      axis.text = ggplot2::element_text(size = HF_MIN_PT),
      axis.title.y = ggplot2::element_text(size = hf_pt(5.0)),
      plot.margin = ggplot2::margin(0.5, 1, 0, 1, "mm"))
  rug <- ggplot2::ggplot(ticks, ggplot2::aes(rank)) +
    ggplot2::geom_segment(ggplot2::aes(xend = rank, y = 0, yend = 1),
                          colour = prog$colour, linewidth = 0.13) +
    ggplot2::scale_x_continuous(limits = c(1, s$n_ranked), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::theme_void(base_family = hf_fam()) +
    ggplot2::theme(plot.margin = ggplot2::margin(0, 1, 0.5, 1, "mm"))
  p <- patchwork::wrap_plots(curve, rug, ncol = 1, heights = c(0.82, 0.18))
  z$dataset <- ex$dataset
  z$spatial_unit <- ex$spatial_unit
  z$GO_description <- s$GO_description
  z$NES <- s$NES
  z$BH_FDR <- s$BH_FDR
  z$selection_rule <- s$selection_rule
  write_csv_safe(z, csv_path)
  hv_save_panel(p, svg_path, w_mm, h_mm)
  invisible(list(status = "ok"))
}

f3a_protein_limit <- local({
  cache <- NULL
  function() {
    if (!is.null(cache)) return(cache)
    ex <- f3a_exemplars()
    z <- hv_read_csv(repo_path("source_data", "pRoteomics",
                               "figure_03_adaptation",
                               "protein_zoom_values.csv"))
    z <- z[z$GO_ID %in% ex$term_id, , drop = FALSE]
    cache <<- ceiling(max(abs(z$log2FC), na.rm = TRUE) / 0.05) * 0.05
    cache
  }
})

f3a_proteins <- function(panel, svg_path, csv_path, w_mm, h_mm) {
  idx <- as.integer(panel$exemplar)
  ex <- f3a_exemplars()[f3a_exemplars()$exemplar == idx, , drop = FALSE]
  z <- hv_read_csv(repo_path(panel$primary_source))
  z <- z[z$GO_ID == ex$term_id & z$dataset == ex$dataset &
           z$spatial_unit == ex$spatial_unit, , drop = FALSE]
  if (!nrow(z) || nrow(z) != 3L * length(unique(z$gene)))
    stop("Frozen leading-edge protein source is incomplete for exemplar ", idx,
         ".", call. = FALSE)
  result <- f9_protein_zoom_plot(
    z, f3a_protein_limit(), show_legend = idx == 3L,
    contrast_raw = c("RES - CON", "SUS - CON", "SUS - RES"),
    contrast_display = c("RES−CON", "SUS−CON", "SUS−RES"),
    axis_breaks = c(-0.8, 0, 0.8), panel_scope = "three exemplar",
    fdr_min = min(z$BH_FDR, na.rm = TRUE), mark_significant = TRUE,
    legend_position = if (idx == 3L) "bottom" else "inside")
  result$source_data$GO_ID <- ex$term_id
  result$source_data$dataset <- ex$dataset
  result$source_data$spatial_unit <- ex$spatial_unit
  result$source_data$selection_note <- paste0(
    "up to seven leading-edge genes ranked by absolute stored GSEA rank ",
    "statistic; protein effects are descriptive and not independent validation")
  write_csv_safe(result$source_data, csv_path)
  hv_save_panel(result$plot, svg_path, w_mm, h_mm)
  invisible(list(status = "ok"))
}
