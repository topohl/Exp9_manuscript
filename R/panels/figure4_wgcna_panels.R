# Figure 4, WGCNA half (candidate): the co-abundance modules as the link between Figure 2
# (control anatomy) and Figure 3 (outcome GO families).
#
#   a  module bridge: one row per module; its control spatial profile (Figure 2 axis) beside
#      the Figure 3 families it carries. Column layout "blocks" (the 18 units of Figure 3b, each
#      row in its own compartment's columns; chosen 2026-10-30) or "compact". Row labels are the
#      rule-based module labels ("original") or their short forms ("short").
#   b  one of three candidates:
#        territory  neuropil modules averaged by Figure 2j input territory and by region, with
#                   the exact-enumeration q of each grouping
#        scatter    the same territory contrasts as a plane: perforant path and mossy fibre, each
#                   minus the remaining laminae, with animal CIs (the first candidate b)
#        wheel      all 35 modules: Figure 3 family rings and the control spatial class
#   c  space for the stain predictions (protein list pending)
#
# Downstream only. Draws the values of one bundle (F4W_FILES) and, for the wheel, the frozen
# wheel structure of the theme-composition candidate; computes geometry, display order, group
# means of drawn values and colours, never a statistic. Phenotype-blind: no group effect is drawn.
#
# Needs R/panels/proteomics_style.R, proteomics_panels_figure2.R, spatial_grammar_utils.R,
# proteomics_panels_main.R, figure3_adaptation_panels.R (family labels and colours) and
# wgcna_theme_composition_panels.R (wheel geometry).

F4W_FILES <- c("modules.csv", "module_profiles.csv", "territory_plane.csv", "figure2_links.csv",
               "family_composition.csv", "exemplar_modules.csv", "input_manifest.csv")
F4W_LAYOUTS <- c("compact", "blocks")
F4W_LABELS <- c("original", "short")
F4W_DATASETS <- c("neuron_neuropil", "neuron_soma", "microglia")
F4W_PREFIX <- c(neuron_neuropil = "NP", neuron_soma = "SO", microglia = "ROI")
F4W_GROUPS <- c(rna_chromatin = "RNA processing / chromatin",
                mitochondria = "Mitochondrial respiration",
                synaptic_projection = "Synaptic signalling / projection",
                autophagy_endolysosomal = "Autophagy / endolysosomal",
                figure2_links = "Other modules")
F4W_FAMILY_SHORT <- c(rna_processing_splicing_rnp = "RNA processing", ribosome_translation = "Translation",
                      chromatin_organization = "Chromatin", mitochondrial_respiration_oxphos = "Respiration",
                      synaptic_signaling_vesicle = "Synaptic signalling", neuron_projection_development = "Projection",
                      autophagy_lysosome_endosome = "Autophagy")
# Figure 2j input territories; every other neuropil lamina is the common reference ("other")
F4W_TERRITORY <- c(CA1_slm = "PP", CA2_slm = "PP", DG_mo = "PP", CA3_sr = "MF", DG_po = "MF")
# Colour limit of the control profile (unit mean minus the module's mean over units, in eigengene SD over all
# acquisitions of the compartment). A measure no other figure shares, so it takes its own symmetric limit:
# with 4 units a profile cannot exceed about 1.5 SD, and 1.5 lets soma and ROI rows reach full colour.
F4W_SD_LIMIT <- 1.5
# Stability column (eight animals, 2026-11-23): bilateral reproducibility, the median over the animals of the
# left-right r of the module's spatial profile (modules.csv stability_label); rows the pipeline classes as poor
# bilateral reproducibility (modules.csv fragile) are drawn grey / faded.
F4W_STABILITY_HEADER <- "Left–right r"
F4W_EXEMPLAR1_MIN <- 0.10   # b shows the share of exemplar 1's leading edge from this share on
F4W_RESTATES_P <- 0.95      # a Figure 2 link whose selection-matched null P is at least this restates its term
F4W_WRAP <- 52              # original labels wrap at this many characters (two lines at most)
F4W_LINE_EXTRA <- 0.16      # extra row spacing (cells) above and below a two-line label
F4W_CLASS_FILL <- c(dominant = "grey25", shared_top = "grey62", no_structure = "grey88")

# ------------------------------------------------------------------ inputs

f4w_read <- function(dir) {
  miss <- F4W_FILES[!file.exists(file.path(dir, F4W_FILES))]
  if (length(miss)) stop("Figure 4 WGCNA bundle incomplete: ", paste(miss, collapse = ", "), call. = FALSE)
  rd <- function(f, ...) utils::read.csv(file.path(dir, f), stringsAsFactors = FALSE, check.names = FALSE, ...)
  x <- list(modules = rd("modules.csv", colClasses = c(stability_label = "character")), profiles = rd("module_profiles.csv"),
            territory = rd("territory_plane.csv"), links = rd("figure2_links.csv"),
            composition = rd("family_composition.csv"), exemplars = rd("exemplar_modules.csv"))
  m <- x$modules
  if (!setequal(unique(m$dataset), F4W_DATASETS) || anyDuplicated(m[c("dataset", "module_id")]))
    stop("modules.csv must list each module of the three compartments once.", call. = FALSE)
  if (!all(m$bridge_group[m$in_bridge %in% TRUE] %in% names(F4W_GROUPS)))
    stop("modules.csv names a bridge group the renderer does not know.", call. = FALSE)
  if (!all(m$spatial_class %in% names(F4W_CLASS_FILL)))
    stop("modules.csv has an unknown spatial class.", call. = FALSE)
  if (!is.logical(m$fragile) || anyNA(m$fragile) || !is.character(m$stability_label) || anyNA(m$stability_label))
    stop("modules.csv needs the stability columns fragile and stability_label.", call. = FALSE)
  need <- c("con_sd", "module_share_of_universe", "null_p_link", "reference_laminae", "q_region")
  have <- c(names(x$profiles), names(x$composition), names(x$links), names(x$territory))
  if (!all(need %in% have)) stop("Figure 4 WGCNA bundle lacks: ", paste(setdiff(need, have), collapse = ", "), call. = FALSE)
  x$profiles$unit <- sg_resolve_unit(x$profiles$spatial_unit, x$profiles$dataset)
  x$links$unit <- sg_resolve_unit(x$links$spatial_unit, x$links$dataset)
  x$exemplars$unit <- sg_resolve_unit(x$exemplars$spatial_unit, x$exemplars$dataset)
  u <- sg_units()
  other <- setdiff(u$analysis_key[u$dataset == "neuron_neuropil"], names(F4W_TERRITORY))
  ref <- unique(unlist(strsplit(x$territory$reference_laminae, ";", fixed = TRUE)))
  if (!setequal(ref, other)) stop("The bundle's reference laminae are not the laminae outside PP and MF.", call. = FALSE)
  x
}

f4w_families <- function(labels = "short") {
  p <- f3a_programmes()
  data.frame(theme_id = p$source_theme_id, short = unname(F4W_FAMILY_SHORT[p$source_theme_id]),
             label = p$programme_label, colour = p$colour, order = p$programme_order,
             name = if (match.arg(labels, F4W_LABELS) == "short") unname(F4W_FAMILY_SHORT[p$source_theme_id])
                    else p$programme_label,
             stringsAsFactors = FALSE)
}
# "NP m02", "SO m02", "ROI m01": a module id is unique only within its compartment
f4w_short_id <- function(module_id, dataset) paste(unname(F4W_PREFIX[dataset]), sub("^WGCNA_", "", module_id))
f4w_fill <- function(name = NULL) {
  hv_diverging(limits = c(-F4W_SD_LIMIT, F4W_SD_LIMIT), name = name, oob = scales::squish,
               breaks = hv_diverging_breaks(F4W_SD_LIMIT), labels = hv_diverging_label_fun(F4W_SD_LIMIT))
}
# printed width (mm) of the widest line of each label, Arial
f4w_text_mm <- function(label, size_pt = 5, weight = "normal") {
  vapply(strsplit(as.character(label), "\n", fixed = TRUE), function(l)
    max(systemfonts::string_width(l, family = hf_fam(), weight = weight, size = size_pt, res = 720)) / 10 * 25.4 / 72,
    numeric(1))
}
# row label: the rule-based label as registered (wrapped once), or its short form
f4w_row_label <- function(m, labels) {
  if (match.arg(labels, F4W_LABELS) == "short") return(m$short_label)
  out <- vapply(m$display_label, function(s) paste(strwrap(s, F4W_WRAP), collapse = "\n"), character(1))
  if (any(lengths(strsplit(out, "\n", fixed = TRUE)) > 2L))
    stop("A module label needs more than two lines at F4W_WRAP.", call. = FALSE)
  unname(out)
}

# ------------------------------------------------------------------ a, module bridge

# x position of every (dataset, unit) in the chosen column layout
f4w_columns <- function(layout) {
  layout <- match.arg(layout, F4W_LAYOUTS)
  u <- sg_units()
  u$span_lo <- NA_real_; u$span_hi <- NA_real_
  if (layout == "blocks") {
    lay <- sg_atlas_layout(u$analysis_key, u$dataset, n_rows = 1)
    u$x <- lay$x_of(u$analysis_key, u$dataset)
    return(list(layout = layout, units = u))
  }
  # compact: neuropil laminae with a small gap between regions (as Figure 2f-k); soma tiles on the
  # cell-body layer (between SO and SR, or between MO and PO in DG); ROI tiles centred on a strip
  # that spans the region, because the ROI covers the region and not one layer
  np <- u$dataset == "neuron_neuropil"
  reg_i <- match(u$region, unique(u$region[np]))
  u$x[np] <- seq_len(sum(np)) + 0.3 * (reg_i[np] - 1)
  for (r in unique(u$region[np])) {
    xr <- u$x[np & u$region == r]; lay_r <- u$layer[np & u$region == r]
    body <- if (r == "DG") mean(xr[lay_r %in% c("mo", "po")]) else mean(xr[lay_r %in% c("so", "sr")])
    u$x[u$dataset == "neuron_soma" & u$region == r] <- body
    roi <- u$dataset == "microglia" & u$region == r
    u$x[roi] <- mean(xr); u$span_lo[roi] <- min(xr); u$span_hi[roi] <- max(xr)
  }
  list(layout = layout, units = u)
}

f4w_bridge_data <- function(x, layout, labels) {
  cols <- f4w_columns(layout)
  t <- hv_tile()
  m <- x$modules[x$modules$in_bridge %in% TRUE, , drop = FALSE]
  m <- m[order(match(m$bridge_group, names(F4W_GROUPS)), m$bridge_order), , drop = FALSE]
  m$row_label <- f4w_row_label(m, labels)
  m$n_lines <- lengths(strsplit(m$row_label, "\n", fixed = TRUE))
  # rows top to bottom: each group label sits just above its own first row; a two-line label
  # takes a little extra room above and below
  y <- 0; m$y <- NA_real_; heads <- data.frame(group = character(), y = numeric()); first <- TRUE
  for (g in names(F4W_GROUPS)) {
    ix <- which(m$bridge_group == g)
    if (!length(ix)) next
    y_h <- y - (if (first) 0.5 else 1.15); first <- FALSE
    heads <- rbind(heads, data.frame(group = g, y = y_h))
    y <- y_h + 0.15; ex_prev <- 0
    for (i in ix) {
      ex <- F4W_LINE_EXTRA * (m$n_lines[i] - 1)
      y <- y - 1 - ex - ex_prev; m$y[i] <- y; ex_prev <- ex
    }
  }
  heads$label <- unname(F4W_GROUPS[heads$group])
  u <- cols$units
  key <- function(d, unit) paste(d, unit)
  at <- function(d, unit) u$x[match(key(d, unit), key(u$dataset, u$analysis_key))]
  tiles <- merge(x$profiles, m[c("dataset", "module_id", "y", "spatial_class", "fragile", "shared_top_units")],
                 by = c("dataset", "module_id", "spatial_class"))
  tiles$x <- at(tiles$dataset, tiles$unit)
  if (anyNA(tiles$x)) stop("f4w_bridge_data: a profile unit has no column.", call. = FALSE)
  tiles$structured <- tiles$spatial_class != "no_structure"
  tiles$is_shared_top <- tiles$spatial_class == "shared_top" &
    mapply(function(s, k) k %in% strsplit(s, ";", fixed = TRUE)[[1]], tiles$shared_top_units, tiles$spatial_unit)
  strips <- NULL
  if (cols$layout == "compact") {
    rt <- unique(tiles[tiles$dataset == "microglia", c("dataset", "unit", "y")])
    ui <- match(key(rt$dataset, rt$unit), key(u$dataset, u$analysis_key))
    strips <- data.frame(xmin = u$span_lo[ui] - t / 2, xmax = u$span_hi[ui] + t / 2, y = rt$y)
  }
  lk <- merge(x$links, m[c("dataset", "module_id", "y", "fragile")], by = c("dataset", "module_id"))
  links <- do.call(rbind, lapply(split(lk, paste(lk$dataset, lk$module_id, lk$unit)), function(z)
    data.frame(dataset = z$dataset[1], module_id = z$module_id[1], unit = z$unit[1], y = z$y[1], fragile = z$fragile[1],
               n_terms = nrow(z), min_null_p = min(z$null_p_link), stringsAsFactors = FALSE)))
  links$restates <- links$min_null_p >= F4W_RESTATES_P
  links$x <- at(links$dataset, links$unit)
  ex <- x$exemplars
  ex <- ex[order(ex$exemplar, -ex$share_of_leading_edge), , drop = FALSE]
  ex <- ex[!duplicated(ex$exemplar), , drop = FALSE]
  ex <- merge(ex, m[c("dataset", "module_id", "y")], by = c("dataset", "module_id"))
  ex <- ex[ex$share_of_leading_edge >= 0.5, , drop = FALSE]   # exemplars carried by one module only
  ex$x <- at(ex$dataset, ex$unit)
  terr <- NULL
  if ("neuron_neuropil" %in% m$dataset)
    terr <- data.frame(x = at("neuron_neuropil", names(F4W_TERRITORY)), label = unname(F4W_TERRITORY))
  fam <- f4w_families(labels)
  x_fam0 <- max(u$x[u$dataset %in% unique(m$dataset)]) + 1.4
  fam$x <- x_fam0 + fam$order - 1
  comp <- merge(x$composition, m[c("dataset", "module_id", "y")], by = c("dataset", "module_id"))
  comp$x <- fam$x[match(comp$theme_id, fam$theme_id)]
  comp$colour <- fam$colour[match(comp$theme_id, fam$theme_id)]
  carried <- comp[comp$carried %in% TRUE, , drop = FALSE]
  carried$side <- t * sqrt(carried$share_of_family)
  carried$inner <- t * sqrt(carried$module_share_of_universe)
  list(m = m, heads = heads, tiles = tiles, strips = strips, links = links, exemplars = ex, territory = terr,
       fam = fam, comp = comp, carried = carried, grid_fam = expand.grid(x = fam$x, y = m$y),
       x_rep = max(fam$x) + 1.35, cols = cols)
}

# pitch_mm: printed size of one cell, used to place text of fixed point size (the caller iterates
# to the box's own pitch). Returns the plot, its extent in cells and the empty top-left corner
# (mm from the box's top-left) where the key is drawn.
f4w_bridge_plot <- function(x, layout = "blocks", labels = "short", pitch_mm = 3) {
  d <- f4w_bridge_data(x, layout, labels)
  fam_ <- hf_fam(); t <- hv_tile(); h <- t / 2; inset <- t - 0.18
  cells <- function(mm) mm / pitch_mm
  m <- d$m
  y_top <- max(d$heads$y) + 0.75
  u <- d$cols$units
  used <- u[u$dataset %in% unique(m$dataset), , drop = FALSE]
  np <- used[used$dataset == "neuron_neuropil", , drop = FALSE]
  upright <- d$cols$layout == "blocks"   # tiles too narrow for the unit labels: they stand upright
  hdr_unit <- if (upright)
    data.frame(x = used$x, label = ifelse(used$dataset == "neuron_neuropil", toupper(used$layer), used$region))
  else data.frame(x = np$x, label = toupper(np$layer))
  hdr_region <- do.call(rbind, lapply(split(np, np$region), function(r) data.frame(x = mean(r$x), label = r$region[1])))
  hdr_comp <- if (upright) do.call(rbind, lapply(split(used, used$dataset), function(r)
    data.frame(x = mean(r$x), label = sg_compartment_label(r$dataset[1])))) else NULL
  y_unit <- if (upright) y_top - 0.2 else y_top + 0.2
  y_region <- if (upright) y_unit + cells(f4w_text_mm("SLM")) + 0.55 else y_unit + 0.9
  y_comp <- y_region + 0.85
  # label column, from the printed widths: ids right-aligned at x_id, labels right-aligned at x_lab,
  # group headers left-aligned at x_left
  lab <- m
  lab$id <- f4w_short_id(lab$module_id, lab$dataset)
  lab$ink <- ifelse(lab$fragile, "grey55", "grey10")
  lab$ink2 <- ifelse(lab$fragile, "grey55", "grey30")
  x_id <- 0.25
  x_lab <- x_id - cells(max(f4w_text_mm(lab$id))) - 0.45
  x_left <- min(x_lab - cells(max(f4w_text_mm(lab$row_label))),
                0.45 - cells(max(f4w_text_mm(d$heads$label, 5.2, "bold"))) - 0.2)
  fam_len <- cells(max(f4w_text_mm(c(d$fam$name, F4W_STABILITY_HEADER))))
  y_max <- max(y_comp + 0.45, y_top + 0.4 + fam_len + 0.1)
  y_min <- min(m$y - 0.55 - F4W_LINE_EXTRA * (m$n_lines - 1))
  x_min <- x_left - 0.1; x_max <- d$x_rep + 0.6
  tri <- do.call(rbind, lapply(seq_len(nrow(d$links)), function(i) {
    cx <- d$links$x[i]; cy <- d$links$y[i]; s <- 0.34
    data.frame(id = i, x = c(cx + h, cx + h - s, cx + h), y = c(cy + h, cy + h, cy + h - s),
               ink = if (d$links$restates[i]) "grey62" else "black")
  }))
  dom <- d$tiles[d$tiles$is_dominant_unit %in% TRUE, , drop = FALSE]
  shr <- d$tiles[d$tiles$is_shared_top %in% TRUE, , drop = FALSE]
  rep_txt <- data.frame(x = d$x_rep, y = m$y, label = m$stability_label,
                        ink = ifelse(m$fragile, "grey55", "grey15"))
  border <- hv_tile_border(); bw <- hv_lw("tile_border_pt")
  p <- ggplot2::ggplot() +
    { if (!is.null(d$strips)) ggplot2::geom_tile(data = d$strips,
        ggplot2::aes(x = (xmin + xmax) / 2, y = y, width = xmax - xmin), height = t, fill = "grey95") } +
    ggplot2::geom_tile(data = d$tiles[d$tiles$structured, , drop = FALSE], ggplot2::aes(x, y, fill = con_sd),
                       width = t, height = t, colour = border, linewidth = bw) +
    ggplot2::geom_tile(data = d$tiles[!d$tiles$structured, , drop = FALSE], ggplot2::aes(x, y),
                       width = t, height = t, fill = F4W_CLASS_FILL[["no_structure"]], colour = border, linewidth = bw) +
    ggplot2::geom_tile(data = shr, ggplot2::aes(x, y), width = inset, height = inset, fill = NA,
                       colour = "grey50", linewidth = 0.25) +
    ggplot2::geom_tile(data = dom, ggplot2::aes(x, y), width = inset, height = inset, fill = NA,
                       colour = ifelse(dom$fragile, "grey55", "grey10"), linewidth = 0.45) +
    ggplot2::geom_polygon(data = tri, ggplot2::aes(x, y, group = id), fill = tri$ink, colour = NA) +
    # Figure 3 exemplars exactly as in Figure 3b: black frame, numeral in the top-left corner
    ggplot2::geom_tile(data = d$exemplars, ggplot2::aes(x, y), width = t, height = t, fill = NA,
                       colour = "black", linewidth = 0.65) +
    ggplot2::geom_label(data = d$exemplars, ggplot2::aes(x - 0.30, y + 0.22, label = exemplar),
                        family = fam_, fontface = "bold", size = hf_sz(4.6), colour = "black",
                        fill = scales::alpha("white", 0.9), linewidth = 0,
                        label.padding = ggplot2::unit(0.08, "mm")) +
    # family block: share of the family's proteins (square area), the module's own share of all proteins
    # (inner white outline: the square's margin beyond it is the enrichment)
    ggplot2::geom_tile(data = d$grid_fam, ggplot2::aes(x, y), width = t, height = t, fill = "grey96") +
    ggplot2::geom_tile(data = d$carried, ggplot2::aes(x, y, width = side, height = side), fill = d$carried$colour,
                       colour = NA) +
    ggplot2::geom_tile(data = d$carried[d$carried$inner < d$carried$side, , drop = FALSE],
                       ggplot2::aes(x, y, width = inner, height = inner), fill = NA, colour = "white", linewidth = 0.25) +
    ggplot2::geom_text(data = rep_txt, ggplot2::aes(x, y, label = label), colour = rep_txt$ink,
                       family = fam_, size = hf_sz(5)) +
    # row labels: group, then label and compartment-prefixed id
    ggplot2::geom_text(data = d$heads, ggplot2::aes(x_left, y, label = label), hjust = 0, vjust = 0.5,
                       family = fam_, fontface = "bold", size = hf_sz(5.2), colour = "grey10") +
    ggplot2::geom_text(data = lab, ggplot2::aes(x_id, y, label = id), hjust = 1, family = fam_,
                       size = hf_sz(5), colour = lab$ink) +
    ggplot2::geom_text(data = lab, ggplot2::aes(x_lab, y, label = row_label), hjust = 1, family = fam_,
                       size = hf_sz(5), colour = lab$ink2, lineheight = 0.92) +
    # headers
    ggplot2::geom_text(data = hdr_unit, ggplot2::aes(x, y_unit, label = label), family = fam_,
                       size = hf_sz(5), colour = "grey25", angle = if (upright) 90 else 0,
                       hjust = if (upright) 0 else 0.5) +
    ggplot2::geom_text(data = hdr_region, ggplot2::aes(x, y_region, label = label), family = fam_,
                       size = hf_sz(5), colour = "grey25") +
    { if (!is.null(hdr_comp)) ggplot2::geom_text(data = hdr_comp, ggplot2::aes(x, y_comp, label = label),
        family = fam_, fontface = "bold", size = hf_sz(5.4), colour = "grey12") } +
    # Figure 2j input territories over their laminae: PP perforant path, MF mossy fibre
    { if (!is.null(d$territory)) ggplot2::geom_text(data = d$territory, ggplot2::aes(x, d$heads$y[1] + 0.05, label = label),
        family = fam_, size = hf_sz(5), colour = "grey35") } +
    ggplot2::geom_tile(data = d$fam, ggplot2::aes(x, y_top - 0.05), width = 0.5, height = 0.5, fill = d$fam$colour) +
    ggplot2::geom_text(data = d$fam, ggplot2::aes(x, y_top + 0.4, label = name), angle = 90, hjust = 0,
                       family = fam_, size = hf_sz(5), colour = "grey15") +
    ggplot2::annotate("text", x = d$x_rep, y = y_top + 0.4, label = F4W_STABILITY_HEADER, angle = 90, hjust = 0,
                      family = fam_, size = hf_sz(5), colour = "grey15") +
    f4w_fill() +
    ggplot2::scale_x_continuous(expand = c(0, 0)) + ggplot2::scale_y_continuous(expand = c(0, 0)) +
    ggplot2::coord_fixed(ratio = 1, xlim = c(x_min, x_max), ylim = c(y_min, y_max), clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) + hf_theme_tile() +
    ggplot2::theme(axis.text = ggplot2::element_blank(), legend.position = "none",
                   plot.margin = ggplot2::margin(0, 0, 0, 0, "mm"))
  sd <- d$tiles[c("dataset", "module_id", "spatial_unit", "con_mean", "con_se", "sd_unit", "con_sd", "spatial_class",
                  "is_dominant_unit", "is_shared_top")]
  # the key's room: the corner above the first group header and left of the first column's unit label,
  # and the band above the compartment headers up to the family block
  slot <- c(w = (0.45 - x_min) * pitch_mm, h = (y_max - (d$heads$y[1] + 0.45)) * pitch_mm,
            band_w = (min(d$fam$x) - 0.8 - x_min) * pitch_mm, band_h = (y_max - (y_comp + 0.5)) * pitch_mm)
  list(plot = p, source_data = list(profiles = sd, rows = m, links = d$links, exemplars = d$exemplars,
                                    families = d$comp),
       extent = c(x = x_max - x_min, y = y_max - y_min), key_slot = slot)
}

# ------------------------------------------------------------------ b, territory against region

# Neuropil modules: the control profile averaged over the laminae of each Figure 2j input territory and of
# each region, the exact-enumeration q of each grouping (bundle), and the share of exemplar 1's leading edge
# each module holds. (The nine-animal network's epidermal contaminant module, left out here then, has no
# counterpart in the eight-animal neuropil.)
f4w_territory_data <- function(x) {
  m <- x$modules[x$modules$dataset == "neuron_neuropil", , drop = FALSE]
  tp <- merge(x$territory, m[c("dataset", "module_id", "fragile")], by = c("dataset", "module_id"))
  pr <- x$profiles[x$profiles$dataset == "neuron_neuropil" & x$profiles$module_id %in% tp$module_id, , drop = FALSE]
  pr$territory <- ifelse(pr$unit %in% names(F4W_TERRITORY), F4W_TERRITORY[pr$unit], "Other")
  pr$region <- sub("_.*$", "", pr$unit)
  by_t <- stats::aggregate(con_sd ~ module_id + territory, pr, mean)
  by_r <- stats::aggregate(con_sd ~ module_id + region, pr, mean)
  names(by_t)[2] <- names(by_r)[2] <- "column"
  by_t$block <- "territory"; by_r$block <- "region"
  tiles <- rbind(by_t, by_r)
  # display order: the territory contrast of larger size decides the group (PP high, MF high, PP low,
  # MF low), then its size
  big_pp <- abs(tp$pp_minus_other) >= abs(tp$mf_minus_other)
  v <- ifelse(big_pp, tp$pp_minus_other, tp$mf_minus_other)
  tp$pattern <- ifelse(big_pp, ifelse(v > 0, "PP high", "PP low"), ifelse(v > 0, "MF high", "MF low"))
  tp <- tp[order(match(tp$pattern, c("PP high", "MF high", "PP low", "MF low")), -abs(v)), , drop = FALSE]
  e1 <- x$exemplars[x$exemplars$exemplar == 1L & x$exemplars$dataset == "neuron_neuropil", , drop = FALSE]
  tp$exemplar1_share <- e1$share_of_leading_edge[match(tp$module_id, e1$module_id)]
  list(rows = tp, tiles = tiles)
}

f4w_territory_tiles <- function(x, pitch_mm = 4) {
  d <- f4w_territory_data(x)
  fam_ <- hf_fam(); t <- hv_tile()
  cells <- function(mm) mm / pitch_mm
  r <- d$rows
  grp <- match(r$pattern, unique(r$pattern))
  r$y <- -seq_len(nrow(r)) - 0.3 * (grp - 1)
  r$id <- f4w_short_id(r$module_id, r$dataset)
  cx <- c(PP = 1, MF = 2, Other = 3, CA1 = 5.55, CA2 = 6.55, CA3 = 7.55, DG = 8.55)
  x_qt <- 4.2; x_qr <- 9.75; x_e1 <- 10.95
  tl <- d$tiles
  tl$x <- cx[tl$column]; tl$y <- r$y[match(tl$module_id, r$module_id)]
  fmt_q <- function(q) ifelse(q < 0.01, sprintf("%.3f", q), sprintf("%.2f", q))
  qtx <- rbind(data.frame(x = x_qt, y = r$y, label = fmt_q(r$q_territory), q = r$q_territory),
               data.frame(x = x_qr, y = r$y, label = fmt_q(r$q_region), q = r$q_region))
  e1 <- r[!is.na(r$exemplar1_share) & r$exemplar1_share >= F4W_EXEMPLAR1_MIN, , drop = FALSE]
  syn <- f4w_families()$colour[f4w_families()$theme_id == "synaptic_signaling_vesicle"]
  hdr <- data.frame(x = c(cx, x_qt, x_qr), label = c(names(cx), "q", "q"))
  y_col <- 0.62; y_block <- 1.75; y_rule <- 1.25
  blocks <- data.frame(x0 = c(cx[["PP"]], cx[["CA1"]]) - 0.45, x1 = c(x_qt, x_qr) + 0.45,
                       label = c("Input territory", "Region"))
  x_id <- 0.3
  x_min <- x_id - cells(max(f4w_text_mm(r$id))) - 0.15; x_max <- x_e1 + 0.65
  y_min <- min(r$y) - 0.55; y_max <- y_block + 0.45
  p <- ggplot2::ggplot() +
    ggplot2::geom_tile(data = tl, ggplot2::aes(x, y, fill = con_sd), width = t, height = t,
                       colour = hv_tile_border(), linewidth = hv_lw("tile_border_pt")) +
    ggplot2::geom_text(data = qtx, ggplot2::aes(x, y, label = label), family = fam_, size = hf_sz(5),
                       colour = ifelse(qtx$q <= 0.05, "grey5", "grey55")) +
    ggplot2::geom_text(data = e1, ggplot2::aes(x_e1, y, label = paste0(round(100 * exemplar1_share), "%")),
                       family = fam_, size = hf_sz(5), colour = "grey15") +
    ggplot2::geom_text(data = r, ggplot2::aes(x_id, y, label = id), hjust = 1, family = fam_, size = hf_sz(5),
                       colour = ifelse(r$fragile, "grey55", "grey10")) +
    ggplot2::geom_text(data = hdr, ggplot2::aes(x, y_col, label = label), family = fam_, size = hf_sz(5),
                       colour = "grey25", fontface = ifelse(hdr$label == "q", "italic", "plain")) +
    ggplot2::geom_segment(data = blocks, ggplot2::aes(x = x0, xend = x1, y = y_rule, yend = y_rule),
                          colour = "grey20", linewidth = hv_lw("axis_pt")) +
    ggplot2::geom_text(data = blocks, ggplot2::aes((x0 + x1) / 2, y_block, label = label), family = fam_,
                       size = hf_sz(5.4), colour = "grey12") +
    # exemplar 1 of Figure 3 (numeral in its family colour, as in Figure 3e)
    ggplot2::annotate("point", x = x_e1, y = y_col, shape = 1, size = 3.1, stroke = 0.45, colour = syn) +
    ggplot2::annotate("text", x = x_e1, y = y_col, label = "1", family = fam_, size = hf_sz(5), colour = syn) +
    f4w_fill() +
    ggplot2::scale_x_continuous(expand = c(0, 0)) + ggplot2::scale_y_continuous(expand = c(0, 0)) +
    ggplot2::coord_fixed(ratio = 1, xlim = c(x_min, x_max), ylim = c(y_min, y_max), clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) + hf_theme_tile() +
    ggplot2::theme(axis.text = ggplot2::element_blank(), legend.position = "none",
                   plot.margin = ggplot2::margin(0, 0, 0, 0, "mm"))
  sd <- merge(tl[c("module_id", "block", "column", "con_sd")],
              r[c("dataset", "module_id", "pattern", "q_territory", "q_region", "exemplar1_share", "fragile")],
              by = "module_id")
  list(plot = p, source_data = sd, extent = c(x = x_max - x_min, y = y_max - y_min))
}

# ------------------------------------------------------------------ b, territory plane

f4w_point_size <- function(n, n_max, range = c(0.9, 3.6)) range[1] + sqrt(n / n_max) * diff(range)

f4w_territory_plot <- function(x) {
  m <- x$modules[x$modules$dataset == "neuron_neuropil", , drop = FALSE]
  t <- merge(x$territory, m[c("dataset", "module_id", "n_proteins", "top_family", "fragile", "display_label")],
             by = c("dataset", "module_id"))
  fam <- f4w_families()
  t$colour <- ifelse(is.na(t$top_family) | !nzchar(t$top_family), "grey60", fam$colour[match(t$top_family, fam$theme_id)])
  t$id <- f4w_short_id(t$module_id, t$dataset)
  t$size <- f4w_point_size(t$n_proteins, max(t$n_proteins))
  t$ink <- ifelse(t$q_territory <= 0.05, "grey10", "grey55")
  e1 <- x$exemplars[x$exemplars$exemplar == 1L & x$exemplars$dataset == "neuron_neuropil" &
                      x$exemplars$share_of_leading_edge >= F4W_EXEMPLAR1_MIN, , drop = FALSE]
  ring <- t[t$module_id %in% e1$module_id, , drop = FALSE]
  syn <- fam$colour[fam$theme_id == "synaptic_signaling_vesicle"]
  lim <- ceiling(max(abs(c(t$pp_ci_low, t$pp_ci_high, t$mf_ci_low, t$mf_ci_high))) / 0.5) * 0.5
  fam_ <- hf_fam()
  p <- ggplot2::ggplot(t, ggplot2::aes(pp_minus_other, mf_minus_other)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.25) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey75", linewidth = 0.25) +
    ggplot2::geom_segment(ggplot2::aes(x = pp_ci_low, xend = pp_ci_high, yend = mf_minus_other, alpha = fragile),
                          colour = "grey70", linewidth = 0.2) +
    ggplot2::geom_segment(ggplot2::aes(y = mf_ci_low, yend = mf_ci_high, xend = pp_minus_other, alpha = fragile),
                          colour = "grey70", linewidth = 0.2) +
    ggplot2::geom_point(data = ring, ggplot2::aes(size = size + 1.3), colour = syn, shape = 1, stroke = 0.5) +
    ggplot2::geom_point(ggplot2::aes(size = size, alpha = fragile), colour = t$colour, shape = 16, stroke = 0) +
    ggrepel::geom_text_repel(ggplot2::aes(label = id), family = fam_, size = hf_sz(5), colour = t$ink,
                             point.size = t$size + 0.6, box.padding = 0.45, point.padding = 0.2, force = 4, max.time = 2,
                             min.segment.length = 0, segment.colour = "grey60", segment.size = 0.15,
                             seed = 4, max.overlaps = Inf) +
    ggplot2::scale_size_identity() +
    ggplot2::scale_alpha_manual(values = c(`FALSE` = 0.95, `TRUE` = 0.35), guide = "none") +
    ggplot2::scale_x_continuous(labels = hv_minus_labels, breaks = seq(-2, 2, 1)) +
    ggplot2::scale_y_continuous(labels = hv_minus_labels, breaks = seq(-2, 2, 1)) +
    ggplot2::coord_equal(xlim = c(-lim, lim), ylim = c(-lim, lim), expand = FALSE) +
    ggplot2::labs(x = "Perforant path − remaining laminae (SD)", y = "Mossy fibre − remaining laminae (SD)") +
    hf_theme(grid = "none") +
    ggplot2::theme(axis.text = ggplot2::element_text(size = HF_MIN_PT),
                   axis.title = ggplot2::element_text(size = hf_pt(5.2)),
                   legend.position = "none", plot.margin = ggplot2::margin(0.5, 1, 0.5, 0.5, "mm"))
  list(plot = p, source_data = t, n_max = max(t$n_proteins))
}

# ------------------------------------------------------------------ b, module wheel

# All 35 modules on the theme-composition wheel (wtc_layout): Figure 3 family rings (outside to inside in
# the order of a's family columns), the control spatial class as the inner ring, supermodule arcs and the
# compartments. Ids of modules shown in a are black. Drawn in millimetres: the box is 2 * F4W_WHEEL_R wide.
F4W_WHEEL_R <- 26
# the rings end near 16.5 mm, so a module id (about 3.4 mm at 5 pt) ending at 20.5 mm stays clear of them
F4W_WR <- list(class = c(6.45, 7.6), theme0 = 8.0, theme_w = 1.1, theme_gap = 0.14,
               label = 20.5, sm = c(20.8, 21.6), comp_line = 22.6, comp_label = 24.3)

f4w_wheel_plot <- function(x, wheel) {
  fam_ <- hf_fam()
  fams <- f4w_families()
  w <- wtc_layout(wheel)
  key <- paste(w$dataset, w$module_id)
  mods <- x$modules
  i <- match(key, paste(mods$dataset, mods$module_id))
  if (anyNA(i) || nrow(w) != nrow(mods)) stop("The wheel and the bundle list different modules.", call. = FALSE)
  w$spatial_class <- mods$spatial_class[i]
  w$in_bridge <- mods$in_bridge[i] %in% TRUE
  ring <- lapply(seq_len(nrow(fams)), function(k) {
    carried <- vapply(w$carried_themes, function(s) fams$theme_id[[k]] %in% wtc_split(s), logical(1))
    r0 <- F4W_WR$theme0 + (nrow(fams) - k) * (F4W_WR$theme_w + F4W_WR$theme_gap)
    data.frame(w[c("dataset", "module_id", "t0", "t1")], ring = fams$theme_id[[k]], value = carried,
               fill = ifelse(carried, fams$colour[[k]], WTC_EMPTY), r0 = r0, r1 = r0 + F4W_WR$theme_w,
               stringsAsFactors = FALSE)
  })
  cells <- rbind(do.call(rbind, ring),
                 data.frame(w[c("dataset", "module_id", "t0", "t1")], ring = "control_spatial_class",
                            value = w$spatial_class, fill = unname(F4W_CLASS_FILL[w$spatial_class]),
                            r0 = F4W_WR$class[[1]], r1 = F4W_WR$class[[2]], stringsAsFactors = FALSE))
  poly <- do.call(rbind, lapply(seq_len(nrow(cells)), function(j) {
    s <- wtc_sector(cells$t0[[j]], cells$t1[[j]], cells$r0[[j]], cells$r1[[j]], paste("cell", j))
    s$fill <- cells$fill[[j]]
    s
  }))
  dcol <- hv_dataset_colours()
  sm <- do.call(rbind, lapply(split(w, paste(w$dataset, w$supermodule_id)), function(g)
    data.frame(dataset = g$dataset[[1]], t0 = min(g$t0), t1 = max(g$t1),
               multi = isTRUE(g$is_multi_module_supermodule[[1]]), stringsAsFactors = FALSE)))
  sm$fill <- ifelse(sm$multi, dcol[sm$dataset], vapply(dcol[sm$dataset], wtc_lighten, character(1)))
  sm_poly <- wtc_sectors(sm, F4W_WR$sm[[1]], F4W_WR$sm[[2]], "sm")
  comp <- do.call(rbind, lapply(split(w, w$dataset), function(g)
    data.frame(dataset = g$dataset[[1]], t0 = min(g$t0), t1 = max(g$t1), stringsAsFactors = FALSE)))
  comp$tm <- (comp$t0 + comp$t1) / 2
  comp_line <- do.call(rbind, lapply(seq_len(nrow(comp)), function(j) {
    th <- seq(comp$t0[[j]], comp$t1[[j]], length.out = 120)
    data.frame(dataset = comp$dataset[[j]], wtc_xy(th, F4W_WR$comp_line))
  }))
  comp_lab <- cbind(comp, wtc_xy(comp$tm, F4W_WR$comp_label))
  comp_lab$label <- wtc_compartment_label(comp_lab$dataset)
  mod_lab <- cbind(w, wtc_xy(w$tm, F4W_WR$label))
  R <- F4W_WHEEL_R
  p <- ggplot2::ggplot() +
    ggplot2::geom_polygon(data = poly, ggplot2::aes(x, y, group = key, fill = fill),
                          colour = "white", linewidth = hv_lw("tile_border_pt")) +
    ggplot2::geom_polygon(data = sm_poly, ggplot2::aes(x, y, group = key, fill = fill),
                          colour = "white", linewidth = hv_lw("tile_border_pt")) +
    ggplot2::geom_path(data = comp_line, ggplot2::aes(x, y, group = dataset),
                       colour = "grey20", linewidth = hv_lw("axis_pt")) +
    ggplot2::geom_text(data = mod_lab, ggplot2::aes(x, y, label = module_label, angle = wtc_radial_angle(tm),
                                                    hjust = wtc_radial_hjust(tm, "outer")),
                       family = fam_, size = hf_sz(5), colour = ifelse(mod_lab$in_bridge, "grey5", "grey60")) +
    ggplot2::geom_text(data = comp_lab, ggplot2::aes(x, y, label = label, angle = wtc_tangent_angle(tm)),
                       family = fam_, fontface = "bold", size = hf_sz(5.4), colour = "grey12") +
    ggplot2::scale_fill_identity() +
    ggplot2::coord_fixed(xlim = c(-R, R), ylim = c(-R, R), expand = FALSE, clip = "off") +
    ggplot2::theme_void(base_family = fam_) +
    ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 0))
  list(plot = p, source_data = cells)
}

# ------------------------------------------------------------------ keys (millimetres)

f4w_key_text <- function(x, y, label, hjust = 0, colour = "grey15", ...)
  ggplot2::annotate("text", x = x, y = y, label = label, hjust = hjust, family = hf_fam(), size = hf_sz(5),
                    colour = colour, ...)
f4w_key_frame <- function(p, w_mm, h_mm)
  p + ggplot2::coord_fixed(ratio = 1, xlim = c(-0.5, w_mm - 0.5), ylim = c(-h_mm, 0), expand = FALSE, clip = "off") +
    ggplot2::theme_void(base_family = hf_fam()) +
    ggplot2::theme(legend.position = "none", plot.margin = ggplot2::margin(0, 0, 0, 0))

# Key of panel a (and of b's territory tiles, which share its colour scale), drawn into a's empty top-left:
# colour bar and family squares in the corner above the row labels; the tile marks beside them when the
# corner is wide enough, otherwise in two rows in the band above the compartment headers (corner_w, band_h:
# that corner's width and band's height, mm from the key's own origin). Tiles are a's tiles (pitch_mm).
f4w_key_a <- function(pitch_mm, w_mm, h_mm, corner_w = w_mm, band_h = h_mm) {
  t <- hv_tile() * pitch_mm; h <- t / 2; ins <- (hv_tile() - 0.18) * pitch_mm; s <- 0.34 * pitch_mm
  txt <- f4w_key_text
  tile <- function(x, y, ...) ggplot2::annotate("tile", x = x, y = y, width = t, height = t, ...)
  frame <- function(x, y, ...) ggplot2::annotate("tile", x = x, y = y, width = ins, height = ins, fill = NA, ...)
  triangle <- function(x, y, fill) ggplot2::annotate("polygon", x = x + c(h, h - s, h), y = y + c(h, h, h - s), fill = fill)
  bw <- 15
  bar <- data.frame(x = seq(0, bw, length.out = 41), y = -3.3, z = seq(-F4W_SD_LIMIT, F4W_SD_LIMIT, length.out = 41))
  lim_lab <- hv_diverging_label_fun(F4W_SD_LIMIT)(c(-F4W_SD_LIMIT, 0, F4W_SD_LIMIT))
  sq <- c(0.2, 0.5, 0.8); sx <- h + 0:2 * (t + 2.2)
  items <- c("dominant unit", "shared top", "no unit structure", "Figure 2 home term", "restates its term",
             "Figure 3 exemplar")
  item_w <- t + 0.9 + max(f4w_text_mm(items))
  if (corner_w >= bw + 3.2 + item_w && h_mm >= 19) {
    # one tile mark per line beside the colour bar, spaced to fill the corner's height
    step <- min(3.3, (h_mm - 2.4) / (length(items) - 1))
    cx <- rep(bw + 3.2, length(items))
    ry <- -1.2 - h - (seq_along(items) - 1) * step
  } else {
    # columns of two or three marks in the band, from the corner's right edge
    items <- items[c(1, 2, 3, 6, 4, 5)]
    nr <- if (band_h >= 3 * t + 1.65) 3L else 2L
    nc <- length(items) / nr
    col_w <- t + 0.9 + vapply(split(f4w_text_mm(items), rep(seq_len(nc), each = nr)), max, numeric(1))
    if (band_h < nr * t + (nr - 1) * 0.7 + 0.25 || corner_w + 0.5 + sum(col_w) + (nc - 1) * 1.8 > w_mm)
      stop("f4w_key_a: no room for the tile marks.", call. = FALSE)
    cx <- rep(corner_w + 0.5 + c(0, cumsum(col_w[-nc] + 1.8)), each = nr)
    ry <- rep(-0.25 - h - (seq_len(nr) - 1) * (t + 0.7), nc)
  }
  mark <- function(k) which(items == k)
  p <- ggplot2::ggplot() +
    txt(0, -1.0, "Control profile (SD)") +
    ggplot2::geom_tile(data = bar, ggplot2::aes(x, y, fill = z), width = bw / 40 + 0.02, height = 1.8) +
    f4w_fill() +
    txt(c(0, bw / 2, bw), -5.6, lim_lab, hjust = 0.5) +
    txt(0, -8.4, "Share of family") +
    ggplot2::annotate("tile", x = sx, y = -10.9, width = t, height = t, fill = "grey96") +
    ggplot2::annotate("tile", x = sx, y = -10.9, width = t * sqrt(sq), height = t * sqrt(sq), fill = "grey35") +
    ggplot2::annotate("tile", x = sx[3], y = -10.9, width = t * sqrt(0.2), height = t * sqrt(0.2), fill = NA,
                      colour = "white", linewidth = 0.25) +
    txt(sx, -13.4, paste0(sq * 100, "%"), hjust = 0.5) +
    tile(cx[1] + h, ry[1], fill = "#F7E3A6", colour = hv_tile_border(), linewidth = 0.15) +
    frame(cx[1] + h, ry[1], colour = "grey10", linewidth = 0.45) +
    tile(cx[2] + h, ry[2], fill = "#F7E3A6", colour = hv_tile_border(), linewidth = 0.15) +
    frame(cx[2] + h, ry[2], colour = "grey50", linewidth = 0.25) +
    tile(cx[mark("no unit structure")] + h, ry[mark("no unit structure")], fill = F4W_CLASS_FILL[["no_structure"]],
         colour = hv_tile_border(), linewidth = 0.15) +
    tile(cx[mark("Figure 2 home term")] + h, ry[mark("Figure 2 home term")], fill = "white", colour = hv_tile_border(),
         linewidth = 0.15) +
    triangle(cx[mark("Figure 2 home term")] + h, ry[mark("Figure 2 home term")], "black") +
    tile(cx[mark("restates its term")] + h, ry[mark("restates its term")], fill = "white", colour = hv_tile_border(),
         linewidth = 0.15) +
    triangle(cx[mark("restates its term")] + h, ry[mark("restates its term")], "grey62") +
    tile(cx[mark("Figure 3 exemplar")] + h, ry[mark("Figure 3 exemplar")], fill = "#D9DDF5", colour = "black",
         linewidth = 0.65) +
    ggplot2::annotate("label", x = cx[mark("Figure 3 exemplar")] + h - 0.30 * pitch_mm,
                      y = ry[mark("Figure 3 exemplar")] + 0.22 * pitch_mm, label = "2", family = hf_fam(),
                      fontface = "bold", size = hf_sz(4.6), fill = scales::alpha("white", 0.9), linewidth = 0,
                      label.padding = ggplot2::unit(0.08, "mm")) +
    txt(cx + t + 0.9, ry, items)
  f4w_key_frame(p, w_mm, h_mm)
}

# Key of the territory plane
f4w_key_b <- function(n_max, w_mm, h_mm) {
  fam <- f4w_families(); syn <- fam$colour[fam$theme_id == "synaptic_signaling_vesicle"]
  txt <- f4w_key_text
  n <- c(100, 500, 1500); xs <- c(1.5, 5.0, 9.5)
  p <- ggplot2::ggplot() +
    txt(0, -1.2, "Proteins") +
    ggplot2::annotate("point", x = xs, y = -4.0, shape = 16, stroke = 0, colour = "grey45",
                      size = f4w_point_size(n, n_max)) +
    txt(xs, -6.6, c("100", "500", "1,500"), hjust = 0.5) +
    ggplot2::annotate("point", x = 17, y = -2.6, shape = 1, stroke = 0.5, colour = syn,
                      size = f4w_point_size(500, n_max) + 1.3) +
    ggplot2::annotate("point", x = 17, y = -2.6, shape = 16, stroke = 0, colour = "grey60", size = f4w_point_size(500, n_max)) +
    txt(19.5, -2.6, "exemplar 1 leading edge") +
    ggplot2::annotate("point", x = 17, y = -6.4, shape = 16, stroke = 0, colour = "grey45", alpha = 0.35,
                      size = f4w_point_size(500, n_max)) +
    txt(19.5, -6.4, "poor left–right reproducibility")
  f4w_key_frame(p, w_mm, h_mm)
}

# Key of the wheel: ring order (as a's family columns), the inner ring and the module ids
f4w_key_wheel <- function(w_mm, h_mm) {
  fams <- f4w_families()
  txt <- f4w_key_text
  cw <- 2.6
  fx <- 0.2 + cw / 2 + (seq_len(nrow(fams)) - 1) * (cw + 0.5)
  cls <- c(dominant = "dominant unit", shared_top = "shared top", no_structure = "no structure")
  kx <- c(0, 15.5, 29)
  p <- ggplot2::ggplot() +
    txt(0, -1.0, "Family rings, outside → inside (as in a)") +
    ggplot2::annotate("tile", x = fx, y = -3.4, width = cw, height = 1.8, fill = fams$colour) +
    ggplot2::annotate("tile", x = max(fx) + cw + 0.9, y = -3.4, width = cw, height = 1.8, fill = WTC_EMPTY,
                      colour = "grey80", linewidth = 0.15) +
    txt(max(fx) + 1.5 * cw + 1.6, -3.4, "not carried") +
    txt(0, -6.3, "Inner ring: control spatial class") +
    ggplot2::annotate("tile", x = kx + cw / 2, y = -8.7, width = cw, height = 1.8, fill = unname(F4W_CLASS_FILL[names(cls)])) +
    txt(kx + cw + 0.8, -8.7, unname(cls)) +
    txt(0, -11.6, "m01", colour = "grey5") + txt(4.4, -11.6, "module in a") +
    txt(19, -11.6, "m03", colour = "grey60") + txt(23.4, -11.6, "other module")
  f4w_key_frame(p, w_mm, h_mm)
}

# ------------------------------------------------------------------ c, placeholder

f4w_stain_space <- function(label = "Stain predictions in control animals (protein list pending)") {
  ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1, fill = NA, colour = "grey70",
                      linewidth = 0.25, linetype = "22") +
    ggplot2::annotate("text", x = 0.5, y = 0.5, label = label, family = hf_fam(), size = hf_sz(5.2), colour = "grey45") +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + ggplot2::theme_void()
}

# ------------------------------------------------------------------ page

# Each panel is drawn into its exact box (mm from the page's top-left); nothing is rescaled.
f4w_draw_page <- function(boxes, w_mm, h_mm) {
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = "white", col = NA))
  for (b in boxes) {
    vp <- grid::viewport(x = grid::unit(b$x, "mm"), y = grid::unit(h_mm - b$y - b$h, "mm"),
                         width = grid::unit(b$w, "mm"), height = grid::unit(b$h, "mm"), just = c(0, 0))
    grid::pushViewport(vp)
    grid::grid.draw(ggplot2::ggplotGrob(b$plot))
    grid::popViewport()
    if (!is.null(b$tag))
      grid::grid.text(b$tag, x = grid::unit(b$x, "mm"), y = grid::unit(h_mm - b$y - 0.2, "mm"),
                      just = c(0, 1), gp = grid::gpar(fontsize = hv_pt("panel_label_pt"), fontface = "bold",
                                                      fontfamily = hf_fam()))
  }
}
