# Panels of the plasma Olink part of Extended Data 3 (f-h), drawn from the pinned Olink bundle (R/olink_bundle.R).
#   f  stressed against control animals (SIS - CON, main model), every analysed assay, females and males
#   g  the assays of the RES vs SUS follow-up that pass its correction: every animal, batch-adjusted means of the main model
#   h  RES - SUS within the stressed animals (follow-up, exploratory), every analysed assay, females and males
# Everything drawn is read from the bundle; no statistic is computed here. Style as the conventional-tests panels
# (R/panels/conventional_tests_panels.R): ct_theme, group colours, filled circles without outlines, females left of males.
# Volcano points: supported evidence (adjusted P < 0.05) dark and named, the rest grey (palette `evidence`).
# Brackets: solid where the main-model adjusted P is below 0.05 (as in a), dashed for the exploratory follow-up.

OLK_FOLLOWUP_CMP <- "RES - SUS"

olk_read <- function(pin = olk_pin()) {
  tb <- function(n) olk_table(n, pin)
  O <- list(assays = tb("A_assays"), values = tb("B_values"), means = tb("C_group_means"), contrasts = tb("D_contrasts"),
            fu = tb("E_followup"), fu_iss = tb("E_followup_iss"), fu_batches = tb("E_followup_batches"), fu_checks = tb("E_followup_checks"),
            sex_diff = tb("F_sex_difference"), sizes = tb("G_group_sizes"), provenance = tb("H_provenance"), pin = pin)
  for (k in c("analysed")) O$assays[[k]] <- as.logical(O$assays[[k]])
  O$values$in_main_analysis <- as.logical(O$values$in_main_analysis); O$values$flagged <- as.logical(O$values$flagged)
  O$fu$significant <- as.logical(O$fu$significant)
  O
}

#' The assays of panel g: those whose follow-up adjusted P is below 0.05, in the sex where it is (from the bundle, not named here).
olk_candidates <- function(O) { k <- O$fu[!is.na(O$fu$p_adjusted) & O$fu$p_adjusted < .05, ]; k[order(k$sex, k$p_adjusted, k$assay), c("sex", "assay")] }

#' Points of a volcano: one per analysed assay and sex; `which` = "main" (SIS - CON of the main model) or "followup".
olk_volcano_data <- function(O, which = c("main", "followup")) {
  which <- match.arg(which)
  v <- if (which == "main") { z <- O$contrasts[O$contrasts$comparison == "SIS - CON", ]
    data.frame(sex = z$sex, assay = z$assay, comparison = z$comparison, estimate = z$estimate, p = z$p, adj_p = z$adj_p) } else {
    z <- O$fu; data.frame(sex = z$sex, assay = z$assay, comparison = OLK_FOLLOWUP_CMP, estimate = z$estimate, p = z$p, adj_p = z$p_adjusted) }
  v$neglog10_p <- -log10(v$p); v$significant <- !is.na(v$adj_p) & v$adj_p < .05
  v[order(v$sex, v$assay), ]
}

olk_volcano <- function(O, P, which, xlab, title = NULL) {
  T <- P$typography; v <- olk_volcano_data(O, which); v$Sex <- factor(CT_SEXLAB[v$sex], CT_SEXLAB)
  ev <- P$evidence; lim <- max(abs(v$estimate)) * 1.08; top <- max(v$neglog10_p) * 1.12
  lab <- v[v$significant, ]
  p <- ggplot2::ggplot(v, ggplot2::aes(estimate, neglog10_p)) +
    ggplot2::geom_vline(xintercept = 0, linewidth = P$line$axis_pt * .5, colour = ev$descriptive) +
    ggplot2::geom_point(data = v[!v$significant, ], shape = 16, size = 1.1, colour = ev$descriptive) +
    ggplot2::geom_point(data = lab, shape = 16, size = 1.4, colour = ev$supported) +
    ggrepel::geom_text_repel(data = lab, ggplot2::aes(label = assay), size = ct_tx(T$annotation_pt), family = T$family, colour = "black",
                             segment.size = .15, segment.colour = CT_GREY, min.segment.length = .3, box.padding = .15, point.padding = .05,
                             max.overlaps = Inf, seed = CT_SEED) +
    ggplot2::facet_wrap(~Sex, nrow = 1) +
    ggplot2::scale_x_continuous(limits = c(-lim, lim), labels = ct_num, breaks = scales::breaks_pretty(3)) +
    ggplot2::scale_y_continuous(limits = c(0, top), expand = ggplot2::expansion(mult = c(0, .02)), labels = ct_num) +
    ggplot2::labs(x = xlab, y = paste0(CT_MINUS, "log10 P"), title = title) + ct_theme(P) +
    ggplot2::theme(aspect.ratio = 1, strip.text = ggplot2::element_text(size = T$axis_title_pt, face = "bold", hjust = .5))
  p
}

#' Dots of the candidate assays in one sex: every animal of the main analysis, the stored batch-adjusted means and intervals
#' of the main model; brackets for pairs with a main-model adjusted P below 0.05 (solid) and for the follow-up (dashed).
olk_dot_data <- function(O, assays, sex) {
  v <- O$values[O$values$assay %in% assays & O$values$sex == sex & O$values$in_main_analysis, , drop = FALSE]
  v <- v[order(match(v$assay, assays), v$batch, v$animal), , drop = FALSE]
  set.seed(CT_SEED); v$gx <- match(v$group, CT_GROUPS); v$x <- v$gx + CT_BPOS[v$batch] * .26 + stats::runif(nrow(v), -.06, .06)
  m <- O$means[O$means$assay %in% assays & O$means$sex == sex, , drop = FALSE]; m$gx <- match(m$group, CT_GROUPS)
  rng <- do.call(rbind, lapply(assays, function(a) { y <- v$npx[v$assay == a]; data.frame(assay = a, ytop = max(y), span = diff(range(y))) }))
  mm <- O$contrasts[O$contrasts$assay %in% assays & O$contrasts$sex == sex & O$contrasts$comparison %in% CT_CMP[1:3] &
                    !is.na(O$contrasts$adj_p) & O$contrasts$adj_p < .05, c("assay", "comparison", "d", "adj_p")]
  fu <- O$fu[O$fu$assay %in% assays & O$fu$sex == sex & !is.na(O$fu$p_adjusted) & O$fu$p_adjusted < .05, ]
  fu <- data.frame(assay = fu$assay, comparison = OLK_FOLLOWUP_CMP, d = fu$d, adj_p = fu$p_adjusted)
  b <- rbind(cbind(mm, kind = rep("main model", nrow(mm))), cbind(fu, kind = rep("follow-up (exploratory)", nrow(fu))))
  if (nrow(b)) { b$g1 <- match(sub(" - .*", "", b$comparison), CT_GROUPS); b$g2 <- match(sub(".* - ", "", b$comparison), CT_GROUPS)
    b <- merge(b, rng, by = "assay"); b <- b[order(match(b$assay, assays), b$kind != "main model", b$comparison), ]
    b$level <- stats::ave(seq_len(nrow(b)), b$assay, FUN = seq_along); b$y <- b$ytop + b$span * (.08 + .15 * b$level) }
  list(points = v, means = m, brackets = b)
}

olk_dots <- function(O, P, assays, sex) {
  T <- P$typography; lw <- P$line$axis_pt * .75; D <- olk_dot_data(O, assays, sex)
  fac <- function(a) factor(a, levels = assays)
  pts <- D$points; pts$panel <- fac(pts$assay); mm <- D$means; mm$panel <- fac(mm$assay)
  p <- ggplot2::ggplot(pts, ggplot2::aes(x, npx)) +
    ggplot2::geom_point(ggplot2::aes(colour = group), shape = 16, size = CT_PT * .8, alpha = CT_ALPHA) +
    ggplot2::geom_linerange(data = mm, ggplot2::aes(x = gx, ymin = lower, ymax = upper), inherit.aes = FALSE, linewidth = lw * 1.8, colour = CT_MEAN) +
    ggplot2::geom_point(data = mm, ggplot2::aes(x = gx, y = mean), inherit.aes = FALSE, shape = 16, size = CT_PT_MEAN * .8, colour = CT_MEAN) +
    ggplot2::scale_colour_manual(values = unlist(P$group)) + ggplot2::scale_x_continuous(breaks = 1:3, labels = CT_GROUPS, limits = c(.45, 3.55)) +
    ggplot2::scale_y_continuous(labels = ct_num, expand = ggplot2::expansion(mult = c(.06, .08))) +
    ggplot2::facet_wrap(~panel, nrow = 1, scales = "free_y") +
    ggplot2::labs(x = NULL, y = "NPX", title = CT_SEXLAB[[sex]]) + ct_theme(P)
  if (nrow(D$brackets)) { br <- D$brackets; br$panel <- fac(br$assay); br$top <- br$y + br$span * .12
    br$lt <- ifelse(br$kind == "main model", "solid", "22")
    p <- p + ggplot2::geom_segment(data = br, ggplot2::aes(x = g1 + .08, xend = g2 - .08, y = y, yend = y, linetype = lt), inherit.aes = FALSE, linewidth = lw * 1.2, colour = "black") +
      ggplot2::scale_linetype_identity() +
      ggplot2::geom_text(data = br, ggplot2::aes(x = (g1 + g2) / 2, y = y, label = ct_pnum(adj_p)), inherit.aes = FALSE, size = ct_tx(T$annotation_pt), family = T$family, vjust = -.35) +
      ggplot2::geom_blank(data = br, ggplot2::aes(x = g1, y = top), inherit.aes = FALSE) }
  p
}

#' The three panels in one row, widths in the ratio of their content.
olk_row <- function(O, P) {
  k <- olk_candidates(O); sex <- k$sex[1]; assays <- k$assay[k$sex == sex]
  f <- olk_volcano(O, P, "main", paste0("SIS", CT_MINUS, "CON (NPX)"))
  g <- olk_dots(O, P, assays, sex)
  h <- olk_volcano(O, P, "followup", paste0("RES", CT_MINUS, "SUS within SIS (NPX)"))
  list(f = f, g = g, h = h)
}
