#!/usr/bin/env Rscript
# ================================================================
# Script: figures/candidates/tracking_qc_candidate.R
# Stage: manuscript_candidates
# Consumes: Analysis/Behavior/SLEAP/qc (landmark_repair/, frame_agreement/, head_length/, cup_geometry/) and the SLEAPanalyzer release below
# Produces: results/figures/manuscript_candidates/tracking_qc/{tracking_qc,manual_agreement_frames}.{svg,png}, one source-data workbook per
#           figure (one sheet per panel) and input_manifest.csv
# Notes: Rendering only; every number is a cell of the inputs. Not promoted; placement (Supplementary Information) is open.
# ================================================================
#
# Two candidate supplementary figures on the tracking of the social preference test.
#   Tracking quality control and preprocessing (all 348 recordings)
#     a  the preprocessing steps and the time each touched
#     b  one frame per kind of misplaced nose: as tracked and as the analysis uses it; cup point and contact distance where it matters
#     c  blind review of rebuilt landmarks, per frame (two passes)
#     d  nose rebuilt and nose restored per recording, by batch, females and males separately
#     e  apparent cup radius per recording, by batch and cup
#     f  change in cup contact per recording by each step that changes it, by group, females and males separately
#   Agreement with the manual scoring, frame by frame (batch 1; camera 2 developed the head restoration, camera 1 held out)
#     a  where manual contact lies around the cup and the share the automated rule misses, before and after the restoration
#     b  missed and added contact by side of the cup
#     c  frame agreement (F1) and concordance of totals against the contact distance, by camera
#     d  F1 with 95% intervals over animals by camera and cup, against the agreement of two manual scorings of one trial
#     e  totals per cup session, automated minus manual against their mean (Bland-Altman), before and after the restoration
#     f  number of contact bouts per cup session, automated against manual, current and proposed bout settings

source(file.path("R", "paths.R"))
source(repo_path("R", "panels", "conventional_tests_panels.R"))
suppressPackageStartupMessages({ library(ggplot2); library(patchwork); library(data.table) })

QC <- "S:/Lab_Member/Tobi/Experiments/Exp9_Social-Stress/Analysis/Behavior/SLEAP/qc"
REL <- "S:/Lab_Member/Tobi/Experiments/Exp9_Social-Stress/Analysis/Behavior/SLEAPanalyzer_v2/releases/2026-11-05_exp9_all-batches_canonical-landmark-repair"
OUT <- repo_path("results", "figures", "manuscript_candidates", "tracking_qc")
FA <- file.path(QC, "frame_agreement")
IN <- list(
  stills = file.path(QC, "landmark_repair", "figure_stills", "stills.csv"),
  still_fixed = file.path(QC, "landmark_repair", "figure_stills", "fixed_spot.png"),
  still_object = file.path(QC, "landmark_repair", "figure_stills", "object_outside.png"),
  still_lid = file.path(QC, "landmark_repair", "figure_stills", "under_lid.png"),
  blind = file.path(QC, "landmark_repair", "blind_review", "review_scored.csv"),
  repairs = file.path(QC, "landmark_repair", "report", "tables", "landmark_repairs.csv"),
  recordings = file.path(QC, "landmark_repair", "report", "tables", "recordings.csv"),
  head = file.path(QC, "head_length", "socp_head_restore_impact.csv"),
  geometry = file.path(QC, "cup_geometry", "socp_cup_geometry.csv"),
  positions = file.path(FA, "socp_frame_positions.csv"), by_side = file.path(FA, "socp_frame_by_side.csv"),
  sweep = file.path(FA, "socp_frame_sweep.csv"), summary = file.path(FA, "socp_frame_summary.csv"),
  totals = file.path(FA, "socp_frame_totals.csv"), human = file.path(FA, "socp_frame_human_pair.csv"),
  bouts = file.path(FA, "socp_bout_sessions.csv"))
IN$release <- list.files(file.path(REL, "assay_summaries", "SocP"), "^combined_output[.]csv$", recursive = TRUE, full.names = TRUE)
stopifnot("every input exists" = all(file.exists(unlist(IN))), length(IN$release) == 18)

P <- yaml::read_yaml(repo_path("config", "manuscript_palette.yml")); T <- P$typography
INK <- P$evidence$supported; QUIET <- P$evidence$descriptive; MISS <- P$evidence$qc_context; OV <- P$overlay
NOSES <- c("without restoration", "restored")
NOSE_LAB <- c(`without restoration` = "Nose before restoration", restored = "Head length restored")
NOSE_COL <- c(`Nose before restoration` = QUIET, `Head length restored` = INK)
CAM_LAB <- c(`camera 2` = "Camera 2 (developed)", `camera 1` = "Camera 1 (held out)")
SEXLAB <- c(Female = "Females", Male = "Males")
th <- ct_theme(P); tx <- function(pt) ct_tx(pt)
lgd <- theme(legend.position = "bottom", legend.key.size = grid::unit(2.2, "mm"), legend.text = element_text(size = T$legend_text_pt),
             legend.margin = margin(0, 0, 0, 0), legend.box.margin = margin(-2, 0, 0, 0, "mm"))
tag <- function(p) p + plot_annotation(tag_levels = "a") & theme(plot.tag = element_text(size = T$panel_label_pt, face = "bold", family = T$family))
SD1 <- list(); SD2 <- list()

# ================================================================ figure 1
rep <- fread(IN$repairs); rec <- fread(IN$recordings); head <- fread(IN$head); rel <- rbindlist(lapply(IN$release, fread), fill = TRUE)
geo <- fread(IN$geometry)
stopifnot(nrow(rec) == 348, nrow(head) == 348, nrow(rel) == 348, nrow(geo) == 696)
meta <- unique(rec[, .(Code, Sex, Group)]); meta[, sex := factor(SEXLAB[Sex], SEXLAB)]
total_s <- sum(rel$totalTime)
nose <- rep[landmark == "nose"]; body <- rep[landmark == "bodycentre"]
pct <- function(x) { p <- 100 * x / total_s; fifelse(p < .01, "<0.01%", sprintf("%.2f%%", p)) }
steps <- data.table(
  step = c("Pose\nestimation", "Outside\nthe arena", "Skeleton\ncheck", "Rebuild", "Bridge\ngaps", "On top of\na cup", "Short\nhead", "Contact"),
  detail = c("11 body\nlandmarks", "nose\nremoved", "nose\nremoved", sprintf("from the head;\n%s s refused", format(round(sum(head$nose_refused_s)), big.mark = ",")),
             "up to\n0.2 s", "not\ncontact", "restored to\nmedian length", "nose within\n6 cm"),
  seconds = c(total_s, sum(nose$outside_s), sum(nose$flagged_s), sum(head$nose_rebuilt_s) + sum(body$reconstructed_s),
              sum(rel$interpolated_time_s), sum(rec$on_cup_s), sum(head$nose_restored_s), NA))
steps[, amount := fifelse(is.na(seconds), "", sprintf("%s s\n(%s)", format(round(seconds), big.mark = ","), pct(seconds)))]
steps[1, amount := sprintf("%d recordings\n%.1f h", nrow(rec), seconds / 3600)]
steps[, x := seq_len(.N)]
SD1$a_preprocessing <- steps[, .(step = gsub("\n", " ", step), what = gsub("\n", " ", detail), seconds, share_of_recorded_time = seconds / total_s)]
fa <- ggplot(steps) +
  geom_segment(data = steps[x < max(x)], aes(x = x + .43, xend = x + .57, y = 0, yend = 0), linewidth = P$line$axis_pt, colour = CT_GREY,
               arrow = grid::arrow(length = grid::unit(.8, "mm"), type = "closed")) +
  geom_tile(aes(x, 0), width = .86, height = 1.9, fill = "white", colour = CT_GREY, linewidth = P$line$axis_pt * .75) +
  geom_text(aes(x, .62, label = step), size = tx(T$axis_text_pt), family = T$family, fontface = "bold", lineheight = .9) +
  geom_text(aes(x, 0, label = detail), size = tx(T$annotation_pt), family = T$family, colour = CT_GREY, lineheight = .9) +
  geom_text(aes(x, -.62, label = amount), size = tx(T$annotation_pt), family = T$family, colour = INK, lineheight = .9) +
  coord_cartesian(xlim = c(.5, nrow(steps) + .5), ylim = c(-1, 1), expand = FALSE) + theme_void(base_family = T$family) +
  theme(plot.margin = margin(1, 1, 1, 1, "mm"))

still <- function(file, title) {
  img <- png::readPNG(file); img <- img[seq(1, nrow(img), by = 2), seq(1, ncol(img), by = 2), ]   # 450 px: enough at 40 mm
  ggplot() + annotation_raster(img, 0, 1, 0, 1) + coord_fixed(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + labs(title = title) +
    theme_void(base_family = T$family) + theme(plot.title = element_text(size = T$axis_text_pt, hjust = 0, margin = margin(b = .8, unit = "mm")),
                                               plot.margin = margin(0, 1, 0, 1, "mm"))
}
key <- ggplot() +
  annotate("point", x = 0, y = 0, shape = 16, size = 1.6, colour = OV$tracked) +
  annotate("point", x = 3.2, y = 0, shape = 1, size = 2.2, stroke = .7, colour = OV$analysed) +
  annotate("point", x = 6.9, y = 0, shape = 0, size = 1.3, stroke = .5, colour = "grey30") +
  annotate("point", x = 8.9, y = 0, shape = 3, size = 1.6, colour = "grey30") +
  annotate("text", x = c(.3, 3.5, 7.2, 9.2), y = 0, hjust = 0, size = tx(T$legend_text_pt), family = T$family,
           label = c("nose as tracked", "as analysed", "ears", "cup point, 6-cm contact distance")) +
  coord_cartesian(xlim = c(-.3, 14), ylim = c(-1, 1)) + theme_void()
st <- fread(IN$stills)
SD1$b_stills <- st[, .(still, kind, batch, Code, phase, frame, nose_status, head_ratio, tracked_x, tracked_y, used_x, used_y, cup_x, cup_y, px_per_cm,
                       tracked_to_cup_cm, used_to_cup_cm)]
fb <- wrap_elements(full = (still(IN$still_fixed, "Fixed spot at the image edge") | still(IN$still_object, "Object outside the arena") |
                              still(IN$still_lid, "Head under the cup lid")) / key + plot_layout(heights = c(1, .08)))

bl <- fread(IN$blind)[category != "collapse"]
tile <- bl[, .(orig = sum(orig_on), other = sum(other_on), passes = .N), by = .(tile_id, category, code, phase)]
stopifnot(all(tile$passes == 2))
B <- rbind(tile[category == "control", .(set = "Unflagged frames", marker = "Tracked nose", k = orig)],
           tile[category == "control", .(set = "Unflagged frames", marker = "Decoy, 5 cm away", k = other)],
           tile[category == "nose", .(set = "Nose flagged", marker = "As tracked", k = orig)],
           tile[category == "nose", .(set = "Nose flagged", marker = "Rebuilt", k = other)],
           tile[category == "bodycentre", .(set = "Body centre flagged", marker = "As tracked", k = orig)],
           tile[category == "bodycentre", .(set = "Body centre flagged", marker = "Rebuilt", k = other)])
Bs <- B[, .N, by = .(set, marker, k)]
Bs[, `:=`(calls = factor(c("in neither pass", "in one pass", "in both passes")[k + 1], c("in neither pass", "in one pass", "in both passes")),
          set = factor(set, c("Unflagged frames", "Nose flagged", "Body centre flagged")))]
Bs[, marker := factor(marker, rev(c("Tracked nose", "Decoy, 5 cm away", "As tracked", "Rebuilt")))]
SD1$c_blind_review <- dcast(Bs, set + marker ~ calls, value.var = "N", fill = 0)
fc <- ggplot(Bs, aes(N, marker, fill = calls)) + geom_col(width = .65, position = position_stack(reverse = TRUE)) +
  scale_fill_manual(values = c(`in neither pass` = "#E6E4DF", `in one pass` = "#7C93A6", `in both passes` = INK), name = "On the landmark") +
  scale_x_continuous(expand = c(0, 0)) + facet_wrap(~ set, ncol = 1, scales = "free") + labs(x = "Frames", y = NULL) + th + lgd +
  theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(), legend.direction = "vertical", legend.position = "right")

D <- rbind(head[, .(batch, phase, Code, value = nose_rebuilt_s, step = "Nose rebuilt (repair)")],
           head[, .(batch, phase, Code, value = nose_restored_s, step = "Nose restored (short head)")])
D <- meta[D, on = "Code"]; stopifnot(!anyNA(D$sex))
SD1$d_per_recording <- D[, .(step, batch, phase, Code, Sex, Group, seconds = value)]
fd <- ggplot(D, aes(batch, value)) +
  geom_point(shape = 16, size = .8, alpha = .55, colour = INK, position = position_jitter(width = .25, height = 0, seed = 1)) +
  stat_summary(fun = median, geom = "crossbar", width = .6, linewidth = .25, colour = "black") +
  scale_y_continuous(trans = "pseudo_log", breaks = c(0, 1, 10, 100), labels = ct_num) +
  facet_grid(step ~ sex, scales = "free_x", space = "free_x") + labs(x = NULL, y = "Seconds per recording") + th +
  theme(strip.text.y = element_text(angle = -90))

G <- geo[, .(batch, phase, Code, cup = fifelse(cup == "socl", "left", "right"), radius = r05)]
G <- meta[G, on = "Code"]
SD1$e_cup_radius <- G[, .(batch, phase, Code, Sex, cup, apparent_radius_cm = radius)]
fe <- ggplot(G[is.finite(radius)], aes(batch, radius, colour = cup)) +
  geom_point(shape = 16, size = .6, alpha = .5, position = position_jitterdodge(jitter.width = .15, dodge.width = .6, seed = 2)) +
  stat_summary(aes(group = cup), fun = median, geom = "crossbar", width = .25, linewidth = .3, colour = "black", position = position_dodge(width = .6)) +
  scale_colour_manual(values = c(left = QUIET, right = INK), name = "Cup") + scale_y_continuous(limits = c(2, 5.5)) +
  facet_grid(. ~ sex, scales = "free_x", space = "free_x") + labs(x = NULL, y = "Apparent cup radius (cm)") + th + lgd

# the repair as released plus what its head check changes; then the restoration on top
rc <- head[rec, on = .(Code, phase), nomatch = 0]; stopifnot(nrow(rc) == 348)
ch <- rbind(rc[, .(Code, phase, step = "Landmark repair", change = (novel_after_s + familiar_after_s) - (novel_before_s + familiar_before_s) +
                     (left_head_check + right_head_check) - (left_released + right_released))],
            head[, .(Code, phase, step = "Head length restored", change = (left_final + right_final) - (left_head_check + right_head_check))])
ch <- meta[ch, on = "Code"]; ch[, `:=`(step = factor(step, c("Landmark repair", "Head length restored")), Group = factor(Group, c("CON", "RES", "SUS")))]
SD1$f_contact_change <- ch[, .(step, Code, phase, Sex, Group, change_s = change)]
ff <- ggplot(ch, aes(Group, change, colour = Group)) + geom_hline(yintercept = 0, linewidth = P$line$reference_pt, colour = "grey55") +
  geom_point(shape = 16, size = .7, alpha = .6, position = position_jitter(width = .25, height = 0, seed = 3)) +
  stat_summary(fun = median, geom = "crossbar", width = .55, linewidth = .3, colour = "black") +
  scale_colour_manual(values = unlist(P$group), guide = "none") +
  facet_grid(step ~ sex, scales = "free_y") + labs(x = NULL, y = "Change in cup contact (s per recording)") + th +
  theme(strip.text.y = element_text(angle = -90))

fig1 <- tag(fa / ((fb | fc) + plot_layout(widths = c(2.2, 1))) / ((fd | fe | ff) + plot_layout(widths = c(1.25, 1, .9))) +
  plot_layout(heights = c(24, 54, 70)))

# ================================================================ figure 2
pos <- fread(IN$positions)[nose %in% NOSES]
cell <- dcast(pos[status %in% c("both", "manual only")], nose + x + y ~ status, value.var = "time_s", fun.aggregate = sum, fill = 0)
setnames(cell, c("both", "manual only"), c("both_s", "missed_s"))
cell[, `:=`(manual_s = both_s + missed_s, nose = factor(NOSE_LAB[nose], NOSE_LAB))][, missed := missed_s / manual_s]
cell <- cell[manual_s >= .2]
SD2$a_positions <- cell[, .(nose, x_cm = x, y_cm = y, manual_contact_s = manual_s, missed_s, share_missed = missed)]
circ <- data.table(t = seq(0, 2 * pi, length.out = 200))[, .(x = 6 * cos(t), y = 6 * sin(t))]
g_a <- ggplot(cell, aes(x, y)) +
  geom_tile(aes(fill = missed, alpha = pmin(manual_s, 20)), width = .5, height = .5) +
  geom_path(data = circ, aes(x, y), linewidth = P$line$reference_pt, linetype = "22", colour = "black") +
  annotate("point", x = 0, y = 0, shape = 3, size = 1.2) +
  scale_fill_gradient(low = QUIET, high = MISS, limits = c(0, 1), name = "Share of manual\ncontact missed") +
  scale_alpha(range = c(.2, 1), limits = c(0, 20), name = "Manual contact (s)", breaks = c(1, 10, 20), labels = c("1", "10", "20+")) +
  coord_fixed(xlim = c(-11, 9), ylim = c(-9, 9), expand = FALSE) + facet_wrap(~ nose, nrow = 1) +
  labs(x = "Toward the other cup (cm)", y = "Toward the lid side (cm)") + th + lgd + theme(legend.key.width = grid::unit(5, "mm"))

bs <- fread(IN$by_side)
S <- bs[, .(missed_before = sum(missed_s), missed_after = sum(missed_restored_s), added_before = sum(added_s), added_after = sum(added_restored_s),
            manual = sum(manual_s)), by = side]
SD2$b_by_side <- S
S <- melt(S, id.vars = c("side", "manual"))
S[, `:=`(measure = fifelse(grepl("missed", variable), "Missed", "Added"), nose = factor(fifelse(grepl("before", variable), NOSE_LAB[1], NOSE_LAB[2]), NOSE_LAB),
         side = factor(paste0(side, "\u00b0"), paste0(c("0-45", "45-90", "90-135", "135-180"), "\u00b0")))]
S[, measure := factor(measure, c("Missed", "Added"))]
g_b <- ggplot(S, aes(side, value, fill = nose)) + geom_col(position = position_dodge(width = .75), width = .7) +
  geom_text(data = unique(S[measure == "Missed", .(side, manual, measure)]), aes(side, manual * 0 + 640, label = sprintf("%.0f s", manual)), inherit.aes = FALSE,
            size = tx(T$annotation_pt), family = T$family, colour = CT_GREY) +
  scale_fill_manual(values = NOSE_COL, name = NULL) + scale_y_continuous(expand = c(0, 0), limits = c(0, 680)) +
  facet_wrap(~ measure, ncol = 1) + labs(x = "Side of the cup (0\u00b0 toward the other cup)", y = "Contact (s)") + th + lgd

sw <- fread(IN$sweep)[role == "all" & nose %in% NOSES]
SW <- melt(sw[, .(nose, camera, contact_distance_cm, `Frame agreement (F1)` = f1, `Concordance of totals` = ccc)], id.vars = c("nose", "camera", "contact_distance_cm"))
SW[, `:=`(nose = factor(NOSE_LAB[nose], NOSE_LAB), camera = factor(CAM_LAB[camera], CAM_LAB))]
best <- SW[, .SD[which.max(value)], by = .(nose, camera, variable)]
SD2$c_sweep <- sw
g_c <- ggplot(SW, aes(contact_distance_cm, value, colour = nose)) + geom_vline(xintercept = 6, linetype = "22", linewidth = P$line$reference_pt, colour = "grey55") +
  geom_line(linewidth = P$line$data_pt) + geom_point(data = best, shape = 16, size = 1.2) + scale_colour_manual(values = NOSE_COL, name = NULL) +
  coord_cartesian(xlim = c(4.5, 8)) + facet_grid(variable ~ camera, scales = "free_y") + labs(x = "Contact distance (cm)", y = NULL) + th + lgd

sm <- fread(IN$summary)[nose %in% NOSES & camera != "both" & role != "all"]
hp <- fread(IN$human)[comparison == "manual 1 against manual 2"]$f1
sm[, `:=`(nose = factor(NOSE_LAB[nose], NOSE_LAB), camera = factor(CAM_LAB[camera], CAM_LAB),
          role = factor(c(`stranger cup` = "Stranger cup", `other cup` = "Other cup", habituation = "Habituation")[role], c("Habituation", "Other cup", "Stranger cup")))]
SD2$d_f1 <- sm[, .(nose, camera, role, cup_sessions, animals, precision, recall, f1, f1_low, f1_high)]
SD2$d_manual_pair <- fread(IN$human)
g_d <- ggplot(sm, aes(f1, role, colour = nose)) + geom_vline(xintercept = hp, linetype = "22", linewidth = P$line$reference_pt, colour = MISS) +
  geom_errorbarh(aes(xmin = f1_low, xmax = f1_high), height = 0, linewidth = P$line$data_pt * .8, position = position_dodge(width = .5)) +
  geom_point(shape = 16, size = 1.3, position = position_dodge(width = .5)) + scale_colour_manual(values = NOSE_COL, name = NULL) +
  facet_wrap(~ camera, ncol = 1) + labs(x = "Frame agreement (F1)", y = NULL) + th + lgd

tt <- fread(IN$totals)[nose %in% NOSES]
tt[, `:=`(mean_s = (auto_s + manual_s) / 2, diff_s = auto_s - manual_s, nose = factor(NOSE_LAB[nose], NOSE_LAB), camera = factor(CAM_LAB[camera], CAM_LAB))]
ba <- tt[, .(bias = mean(diff_s), lo = mean(diff_s) - 1.96 * sd(diff_s), hi = mean(diff_s) + 1.96 * sd(diff_s)), by = nose]
SD2$e_totals <- tt[, .(nose, camera, code, phase, cup, role, manual_s, automated_s = auto_s, mean_s, difference_s = diff_s)]
lim <- max(abs(tt$diff_s)) * 1.05
g_e <- ggplot(tt, aes(mean_s, diff_s)) + geom_hline(yintercept = 0, linewidth = P$line$reference_pt, colour = "grey55") +
  geom_hline(data = ba, aes(yintercept = bias), linewidth = P$line$reference_pt, colour = "black") +
  geom_hline(data = ba, aes(yintercept = lo), linewidth = P$line$reference_pt, linetype = "22", colour = "black") +
  geom_hline(data = ba, aes(yintercept = hi), linewidth = P$line$reference_pt, linetype = "22", colour = "black") +
  geom_point(aes(shape = camera), size = .8, alpha = .75, colour = INK) + scale_shape_manual(values = c(16, 17), name = NULL) +
  scale_y_continuous(limits = c(-lim, lim)) + facet_wrap(~ nose, nrow = 1) +
  labs(x = "Mean of the two scorings (s)", y = "Automated minus manual (s)") + th + lgd + theme(aspect.ratio = 1)

bo <- fread(IN$bouts)[(merge_gap_s == 0 & min_bout_s == 0) | (merge_gap_s == .5 & min_bout_s == .2)]
bo[, setting := factor(fifelse(merge_gap_s == 0, "Current: every frame run", "Gaps up to 0.5 s bridged,\nbouts of at least 0.2 s"),
                       c("Current: every frame run", "Gaps up to 0.5 s bridged,\nbouts of at least 0.2 s"))]
bo[, camera := factor(CAM_LAB[camera], CAM_LAB)]
bc <- bo[, .(ccc = { n <- .N; sx <- var(auto_bouts) * (n - 1) / n; sy <- var(manual_bouts) * (n - 1) / n; sxy <- cov(auto_bouts, manual_bouts) * (n - 1) / n
  2 * sxy / (sx + sy + (mean(auto_bouts) - mean(manual_bouts))^2) }), by = setting]
SD2$f_bouts <- bo[, .(setting, merge_gap_s, min_bout_s, camera, code, phase, cup, role, manual_bouts, automated_bouts = auto_bouts)]
bmax <- max(bo$auto_bouts, bo$manual_bouts) * 1.03
g_f <- ggplot(bo, aes(manual_bouts, auto_bouts)) + geom_abline(slope = 1, intercept = 0, linetype = "22", linewidth = P$line$reference_pt * .75, colour = "grey55") +
  geom_point(aes(shape = camera), size = .8, alpha = .75, colour = INK) + scale_shape_manual(values = c(16, 17), name = NULL) +
  geom_text(data = bc, aes(x = 0, y = bmax, label = sprintf("CCC = %.2f", ccc)), hjust = 0, vjust = 1, size = tx(T$annotation_pt), family = T$family) +
  coord_fixed(xlim = c(0, bmax), ylim = c(0, bmax)) + facet_wrap(~ setting, nrow = 1) +
  labs(x = "Manual bouts", y = "Automated bouts") + th + lgd

fig2 <- tag((((g_a | g_b) + plot_layout(widths = c(1.35, 1))) / ((g_c | g_d) + plot_layout(widths = c(1.2, 1))) / ((g_e | g_f) + plot_layout(widths = c(1, 1)))) +
  plot_layout(heights = c(55, 55, 55)))

# ================================================================ write
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
save <- function(p, stem, h) {
  ggsave(file.path(OUT, paste0(stem, ".svg")), p, device = svglite::svglite, width = 183, height = h, units = "mm", bg = "white")
  ggsave(file.path(OUT, paste0(stem, ".png")), p, device = ragg::agg_png, width = 183, height = h, units = "mm", dpi = 300, bg = "white")
}
save(fig1, "tracking_qc", 165); save(fig2, "manual_agreement_frames", 185)
book <- function(sd, file) { wb <- openxlsx::createWorkbook(); for (s in names(sd)) { openxlsx::addWorksheet(wb, s); openxlsx::writeData(wb, s, sd[[s]]) }
  openxlsx::saveWorkbook(wb, file.path(OUT, file), overwrite = TRUE) }
book(SD1, "tracking_qc_source_data.xlsx"); book(SD2, "manual_agreement_frames_source_data.xlsx")
unlink(file.path(OUT, "source_data.xlsx"))
files <- unlist(IN)
fwrite(data.table(input = names(files), path = files, sha256 = unname(tools::sha256sum(files))), file.path(OUT, "input_manifest.csv"))
cat("written:", OUT, "\n")
