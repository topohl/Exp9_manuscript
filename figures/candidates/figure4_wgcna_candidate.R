#!/usr/bin/env Rscript
# Figure 4, WGCNA half (candidate; R/panels/figure4_wgcna_panels.R): panel a in the chosen "blocks"
# layout, with each candidate panel b (territory tiles, territory plane or module wheel), each with
# the original and the short row labels. Not promoted: candidate only. The wheel pages are drawn only when
# a wheel version of the same network is named (the theme-composition import, e.g. v4).
#
#   Rscript figures/candidates/figure4_wgcna_candidate.R <bundle_directory> <new_output_directory> [wheel version]

source(file.path("R", "paths.R"))
source(repo_path("R", "panels", "proteomics_style.R"))
source(repo_path("R", "panels", "proteomics_panels_figure2.R"))
source(repo_path("R", "panels", "spatial_grammar_utils.R"))
source(repo_path("R", "panels", "proteomics_panels_main.R"))
source(repo_path("R", "panels", "figure3_adaptation_panels.R"))
source(repo_path("R", "panels", "wgcna_theme_composition_panels.R"))
source(repo_path("R", "panels", "figure4_wgcna_panels.R"))

F4W_PAGE_W <- 183
F4W_A_W <- 128       # width of panel a's box (mm)
F4W_GAP <- 3
F4W_C_H <- 22
F4W_WHEEL_KEY_H <- 13
# pages: a's layout and labels, then what stands right of a
F4W_PAGES <- expand.grid(layout = "blocks", labels = F4W_LABELS, right = c("territory", "scatter", "wheel"),
                         stringsAsFactors = FALSE)

# Text has a fixed point size, so a panel's extent in cells depends on its printed pitch: iterate until the
# pitch the panel was built with is the pitch of its box.
f4w_fit <- function(build, w_mm, pitch = 3) {
  for (k in 1:4) pitch <- w_mm / build(pitch)$extent[["x"]]
  b <- build(pitch)
  b$pitch <- pitch
  b$w <- w_mm
  b$h <- w_mm * b$extent[["y"]] / b$extent[["x"]]
  b
}
# Boxes right of a, from x_b to the page edge: territory tiles, the territory plane with its key, or the
# wheel with its key.
f4w_right <- function(x, wheel, right, x_b) {
  w_r <- F4W_PAGE_W - x_b
  w_wheel <- 2 * F4W_WHEEL_R
  if (right == "scatter") {
    b <- f4w_territory_plot(x)
    return(list(boxes = list(list(plot = b$plot, x = x_b, y = 0, w = w_r, h = w_r, tag = "b"),
                             list(plot = f4w_key_b(b$n_max, w_r - 6, 9), x = x_b + 6, y = w_r + 1, w = w_r - 6, h = 9)),
                h = w_r + 1 + 9, source_data = b$source_data))
  }
  wheel_boxes <- function(x0) {
    list(list(plot = f4w_wheel_plot(x, wheel)$plot, x = x0, y = 0, w = w_wheel, h = w_wheel, tag = "b"),
         list(plot = f4w_key_wheel(w_wheel - 2, F4W_WHEEL_KEY_H), x = x0 + 2, y = w_wheel + 1.5,
              w = w_wheel - 2, h = F4W_WHEEL_KEY_H))
  }
  if (right == "territory") {
    b <- f4w_fit(function(p) f4w_territory_tiles(x, p), w_r, 4)
    return(list(boxes = list(list(plot = b$plot, x = x_b, y = 0, w = w_r, h = b$h, tag = "b")), h = b$h,
                source_data = b$source_data))
  }
  if (abs(w_r - w_wheel) > 1e-9) stop("The wheel's box must be the right column's width.", call. = FALSE)
  list(boxes = wheel_boxes(x_b), h = w_wheel + 1.5 + F4W_WHEEL_KEY_H, source_data = f4w_wheel_plot(x, wheel)$source_data)
}

f4w_render <- function(bundle, out, wheel_version = NULL) {
  for (pkg in c("ggplot2", "ggrepel", "svglite", "ragg", "systemfonts"))
    if (!requireNamespace(pkg, quietly = TRUE)) stop("Required plotting package is unavailable: ", pkg, call. = FALSE)
  if (file.exists(out)) stop("Candidate output already exists: ", out, call. = FALSE)
  x <- f4w_read(bundle)
  wheel <- if (is.null(wheel_version)) NULL else wtc_read(wheel_version)$wheel
  pages <- if (is.null(wheel)) F4W_PAGES[F4W_PAGES$right != "wheel", , drop = FALSE] else F4W_PAGES
  dir.create(out, recursive = TRUE)
  pa <- unique(pages[c("layout", "labels")])
  for (i in seq_len(nrow(pa))) {
    layout <- pa$layout[[i]]; labels <- pa$labels[[i]]
    a <- f4w_fit(function(p) f4w_bridge_plot(x, layout, labels, p), F4W_A_W)
    # the key fills a's empty top-left, right of the panel letter: the corner above the row labels and,
    # if the corner is too small, the band above the compartment headers
    k_x <- 4; k_w <- a$key_slot[["band_w"]] - k_x; k_h <- a$key_slot[["h"]] - 0.5
    key_a <- f4w_key_a(a$pitch, k_w, k_h, corner_w = a$key_slot[["w"]] - k_x, band_h = a$key_slot[["band_h"]] - 0.5)
    for (right in pages$right[pages$layout == layout & pages$labels == labels]) {
      r <- f4w_right(x, wheel, right, a$w + F4W_GAP)
      h_top <- max(a$h, r$h)
      h_page <- h_top + F4W_GAP + F4W_C_H
      boxes <- c(list(list(plot = a$plot, x = 0, y = 0, w = a$w, h = a$h, tag = "a"),
                      list(plot = key_a, x = k_x, y = 0.5, w = k_w, h = k_h)),
                 r$boxes,
                 list(list(plot = f4w_stain_space(), x = 0, y = h_top + F4W_GAP, w = F4W_PAGE_W, h = F4W_C_H, tag = "c")))
      stem <- file.path(out, sprintf("figure4_wgcna_%s_%s_%s", layout, right, labels))
      svglite::svglite(paste0(stem, ".svg"), width = F4W_PAGE_W / 25.4, height = h_page / 25.4, bg = "white")
      f4w_draw_page(boxes, F4W_PAGE_W, h_page)
      grDevices::dev.off()
      ragg::agg_png(paste0(stem, "_preview.png"), width = F4W_PAGE_W, height = h_page, units = "mm", res = 300,
                    background = "white")
      f4w_draw_page(boxes, F4W_PAGE_W, h_page)
      grDevices::dev.off()
      utils::write.csv(r$source_data, paste0(stem, "_source_data_right.csv"), row.names = FALSE)
      cat(sprintf("%s, %s, %s labels: a %.0f x %.0f mm (tile pitch %.2f mm), page %.0f x %.0f mm\n",
                  layout, right, labels, a$w, a$h, a$pitch, F4W_PAGE_W, h_page))
    }
    utils::write.csv(a$source_data$profiles,
                     file.path(out, sprintf("figure4_wgcna_%s_%s_source_data_a_profiles.csv", layout, labels)),
                     row.names = FALSE)
  }
  file.copy(file.path(bundle, "input_manifest.csv"), file.path(out, "bundle_input_manifest.csv"))
  inputs <- c(file.path(bundle, F4W_FILES), repo_path("config", "manuscript_palette.yml"),
              repo_path("config", "manuscript_spatial_order.yml"),
              if (!is.null(wheel_version))
                repo_path("source_data", "pRoteomics", wtc_bundle_id(wheel_version), "wgcna_module_wheel_structure.csv"),
              repo_path("R", "panels", c("proteomics_style.R", "proteomics_panels_figure2.R", "spatial_grammar_utils.R",
                                         "proteomics_panels_main.R", "figure3_adaptation_panels.R",
                                         "wgcna_theme_composition_panels.R", "figure4_wgcna_panels.R")),
              repo_path("figures", "candidates", "figure4_wgcna_candidate.R"))
  utils::write.csv(data.frame(path = normalizePath(inputs, winslash = "/"), sha256 = unname(tools::sha256sum(inputs))),
                   file.path(out, "render_inputs.csv"), row.names = FALSE)
  invisible(out)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (!length(args) %in% 2:3)
    stop("Usage: Rscript figures/candidates/figure4_wgcna_candidate.R <bundle_directory> <new_output_directory> [wheel version]",
         call. = FALSE)
  f4w_render(args[[1]], args[[2]], if (length(args) == 3L) args[[3]] else NULL)
}
