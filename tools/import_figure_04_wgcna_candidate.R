#!/usr/bin/env Rscript
# Freeze the Figure 4 WGCNA candidate source exported by pRoteomics (tools/export_figure_04_wgcna_candidate.R there;
# eight animals, 2026-11-23) under source_data/pRoteomics/figure_04_wgcna_candidate/, with its rows in both manifests.
# --replace swaps an existing import for a new export of the same identity: the files and their rows in this
# repository's manifest are replaced; the pRoteomics manifest must not list the identity yet.
# Usage (repository root): Rscript tools/import_figure_04_wgcna_candidate.R <pRoteomics_root> [--replace]
source(file.path("R", "paths.R"))
args <- commandArgs(trailingOnly = TRUE)
replace <- "--replace" %in% args
args <- setdiff(args, "--replace")
if (length(args) != 1L || !dir.exists(args[[1]]))
  stop("Usage: Rscript tools/import_figure_04_wgcna_candidate.R <pRoteomics_root> [--replace]", call. = FALSE)
p_root <- normalizePath(args[[1]], winslash = "/", mustWork = TRUE)
if (!file.exists(file.path(p_root, "pipeline.yml"))) stop("Argument is not the pRoteomics checkout.", call. = FALSE)
norm <- yaml::read_yaml(file.path(p_root, "config", "normalisation.yml"))
if (!identical(norm$decision, "approved") || !identical(norm$sample_centring, norm$approved_sample_centring))
  stop("Not the approved primary tree (config/normalisation.yml).", call. = FALSE)
id <- "figure_04_wgcna_candidate"
names <- c("modules.csv", "module_profiles.csv", "territory_plane.csv", "figure2_links.csv", "family_composition.csv",
           "family_near_misses.csv", "exemplar_modules.csv", "input_manifest.csv")
source_dir <- file.path(p_root, "exports", "publication_source_data", id)
dest_dir <- repo_path("source_data", "pRoteomics", id)
source_manifest <- file.path(p_root, "exports", "publication_source_data", "manifest.csv")
dest_manifest <- repo_path("source_data", "pRoteomics", "manifest.csv")
if (!all(file.exists(file.path(source_dir, names)))) stop("Source files missing: ", source_dir, call. = FALSE)
if (!setequal(list.files(source_dir), names)) stop("The export holds other files than the candidate's: ", source_dir, call. = FALSE)
if (replace && file.exists(dest_dir)) {
  m <- read.csv(dest_manifest, stringsAsFactors = FALSE, check.names = FALSE)
  con <- file(dest_manifest, "wb")
  write.csv(m[m$publication_id != id, , drop = FALSE], con, row.names = FALSE)   # LF, as committed
  close(con)
  unlink(file.path(dest_dir, names))
  if (length(list.files(dest_dir))) stop("Unexpected files left in ", dest_dir, call. = FALSE)
  unlink(dest_dir, recursive = TRUE)
}
if (file.exists(dest_dir)) stop("Manuscript import already exists (use --replace).", call. = FALSE)
for (path in c(source_manifest, dest_manifest))
  if (any(read.csv(path, stringsAsFactors = FALSE)$publication_id == id))
    stop("Manifest already contains this export: ", path, call. = FALSE)
rev <- system2("git", c("-C", shQuote(p_root), "rev-parse", "HEAD"), stdout = TRUE)
if (length(rev) != 1L || !grepl("^[0-9a-f]{40}$", rev)) stop("Could not read pRoteomics Git revision.", call. = FALSE)
dirty <- system2("git", c("-C", shQuote(p_root), "status", "--porcelain", "--untracked-files=no"), stdout = TRUE)
if (length(dirty)) stop("pRoteomics has uncommitted changes to tracked files; commit before importing.", call. = FALSE)
dir.create(dest_dir, recursive = TRUE)
if (!all(file.copy(file.path(source_dir, names), file.path(dest_dir, names)))) stop("Manuscript source copy incomplete.", call. = FALSE)
entry <- do.call(rbind, lapply(names, function(name) {
  hash <- unname(tools::sha256sum(file.path(source_dir, name)))
  if (!identical(hash, unname(tools::sha256sum(file.path(dest_dir, name))))) stop("Copied source hash mismatch: ", name, call. = FALSE)
  tab <- read.csv(file.path(dest_dir, name), stringsAsFactors = FALSE)
  relative <- paste0("exports/publication_source_data/", id, "/", name)
  data.frame(publication_id = id, source_repo = "topohl/pRoteomics", source_commit = rev,
             source_analysis = "tools/export_figure_04_wgcna_candidate.R", source_table = relative, exported_file = relative,
             rows = nrow(tab), columns = ncol(tab), sha256 = hash, contract_version = "figure_04_wgcna_candidate_v1")
}))
lines <- character()
buffer <- textConnection("lines", "w", local = TRUE)
write.table(entry, buffer, sep = ",", row.names = FALSE, col.names = FALSE, quote = TRUE, qmethod = "double")
close(buffer)
for (path in c(source_manifest, dest_manifest)) {
  con <- file(path, open = "ab")
  writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), con)
  close(con)
}
cat("Imported ", length(names), " frozen Figure 4 WGCNA candidate files (pRoteomics ", substr(rev, 1, 7), ") into ",
    dest_dir, "\n", sep = "")
