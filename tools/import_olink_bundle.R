#!/usr/bin/env Rscript

# Importer for the plasma Olink figure bundle (olk), drawn in Extended Data 3f-h.
#
# The bundle is owned by the Olink analysis (Analysis/Olink); `Rscript run.R --bundle` there is its only writer:
# a versioned, hash-listed directory Analysis/Olink/bundles/<bundle_id>/ registered in BUNDLE_REGISTRY.csv next to it.
#
# Run by hand. Through olk_import() (R/olink_bundle.R) it refuses a bundle that is not registered exactly once as FROZEN,
# whose manifest hash differs from the registry, whose files differ from their manifest, that carries unlisted files or lacks
# a required table, or whose provenance is not FROZEN or not from a clean tree; copies it, unchanged, into
# source_data/Olink/<bundle_id>/ (never over an existing copy); pins it in config/olink_bundle.yml and records every file
# hash in provenance/source_manifests/olink_bundle_manifest.csv.
#
# Usage (from the repository root):
#   Rscript tools/import_olink_bundle.R <bundles directory> <bundle_id>
#   e.g. Rscript tools/import_olink_bundle.R S:/Lab_Member/Tobi/Experiments/Exp9_Social-Stress/Analysis/Olink/bundles olk_v1_20261209_cdb6a8e

suppressWarnings(source(file.path("R", "paths.R")))
library(yaml)
source(repo_path("R", "conventional_bundle.R"))
source(repo_path("R", "olink_bundle.R"))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("usage: Rscript tools/import_olink_bundle.R <bundles directory> <bundle_id>", call. = FALSE)
root <- normalizePath(args[[1]], winslash = "/", mustWork = TRUE)
pin <- olk_import(root, args[[2]], repo_dir = repo_root())
olk_verify(pin)
cat("Imported and pinned Olink bundle", pin$bundle_id, "->", olk_dir(pin), "\n",
    " produced by Olink commit", substr(pin$producer_commit, 1, 7), "\n")
