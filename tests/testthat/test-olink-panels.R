# Extended Data 3f-h: plasma cytokines from the pinned Olink bundle (R/olink_bundle.R, R/panels/olink_panels.R).
#
# Portable: the pinned bundle and the panel library only; nothing is rendered. Each check compares what the panels would
# draw with the frozen bundle. The importer is checked on a made-up bundle in a temporary folder.

source(testthat::test_path("..", "..", "R", "paths.R"))
source(repo_path("R", "conventional_bundle.R"))
source(repo_path("R", "olink_bundle.R"))
source(repo_path("R", "panels", "conventional_tests_panels.R"))
source(repo_path("R", "panels", "olink_panels.R"))
testthat::skip_if_not(file.exists(repo_path(OLK_PIN_FILE)), "no Olink bundle pinned")
O <- olk_read()

testthat::test_that("the pinned Olink bundle verifies, is frozen and comes from a clean Olink commit", {
  testthat::expect_true(olk_verify(O$pin))
  prov <- ctp_provenance(file.path(olk_dir(O$pin), "H_provenance.csv"))
  testthat::expect_identical(prov$status, "FROZEN")
  testthat::expect_identical(prov$bundle_id, O$pin$bundle_id)
  testthat::expect_identical(prov$producer_commit, O$pin$producer_commit)
  testthat::expect_identical(prov$producer_tree_clean, "TRUE")
  testthat::expect_true(grepl(OLK_ID_PATTERN, O$pin$bundle_id))
})

testthat::test_that("every analysed assay has all five tests once in each sex, and the follow-up covers the same assays", {
  an <- O$assays[O$assays$analysed, ]
  for (s in CT_SEXES) {
    a <- sort(an$assay[an$sex == s]); d <- O$contrasts[O$contrasts$sex == s, ]
    testthat::expect_identical(nrow(d), length(a) * 5L, info = s)
    testthat::expect_false(anyDuplicated(d[c("assay", "comparison")]) > 0)
    testthat::expect_setequal(unique(d$comparison), c("Any difference", CT_CMP))
    testthat::expect_identical(sort(O$fu$assay[O$fu$sex == s]), a, info = s)
  }
})

testthat::test_that("the volcanoes draw the stored estimate and P of every analysed assay, and name exactly those with adjusted P < 0.05", {
  v <- olk_volcano_data(O, "main"); k <- O$contrasts[O$contrasts$comparison == "SIS - CON", ]
  testthat::expect_identical(nrow(v), nrow(k))
  i <- match(paste(v$sex, v$assay), paste(k$sex, k$assay)); testthat::expect_false(anyNA(i))
  testthat::expect_identical(v$estimate, k$estimate[i]); testthat::expect_identical(v$p, k$p[i])
  testthat::expect_identical(v$significant, !is.na(k$adj_p[i]) & k$adj_p[i] < .05)
  h <- olk_volcano_data(O, "followup")
  testthat::expect_identical(nrow(h), nrow(O$fu))
  j <- match(paste(h$sex, h$assay), paste(O$fu$sex, O$fu$assay)); testthat::expect_false(anyNA(j))
  testthat::expect_identical(h$estimate, O$fu$estimate[j]); testthat::expect_identical(h$p, O$fu$p[j])
  testthat::expect_identical(h$significant, !is.na(O$fu$p_adjusted[j]) & O$fu$p_adjusted[j] < .05)
})

testthat::test_that("panel g shows the assays that pass the follow-up, with every animal's stored NPX and the stored means", {
  k <- olk_candidates(O); testthat::expect_gt(nrow(k), 0L); testthat::expect_identical(length(unique(k$sex)), 1L)
  testthat::expect_setequal(paste(k$sex, k$assay), paste(O$fu$sex, O$fu$assay)[O$fu$p_adjusted < .05])
  s <- k$sex[1]; D <- olk_dot_data(O, k$assay, s)
  v <- O$values[O$values$assay %in% k$assay & O$values$sex == s & O$values$in_main_analysis, ]
  testthat::expect_identical(nrow(D$points), nrow(v))
  i <- match(paste(D$points$animal, D$points$assay), paste(v$animal, v$assay)); testthat::expect_false(anyNA(i))
  testthat::expect_identical(D$points$npx, v$npx[i])
  testthat::expect_identical(nrow(D$means), length(k$assay) * 3L)
  m <- O$means[O$means$sex == s & O$means$assay %in% k$assay, ]
  testthat::expect_identical(D$means$mean, m$mean)
})

testthat::test_that("solid brackets mark main-model adjusted P < 0.05 and dashed ones the follow-up, nothing else", {
  k <- olk_candidates(O); s <- k$sex[1]; b <- olk_dot_data(O, k$assay, s)$brackets
  main <- O$contrasts[O$contrasts$sex == s & O$contrasts$assay %in% k$assay & O$contrasts$comparison %in% CT_CMP[1:3] &
                      !is.na(O$contrasts$adj_p) & O$contrasts$adj_p < .05, ]
  fu <- O$fu[O$fu$sex == s & O$fu$assay %in% k$assay & O$fu$p_adjusted < .05, ]
  want <- c(if (nrow(main)) paste(main$assay, main$comparison, "main model"), paste(fu$assay, "RES - SUS", "follow-up (exploratory)"))
  testthat::expect_setequal(paste(b$assay, b$comparison, b$kind), want)
  testthat::expect_identical(b$adj_p[b$kind != "main model"], fu$p_adjusted[match(b$assay[b$kind != "main model"], fu$assay)])
})

testthat::test_that("the contract names the pinned Olink bundle and lists the panels f to h of Extended Data 3", {
  y <- yaml::read_yaml(repo_path("figures", "contracts", "figure_contract.yml"))$figures$ED_physiology
  testthat::expect_identical(as.character(y$olink_bundle_id), O$pin$bundle_id)
  testthat::expect_true(all(c("03f", "03g", "03h") %in% vapply(y$panels, function(p) as.character(p$id), "")))
})

testthat::test_that("the importer copies a frozen bundle unchanged and refuses anything else", {
  src <- tempfile("olk_src_"); repo <- tempfile("olk_repo_"); dir.create(src); dir.create(repo)
  id <- "olk_v1_20990101_abcdef0"; b <- file.path(src, id); dir.create(b)
  for (f in setdiff(OLK_REQUIRED_FILES, "H_provenance.csv")) utils::write.csv(data.frame(x = 1:2), file.path(b, f), row.names = FALSE)
  utils::write.csv(data.frame(key = c("bundle_id", "status", "producer", "producer_commit", "producer_tree_clean", "created_at"),
                              value = c(id, "FROZEN", "test", strrep("a", 40), "TRUE", "2099-01-01")), file.path(b, "H_provenance.csv"), row.names = FALSE)
  man <- data.frame(file = OLK_REQUIRED_FILES, rows = 2L, bytes = file.size(file.path(b, OLK_REQUIRED_FILES)), sha256 = ctp_sha(file.path(b, OLK_REQUIRED_FILES)))
  utils::write.csv(man, file.path(b, "00_manifest.csv"), row.names = FALSE)
  reg <- data.frame(bundle_id = id, status = "FROZEN", created_at = "2099-01-01", producer_commit = strrep("a", 40), manifest_sha256 = ctp_sha(file.path(b, "00_manifest.csv")))
  utils::write.csv(reg, file.path(src, "BUNDLE_REGISTRY.csv"), row.names = FALSE)
  pin <- olk_import(src, id, repo_dir = repo)
  testthat::expect_true(olk_verify(pin, repo_dir = repo))
  testthat::expect_error(olk_import(src, id, repo_dir = repo), "already imported")
  write("tampered", file.path(b, "A_assays.csv"), append = TRUE)
  testthat::expect_error(olk_check_source(src, id), "differs from its manifest")
  testthat::expect_error(olk_check_source(src, "ctp_v1_20990101_abcdef0"), "Not an Olink bundle id")
  unlink(c(src, repo), recursive = TRUE)
})
