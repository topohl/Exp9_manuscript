# The conventional-tests Extended Data (figures/scripts/extended_data_conventional_tests.R): Extended Data 1 to 3 (10 to 12 until 2026-10-20).
#
# Portable: the pinned SISanalyzer bundle and the panel library only. The entry script is never sourced, so nothing is
# rendered; each check compares what the panels would draw with the frozen bundle.

source(testthat::test_path("..", "..", "R", "paths.R"))
source(repo_path("R", "conventional_bundle.R"))
source(repo_path("R", "panels", "conventional_tests_panels.R"))
testthat::skip_if_not(file.exists(repo_path(CTP_PIN_FILE)), "no conventional-tests bundle pinned")
X <- ct_read()
MAINS <- list(Behaviour = X$measures$id[X$measures$domain == "Behaviour" & X$measures$main],
              Physiology = X$measures$id[X$measures$domain == "Physiology" & X$measures$main])

testthat::test_that("the pinned bundle verifies, is frozen and comes from a clean SISanalyzer commit", {
  testthat::expect_true(ctp_verify(X$pin))
  prov <- ctp_provenance(file.path(ctp_dir(X$pin), "H_provenance.csv"))
  testthat::expect_identical(prov$status, "FROZEN")
  testthat::expect_identical(prov$bundle_id, X$pin$bundle_id)
  testthat::expect_identical(prov$producer_commit, X$pin$producer_commit)
  testthat::expect_identical(prov$producer_tree_clean, "TRUE")
  testthat::expect_true(grepl(CTP_ID_PATTERN, X$pin$bundle_id))
})

testthat::test_that("every comparison is there once, for both sexes and every measure", {
  ids <- X$measures$id[X$measures$id != "CombZ"]
  testthat::expect_identical(nrow(X$contrasts), length(ids) * 2L * 4L)
  testthat::expect_false(anyDuplicated(X$contrasts[c("Sex", "id", "comparison")]) > 0)
  testthat::expect_setequal(unique(X$contrasts$comparison), CT_CMP)
  testthat::expect_setequal(unique(X$values$Sex), CT_SEXES)
})

testthat::test_that("the dots are the stored values of every animal and the means are the stored means", {
  for (dom in names(MAINS)) {
    ids <- MAINS[[dom]]; testthat::expect_length(ids, 5L)
    for (s in CT_SEXES) {
      d <- ct_dot_data(X, ids, s); v <- X$values[X$values$id %in% ids & X$values$Sex == s, ]
      testthat::expect_identical(nrow(d$points), nrow(v), info = paste(dom, s))
      k <- match(paste(d$points$Animal, d$points$id), paste(v$Animal, v$id))
      testthat::expect_false(anyNA(k)); testthat::expect_identical(d$points$value, v$value[k])
      testthat::expect_true(all(d$points$Sex == s))
      m <- X$means[X$means$id %in% ids & X$means$Sex == s, ]
      testthat::expect_identical(nrow(d$means), length(ids) * 3L); testthat::expect_identical(d$means$mean, m$mean)
    }
  }
})

testthat::test_that("a bracket is drawn exactly where the stored adjusted p of a group pair is below 0.05", {
  for (dom in names(MAINS)) for (s in CT_SEXES) {
    d <- ct_dot_data(X, MAINS[[dom]], s)
    want <- X$contrasts[X$contrasts$id %in% MAINS[[dom]] & X$contrasts$Sex == s & X$contrasts$comparison %in% CT_CMP[1:3] & X$contrasts$adj_p < .05, ]
    got <- if (nrow(d$brackets)) paste(d$brackets$id, d$brackets$comparison) else character(0)
    testthat::expect_setequal(got, paste(want$id, want$comparison))
  }
})

testthat::test_that("the behaviour heatmap shows the main readouts and every measure with a significant comparison, nothing else", {
  sel <- ct_selected_behaviour(X)
  beh <- X$measures$id[X$measures$domain == "Behaviour" & X$measures$id != "loco_index" & !X$measures$test %in% CT_HAB_TESTS]
  sig <- unique(X$contrasts$id[X$contrasts$id %in% beh & X$contrasts$adj_p < .05])
  testthat::expect_setequal(sel, union(MAINS$Behaviour, sig))
  H <- ct_heatmap_data(X, sel)
  testthat::expect_identical(nrow(H$cells), length(sel) * 8L)
  lim <- X$P$diverging_limits$smd
  testthat::expect_equal(H$cells$fill, pmax(pmin(H$cells$d, lim), -lim))
  testthat::expect_identical(H$cells$significant, !is.na(H$cells$adj_p) & H$cells$adj_p < .05)
})

testthat::test_that("the physiology heatmap shows the main readouts and the significant measures with their stored values", {
  ids <- X$measures$id[X$measures$domain == "Physiology"]; testthat::expect_length(ids, 19L)
  sig <- unique(X$contrasts$id[X$contrasts$id %in% ids & X$contrasts$adj_p < .05])
  sel <- ct_selected_physiology(X); testthat::expect_setequal(sel, union(MAINS$Physiology, sig))
  H <- ct_heatmap_data(X, sel); testthat::expect_identical(nrow(H$cells), length(sel) * 8L)
  k <- match(paste(H$cells$Sex, H$cells$id, H$cells$comparison), paste(X$contrasts$Sex, X$contrasts$id, X$contrasts$comparison))
  testthat::expect_false(anyNA(k)); testthat::expect_identical(H$cells$d, X$contrasts$d[k])
})

testthat::test_that("the habituation panels draw the stored values of all 24 habituation measures and stay out of Extended Data 2", {
  h <- ct_habituation_ids(X); testthat::expect_length(h, 24L)
  testthat::expect_setequal(unique(X$measures$test[X$measures$id %in% h]), CT_HAB_TESTS)
  testthat::expect_true(all(CT_HAB_KEY %in% h)); testthat::expect_false(any(h %in% c(ct_selected_behaviour(X), ct_selected_physiology(X))))
  testthat::expect_false(any(X$measures$main[X$measures$id %in% h]))
  for (s in CT_SEXES) {
    d <- ct_dot_data(X, CT_HAB_KEY, s); v <- X$values[X$values$id %in% CT_HAB_KEY & X$values$Sex == s, ]
    k <- match(paste(d$points$Animal, d$points$id), paste(v$Animal, v$id))
    testthat::expect_identical(nrow(d$points), nrow(v)); testthat::expect_false(anyNA(k)); testthat::expect_identical(d$points$value, v$value[k])
    testthat::expect_identical(nrow(d$means), length(CT_HAB_KEY) * 3L)
    want <- X$contrasts[X$contrasts$id %in% CT_HAB_KEY & X$contrasts$Sex == s & X$contrasts$comparison %in% CT_CMP[1:3] & X$contrasts$adj_p < .05, ]
    testthat::expect_setequal(if (nrow(d$brackets)) paste(d$brackets$id, d$brackets$comparison) else character(0), paste(want$id, want$comparison))
  }
  testthat::expect_false(any(X$values$Batch[X$values$id == "nor_hab_total"] == "B1"))   # batch 1 novel object habituation was never tracked
  H <- ct_heatmap_data(X, h); testthat::expect_identical(nrow(H$cells), 24L * 8L)
  k <- match(paste(H$cells$Sex, H$cells$id, H$cells$comparison), paste(X$contrasts$Sex, X$contrasts$id, X$contrasts$comparison))
  testthat::expect_false(anyNA(k)); testthat::expect_identical(H$cells$d, X$contrasts$d[k])
  testthat::expect_true(all(grepl("habituation", X$contrasts$family[X$contrasts$id %in% h])))
})

testthat::test_that("the locomotion and spread panels restate the stored tables", {
  s <- ct_loco_sessions_data(X)
  testthat::expect_identical(nrow(s), 6L * 2L * length(CT_CMP))
  testthat::expect_false(anyDuplicated(s[c("Session", "Sex", "comparison")]) > 0)
  ix <- s[s$Session == "Locomotion index", ]; testthat::expect_identical(nrow(ix), 2L * length(CT_CMP))
  k <- match(paste(ix$Sex, ix$comparison), paste(X$contrasts$Sex[X$contrasts$id == "loco_index"], X$contrasts$comparison[X$contrasts$id == "loco_index"]))
  testthat::expect_false(anyNA(k)); testthat::expect_identical(ix$d, X$contrasts$d[X$contrasts$id == "loco_index"][k])
  testthat::expect_identical(nrow(X$het), 22L)
  testthat::expect_setequal(unique(X$het$Set), c("Score", "Components", "Test readouts"))
  testthat::expect_identical(sort(unique(X$tails$Condition)), c("CON", "SIS"))
})

testthat::test_that("the batch-by-batch spread panel draws the stored CombZ ratios of every batch, both kinds", {
  testthat::expect_identical(nrow(X$het_both), 11L)
  testthat::expect_setequal(X$het_both$Measure, unique(X$het$Measure))
  testthat::expect_identical(nrow(X$het_batches), 6L * nrow(X$het_both))
  b <- ct_spread_batches_data(X); k <- X$het_batches[X$het_batches$Measure == CT_COMBZ, ]
  testthat::expect_identical(nrow(b), 12L)
  testthat::expect_setequal(as.character(b$Batch), CT_BATCH_ORDER)
  testthat::expect_identical(b$ratio[b$kind == "All animals"], k$`SD ratio SIS / CON, small-sample corrected`)
  testthat::expect_identical(b$ratio[b$kind == "Inside cages"], k$`SD ratio, SIS inside cages, small-sample corrected`)
  testthat::expect_identical(as.character(b$Sex[b$kind == "All animals"]), k$Sex)
  h <- X$het_home; testthat::expect_identical(nrow(h), 3L * nrow(X$het_both))
  testthat::expect_setequal(h$Sex, c("Female", "Male", "Both sexes"))
  testthat::expect_true(all(is.finite(h$`SD ratio, home-cage differences removed (lower bound)`[h$Measure == CT_COMBZ])))
})

testthat::test_that("the validation page draws the stored manual and automated pairs of the same quantity, with the stored r", {
  V <- ct_validation_data(X)
  testthat::expect_setequal(unique(V$points$metric), CT_VAL$metric)
  testthat::expect_false("Open entries vs bouts" %in% V$points$metric)          # a different quantity: not drawn
  testthat::expect_true(all(X$agree$same_quantity[match(CT_VAL$metric, X$agree$metric)]))
  keep <- X$val[X$val$same_quantity & is.finite(X$val$sleap) & is.finite(X$val$boris), ]
  testthat::expect_identical(nrow(V$points), nrow(keep))
  testthat::expect_identical(V$agree$pearson_r, X$agree$pearson_r[match(CT_VAL$metric, X$agree$metric)])
  # 20 batch 1 animals per pair, less the documented exclusions (OQ752 phase 2: its manual record is the phase-1 trial)
  testthat::expect_true(all(V$agree$n + X$agree$n_excluded[match(V$agree$metric, X$agree$metric)] == 20L))
  testthat::expect_setequal(X$agree$metric[X$agree$n_excluded > 0], c("S2 novel", "S2 familiar", "S2 preference"))
  ex <- !is.na(X$val$excluded) & nzchar(X$val$excluded)
  testthat::expect_identical(sort(unique(X$val$Animal[ex])), "OQ752")
  testthat::expect_true(all(is.na(X$val$boris[ex])))
})

testthat::test_that("the automated validation values are the values the tests analyse, and the calibrated pairs are marked", {
  ids <- c(`Closed-arm time` = "epm_closed_time", `Centre time` = "epm_centre_time", `Nose dips` = "epm_nose_dips", `Novel object` = "nor_novel",
           `Familiar object` = "nor_familiar", `Total interaction` = "nor_total", `Discrimination D2` = "nor_d2", `S1 novel` = "soc1_novel",
           `S1 familiar` = "soc1_familiar", `S1 preference` = "soc1_pref", `S2 novel` = "soc2_novel", `S2 familiar` = "soc2_familiar", `S2 preference` = "soc2_pref")
  for (m in names(ids)) {
    v <- X$val[X$val$metric == m, ]; b <- X$values[X$values$id == ids[[m]], ]
    testthat::expect_identical(v$sleap, b$value[match(v$Animal, b$Animal)], info = m)
  }
  cal <- X$agree$metric[X$agree$calibrated_on_these_animals]
  testthat::expect_setequal(cal, c("Nose dips", "Novel object", "Familiar object", "Total interaction", "Discrimination D2"))
  testthat::expect_true(all(X$agree$manual_source[X$agree$assay == "NOR"] == "raw BORIS exports"))
})

testthat::test_that("the contract and the registry name the pinned bundle and this renderer for Extended Data 1 to 3", {
  y <- yaml::read_yaml(repo_path("figures", "contracts", "figure_contract.yml"))$figures
  reg <- utils::read.csv(repo_path("provenance", "publication_registry", "canonical_publication_registry.csv"), colClasses = "character")
  keys <- c("ED_scoring_validation", "ED_conventional_tests", "ED_physiology")
  for (n in 1:3) {
    f <- y[[keys[n]]]; pid <- sprintf("extended_data_%02d", n); r <- reg[reg$publication_id == pid, ]
    testthat::expect_identical(as.character(f$sisanalyzer_bundle_id), X$pin$bundle_id, info = pid)
    testthat::expect_identical(as.character(f$canonical_publication_id), pid)
    testthat::expect_false(isTRUE(f$rendering_repository_computes_statistics))
    testthat::expect_identical(nrow(r), 1L)
    testthat::expect_identical(r$contract_key, keys[n])
    testthat::expect_identical(r$originating_analysis, "SISanalyzer")
    testthat::expect_identical(r$canonical_renderer, "figures/scripts/extended_data_conventional_tests.R")
    testthat::expect_identical(r$panels, paste(vapply(f$panels, function(p) as.character(p$id), ""), collapse = ","))
  }
})

testthat::test_that("the candidate computes no statistic", {
  files <- c(repo_path("R", "conventional_bundle.R"), repo_path("R", "panels", "conventional_tests_panels.R"), repo_path("figures", "scripts", "extended_data_conventional_tests.R"),
             repo_path("R", "olink_bundle.R"), repo_path("R", "panels", "olink_panels.R"))
  code <- unlist(lapply(files, function(f) { x <- readLines(f, warn = FALSE); x <- gsub('"(\\\\.|[^"\\\\])*"', '""', x, perl = TRUE); sub("#.*$", "", x) }))
  for (pat in c("(^|[^A-Za-z0-9._])lm\\(", "emmeans", "p\\.adjust", "t\\.test", "cor\\.test", "(^|[^A-Za-z0-9._])cor\\(", "anova\\(", "(^|[^A-Za-z0-9._])sd\\(",
                "(^|[^A-Za-z0-9._])var\\(", "quantile\\(", "(^|[^A-Za-z0-9._])mean\\(", "geom_smooth"))
    testthat::expect_false(any(grepl(pat, code, perl = TRUE)), info = pat)
})
