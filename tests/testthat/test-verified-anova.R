context("ANOVA -- Verification project")

# does not test
# - if analysis handles too few observations

# https://jasp-stats.github.io/jasp-verification-project/anova.html#one-way-independent-anova
test_that("Main table results match R, SPSS, SAS and MiniTab", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "Score"
  options$fixedFactors <- "Group"
  options$fixedFactors.types <- "nominal"

  options$modelTerms <- list(
    list(components="Group")
  )

  result <- jaspTools::runAnalysis("Anova", "ANOVA.csv", options)

  # Main table
  resultTable <- result$results$anovaContainer$collection$anovaContainer_anovaTable

  jaspTools::expect_snapshot_table(resultTable, "anova")
})

# https://jasp-stats.github.io/jasp-verification-project/anova.html#factorial-independent-anova
test_that("Main table results match  R, SPSS, SAS and MiniTab 2-factor", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "Score"
  options$fixedFactors <- c("Norms", "Standing")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))

  options$modelTerms <- list(
    list(components="Norms"),
    list(components="Standing"),
    list(components=c("Norms", "Standing"))
  )

  result <- jaspTools::runAnalysis("Anova", "FIanova.csv", options)

  #  Main table
  snapshotTableNode <- result$results$anovaContainer$collection$anovaContainer_anovaTable
  resultTable <- snapshotTableNode$data

  jaspTools::expect_snapshot_table(snapshotTableNode, "anova-2")
})

## Testing Kruskal-Wallis

options <- initClassicalAnovaOptions("Anova")
options$dependent <- "Score"
options$fixedFactors <- "Treatment"
options$fixedFactors.types <- "nominal"
options$kruskalWallisFactors <- "Treatment"

options$modelTerms <- list(
  list(components="Treatment")
)

result <- jaspTools::runAnalysis("Anova", "KWanova.csv", options)

# https://jasp-stats.github.io/jasp-verification-project/anova.html#kruskal-wallis-anova
test_that("Main results match  R, SPSS, SAS and MiniTab 2", {
  #  Main table
  resultTable <- result$results$anovaContainer$collection$anovaContainer_anovaTable

  jaspTools::expect_snapshot_table(resultTable, "main-results-match-r-spss-sas-and-mini-tab-2")
})

test_that("Kruskal-Wallis results match  R, SPSS, SAS and MiniTab", {
  #  Kruskal-Wallis
  kruskalContainer <- result$results$anovaContainer$collection$anovaContainer_kruskalContainer$collection
  resultTable <- kruskalContainer$anovaContainer_kruskalContainer_kruskalTable

  jaspTools::expect_snapshot_table(resultTable, "kruskal-wallis-results-match-r-spss-sas-and-mini-tab")
})
