context("ANCOVA -- Verification project")

# does not test
# - descriptives table/plot & Q-Q plot & raincloud plot (uses same code as ANOVA)
# - if analysis handles too few observations

## Testing standard ----

options <- initClassicalAnovaOptions("Ancova")

options$dependent <- "Happiness"
options$fixedFactors <- "Dose"
options$fixedFactors.types <- "nominal"
options$covariates <- "Puppy_love"
options$modelTerms <- list(
  list(components = "Dose"),
  list(components = "Puppy_love")
)

options$contrasts <- list(
  list(contrast = "simple", variable = "Dose")
)

results <- jaspTools::runAnalysis("Ancova", "Puppy Love.csv", options)

# https://jasp-stats.github.io/jasp-verification-project/anova.html#ancova
test_that("Main table results match R, SPSS, SAS and MiniTab 1", {
  # main table
  resultTable <- results$result$anovaContainer$collection$anovaContainer_anovaTable

  jaspTools::expect_snapshot_table(resultTable, "ancova")
})

# https://jasp-stats.github.io/jasp-verification-project/anova.html#ancova
test_that("Contrast table results match R, SPSS, SAS and MiniTab 1", {
  contrastContainer <- results$results$anovaContainer$collection$anovaContainer_contrastContainer$collection
  contrastContainer2 <- contrastContainer$anovaContainer_contrastContainer_simpleContrast_Dose$collection
  resultTable <- contrastContainer2$anovaContainer_contrastContainer_simpleContrast_Dose_contrastTable

  jaspTools::expect_snapshot_table(resultTable, "contrast-table-results-match-r-spss-sas-and-mini-tab-1")
})
