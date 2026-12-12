context("Repeated Measures ANOVA -- Verification project")

# Does not test:
#    - type I and type II sum of squares
#    - Contrasts apart from 'repeated'


opts <- options()
on.exit(options(opts))
options(list(
  afex.type = 3,
  afex.set_data_arg = FALSE,
  afex.check_contrasts = TRUE,
  afex.method_mixed = "KR",
  afex.return_aov = "afex_aov",
  afex.es_aov = "ges",
  afex.correction_aov = "GG",
  afex.factorize = TRUE,
  afex.lmer_function = "lmerTest",
  afex.sig_symbols = c(" +", " *", " **", " ***"),
  afex.emmeans_model = c("univariate"),
  afex.include_aov = TRUE
))

## Testing standard RM ANOVA

options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")

options$repeatedMeasuresFactors <- list(
  list(name = "RMFactor1", levels = c("control", "experimental"))
)

options$repeatedMeasuresCells <- c("A2.control.", "A1.experimental.")

options$withinModelTerms <- list(
  list(components = "RMFactor1")
)

results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                                  dataset = "Ranova.csv",
                                  options = options)

# https://jasp-stats.github.io/jasp-verification-project/anova.html#one-way-repeated-measures-anova
test_that("Main results match R, SPSS, SAS, MiniTab", {
  # Main table
  resultTable <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_withinAnovaTable

  jaspTools::expect_snapshot_table(resultTable, "main-results-match-r-spss-sas-mini-tab")
})

# https://jasp-stats.github.io/jasp-verification-project/anova.html#one-way-repeated-measures-anova
test_that("Between effects results match R, SPSS, SAS, MiniTab", {
  # Between effects table
  resultTable <- results$results$rmAnovaContainer$collection$rmAnovaContainer_betweenTable

  jaspTools::expect_snapshot_table(resultTable, "between-effects-results-match-r-spss-sas-mini-tab")
})


## Testing Friedman ----

options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")

options$repeatedMeasuresFactors <- list(
  list(name = "RMFactor1", levels = c("treatment1", "treatment2", "treatment3", "treatment4"))
)

options$repeatedMeasuresCells <- c("Treatment.I", "Treatment.II", "Treatment.III", "Treatment.IV")

options$withinModelTerms <- list(
  list(components = "RMFactor1")
)

options$friedmanWithinFactor <- "RMFactor1"

results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                                  dataset = "Friedman.csv",
                                  options = options)



# https://jasp-stats.github.io/jasp-verification-project/anova.html#friedman-test
test_that("Main results match R, SPSS, SAS, MiniTab 2", {
  # Main table
  resultTable <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_withinAnovaTable

  jaspTools::expect_snapshot_table(resultTable, "main-results-match-r-spss-sas-mini-tab-2")
})

# https://jasp-stats.github.io/jasp-verification-project/anova.html#friedman-test
test_that("Between effects results match R, SPSS, SAS, MiniTab 2", {
  # Between effects table
  resultTable <- results$results$rmAnovaContainer$collection$rmAnovaContainer_betweenTable

  jaspTools::expect_snapshot_table(resultTable, "between-effects-results-match-r-spss-sas-mini-tab-2")
})

# https://jasp-stats.github.io/jasp-verification-project/anova.html#friedman-test
test_that("Friedman results match R, SPSS, SAS, MiniTab 2", {
  # Nonparametric Friedman
  resultContainer <- results$results$rmAnovaContainer$collection$rmAnovaContainer_nonparametricContainer$collection
  resultTable <- resultContainer$rmAnovaContainer_nonparametricContainer_friedmanTable

  jaspTools::expect_snapshot_table(resultTable, "friedman-results-match-r-spss-sas-mini-tab-2")
})
