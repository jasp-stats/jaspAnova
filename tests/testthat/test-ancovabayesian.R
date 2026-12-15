context("Bayesian ANCOVA")

# does not test
# - descriptives table (code from regular ANOVA)
# - descriptives plot (code from regular ANOVA)
# - bar plot (code from regular ANOVA)
# - raincloud plot (code is from regular ANOVA)
# - bftype (01, 10)


test_that("Main table results match", {
  set.seed(0)
  options <- initOpts("AncovaBayesian")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facGender"
  options$fixedFactors.types <- "nominal"
  options$randomFactors <- "facFive"
  options$randomFactors.types <- "nominal"
  options$covariates <- "contGamma"
  options$cauchyPriorScaleCovariates <- 0.3
  options$cauchyPriorScaleRandomEffects <- 1.2
  options$modelTerms <- list(
    list(components="facGender", isNuisance=FALSE),
    list(components="facFive", isNuisance=TRUE),
    list(components="contGamma", isNuisance=FALSE)
  )


  for (order in c("nullModelTop", "bestModelTop")) {
    options$bayesFactorOrder <- order
    results <- jaspTools::runAnalysis("AncovaBayesian", "test.csv", options)
    jaspTools::expect_snapshot_table(results[["results"]][["tableModelComparison"]], paste0("model-comparison-", tolower(order)))
  }
})

test_that("Effects table results match", {
  set.seed(0)
  options <- initOpts("AncovaBayesian")
  options$dependent <- "contNormal"
  options$covariates <- "contGamma"
  options$fixedFactors <- "contBinom"
  options$fixedFactors.types <- "nominal"
  options$effects <- TRUE
  options$modelTerms <- list(
    list(components="contGamma", isNuisance=FALSE),
    list(components="contBinom", isNuisance=FALSE),
    list(components=c("contGamma", "contBinom"), isNuisance=FALSE)
  )


  for (effectsType in c("allModels", "matchedModels")) {
    options$effectsType <- effectsType
    results <- jaspTools::runAnalysis("AncovaBayesian", "test.csv", options)
    jaspTools::expect_snapshot_table(results[["results"]][["tableEffects"]], paste0("effects-", tolower(effectsType)))
  }
})

test_that("Post-hoc Comparisons table results match", {
  options <- jaspTools::analysisOptions("AncovaBayesian")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facFive"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(
    list(components="facFive", isNuisance=FALSE)
  )
  options$postHocNullControl <- TRUE
  options$postHocTerms <- "facFive"
  options <- addCommonQMLoptions(options)

  results <- jaspTools::runAnalysis("AncovaBayesian", "test.csv", options)
  snapshotTableNode <- results[["results"]][["collectionPosthoc"]][["collection"]][["collectionPosthoc_postHoc_facFive"]]
  table <- snapshotTableNode[["data"]]
  # The reported integration error differed by up to 2.1e-8 relative across platforms.
  jaspTools::expect_snapshot_table(snapshotTableNode, "post-hoc-comparisons",
                                  columns = list("error %" = list(rtol = 2.5e-8)))
})

test_that("Analysis handles errors", {
  # NOTE: only errors that are not handled in test-anovabayesian are tested
  options <- initOpts("AncovaBayesian")

  options$dependent <- "contNormal"
  options$fixedFactors <- list()
  options$covariates <- "contInf"
  options$modelTerms <- list(list(components="contInf", isNuisance=FALSE))
  results <- jaspTools::runAnalysis("AncovaBayesian", testDataWithInf(), options)
  expect_true(results[["results"]][["error"]], label="Inf covariate check")

  options$covariates <- c("debEqual1", "debEqual2")
  options$modelTerms <- list(list(components="debEqual1", isNuisance=FALSE),
                             list(components="debEqual2", isNuisance=FALSE))
  results <- jaspTools::runAnalysis("AncovaBayesian", "test.csv", options)
  expect_true(results[["results"]][["error"]], label = "Identical covariates check")
})


options <- initOpts("AncovaBayesian")
options$covariates <- "contcor1"
options$dependent <- "contNormal"
options$fixedFactors <- "facGender"
options$fixedFactors.types <- "nominal"
options$modelTerms <- list(list(components = "facGender", isNuisance = FALSE), list(components = "contcor1", isNuisance = FALSE))
options$descriptivePlotCi <- TRUE
options$descriptivePlotHorizontalAxis <- "contcor1"
options$descriptivePlotSeparateLines <- "facGender"
options$singleModelTerms <- list(list(components = "facGender"), list(components = "contcor1"))
set.seed(1)
results <- jaspTools::runAnalysis("AncovaBayesian", "debug.csv", options)


test_that("contcor1 - contNormal plot matches", {
  plotName <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["descriptivesContainer_containerDescriptivesPlots_contcor1 - contNormal"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "contcor1-contnormal")
})

test_that("Model Comparison table results match", {
  table <- results[["results"]][["tableModelComparison"]]
  jaspTools::expect_snapshot_table(table, "model-comparison")
})

# test whether sampling parameters with interactions effects works
options <- initOpts("AncovaBayesian")
options$covariates <- "contcor1"
options$dependent <- "contcor2"
options$fixedFactors <- "facGender"
options$fixedFactors.types <- "nominal"
options$modelTerms <- list(
  list(components = "contcor1", isNuisance = FALSE),
  list(components = "facGender", isNuisance = FALSE),
  list(components = c("facGender", "contcor1"), isNuisance = FALSE)
)
options$posteriorEstimates <- TRUE
options$singleModelTerms <- list(list(components = "contcor1"), list(components = "facGender"))
set.seed(1)
results <- jaspTools::runAnalysis("AncovaBayesian", "test.csv", options)

test_that("Model Comparison table results with interactions match", {
	table <- results[["results"]][["tableModelComparison"]]
	jaspTools::expect_snapshot_table(table, "model-comparison-table-results-with-interactions")
})

test_that("Model Averaged Posterior Summary table results with interactions match", {
	table <- results[["results"]][["tablePosteriorEstimates"]]
	jaspTools::expect_snapshot_table(table, "model-averaged-posterior-summary-table-results-with-interactions")
})
