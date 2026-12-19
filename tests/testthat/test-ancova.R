context("ANCOVA")

# does not test
# - descriptives table/plot & Q-Q plot & bar plot & raincloud plot (uses same code as ANOVA)
# - if analysis handles too few observations

# Main results ----
test_that("Main table results match", {
  options <- initClassicalAnovaOptions("Ancova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facFive"
  options$fixedFactors.types <- "nominal"
  options$covariates <- "contGamma"
  options$wlsWeights <- "facFifty"
  options$wlsWeights.types <- "scale"
  options$modelTerms <- list(
    list(components="facFive"),
    list(components="contGamma")
  )
  options$effectSizeEstimates <- TRUE
  options$effectSizeEtaSquared <- TRUE
  options$effectSizeOmegaSquared <- TRUE
  options$effectSizePartialEtaSquared <- TRUE
  options$vovkSellke <- TRUE


  for (type in c("type1", "type2", "type3")) {
    options$sumOfSquares <- type
    results <- jaspTools::runAnalysis("Ancova", "test.csv", options)
    table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
    jaspTools::expect_snapshot_table(table, paste0("sum-of-squares-", tolower(type)))
  }
})

test_that("Main table results match for three-way ANOVA", {
  options <- initClassicalAnovaOptions("Ancova")
  options$dependent <- "contNormal"
  options$fixedFactors <- c("facFive", "contBinom", "facGender")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$modelTerms <- list(
    list(components="facFive"),
    list(components="contBinom"),
    list(components="facGender"),
    list(components="contGamma"),
    list(components=c("facFive", "contBinom")),
    list(components=c("facFive", "facGender")),
    list(components=c("contBinom", "facGender")),
    list(components=c("facFive", "contBinom", "facGender"))
  )
  options$covariates <- "contGamma"
  options$effectSizeEstimates <- TRUE
  options$effectSizeEtaSquared <- TRUE
  options$effectSizeOmegaSquared <- TRUE
  options$effectSizePartialEtaSquared <- TRUE
  options$sumOfSquares <- "type3"

  results <- jaspTools::runAnalysis("Ancova", "test.csv", options)
  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "three-way-anova")

})

# Additional results ----
test_that("Homogeneity of Variances table results match", {
  options <- initClassicalAnovaOptions("Ancova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facExperim"
  options$fixedFactors.types <- "nominal"
  options$covariates <- "contGamma"
  options$modelTerms <- list(
    list(components="facExperim"),
    list(components="contGamma")
  )
  options$homogeneityTests <- TRUE
  options$vovkSellke <- TRUE
  results <- jaspTools::runAnalysis("Ancova", "test.csv", options)
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_leveneTable"]]
  jaspTools::expect_snapshot_table(table, "homogeneity-of-variances")
})

# Contrasts verified with SPSS
# should we put this in verification project???
test_that("Contrasts table results match", {
  options <- initClassicalAnovaOptions("Ancova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facFive"
  options$fixedFactors.types <- "nominal"
  options$covariates <- "contGamma"
  options$modelTerms <- list(
    list(components="facFive"),
    list(components="contGamma")
  )
  options$contrastCi <- TRUE

  contrasts <- c("deviation", "simple", "difference", "Helmert", "repeated", "polynomial")
  for (contrast in contrasts) {
    options$contrasts <- list(list(contrast=contrast, variable="facFive"))
    results <- jaspTools::runAnalysis("Ancova", "test.csv", options)
    # table <- results[["results"]][["contrasts"]][["collection"]][[1]][["data"]]
    table <- results[["results"]]$anovaContainer$collection$anovaContainer_contrastContainer$collection[[1]]$collection[[1]]
    jaspTools::expect_snapshot_table(table, paste0("contrast-", tolower(contrast)))
  }
})

test_that("Post Hoc table results match", {
  options <- initClassicalAnovaOptions("Ancova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facExperim"
  options$fixedFactors.types <- "nominal"
  options$covariates <- "contGamma"
  options$modelTerms <- list(
    list(components="facExperim"),
    list(components="contGamma")
  )
  options$postHocTerms                  <- list("facExperim")
  options$postHocTypeStandard           <- TRUE
  options$postHocTypeStandardEffectSize <- TRUE
  options$postHocCorrectionBonferroni   <- TRUE
  options$postHocCorrectionHolm         <- TRUE
  options$postHocCorrectionScheffe      <- TRUE
  options$postHocCorrectionTukey        <- TRUE
  options$postHocCorrectionSidak        <- TRUE
  options$postHocCi                     <- TRUE
  results <- jaspTools::runAnalysis("Ancova", "test.csv", options)
  table <- results$results$anovaContainer$collection$anovaContainer_postHocContainer$collection$anovaContainer_postHocContainer_postHocStandardContainer$collection[[1]]
  jaspTools::expect_snapshot_table(table, "post-hoc")
})

test_that("Marginal Means table results match", {
  options <- initClassicalAnovaOptions("Ancova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facExperim"
  options$fixedFactors.types <- "nominal"
  options$covariates <- "contGamma"
  options$modelTerms <- list(
    list(components="facExperim"),
    list(components="contGamma")
  )
  options$marginalMeanComparedToZero <- TRUE
  options$marginalMeanTerms <- "facExperim"


  for (adjustment in c("none", "bonferroni", "sidak")) {
    options$marginalMeanCiCorrection <- adjustment
    results <- jaspTools::runAnalysis("Ancova", "test.csv", options)
    table <- results[["results"]]$anovaContainer$collection$anovaContainer_marginalMeansContainer$collection[[1]]
    jaspTools::expect_snapshot_table(table, paste0("marginal-means-interval-", tolower(adjustment)))
  }
})

test_that("Simple Main Effects table results match", {
  options <- initClassicalAnovaOptions("Ancova")
  options$dependent <- "contNormal"
  options$fixedFactors <- c( "facFive", "facExperim")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$covariates <- "contGamma"
  options$modelTerms <- list(
    list(components="facExperim"),
    list(components="facFive"),
    list(components="contGamma")
  )
  options$simpleMainEffectFactor             <- "facExperim"
  options$simpleMainEffectModeratorFactorOne <- "facFive"
  options$simpleMainEffectModeratorFactorTwo <- ""
  options$homogeneityTests <- TRUE
  options$sumOfSquares <- "type1"
  options$vovkSellke <- TRUE
  options$simpleEffectSizeEstimates <- TRUE
  options$simpleEffectSizePartialEtaSquared <- TRUE
  options$simpleEffectSizePartialOmegaSquared <- TRUE
  options$simpleEffectSizeCi <- TRUE
  results <- jaspTools::runAnalysis("Ancova", "debug.csv", options)
  # table <- results[["results"]][["simpleEffects"]][["data"]]
  snapshotTableNode <- results$results$anovaContainer$collection$anovaContainer_simpleEffectsContainer$collection$anovaContainer_simpleEffectsContainer_simpleEffectsTable
  table <- snapshotTableNode$data
  jaspTools::expect_snapshot_table(snapshotTableNode, "simple-main-effects")
})

# Error handling ----
test_that("Analysis handles errors", {

  # Same as ANOVA

 options <- initClassicalAnovaOptions("Ancova")
 options$dependent <- "contNormal"
 options$covariates <- "contInf"
 options$fixedFactors <- "contBinom"
 options$fixedFactors.types <- "nominal"
 options$modelTerms <- list(list(components="contBinom"))
 results <- jaspTools::runAnalysis("Ancova", testDataWithInf(), options)
 expect_identical(results[["results"]][["errorMessage"]],
                  "The following problem(s) occurred while running the analysis:<ul><li>Infinity found in contInf</li></ul>",
                  label="Inf covariate check")

})

# Ordinal Restrictions ----
# this test also tests anova restrictions
options <- initClassicalAnovaOptions("Ancova")
options$contrasts <- list(list(contrast = "none", variable = "contBinom"))
options$covariates <- "contcor1"
options$customContrasts <- list()
options$dependent <- "contNormal"
options$fixedFactors <- "contBinom"
options$fixedFactors.types <- "nominal"
options$modelTerms <- list(list(components = "contBinom"), list(components = "contcor1"))
options$rainCloudHorizontalAxis <- ""
options$rainCloudHorizontalDisplay <- FALSE
options$rainCloudYAxisLabel <- ""
options$rainCloudSeparatePlots <- ""
options$restrictedBootstrap <- TRUE
options$restrictedBootstrapCiLevel <- 0.95
options$restrictedBootstrapSamples <- 100
options$restrictedInterceptInclusion <- TRUE
options$restrictedAvailableCoefficients <- TRUE
options$restrictedInformedHypothesisTestForAllModels <- TRUE
options$restrictedMarginalMeanForAllModels <- TRUE
options$restrictedModelSummaryForAllModels <- TRUE
options$restrictedModelComparison <- "unconstrained"
options$restrictedModelComparisonCoefficients <- TRUE
options$restrictedModelComparisonCoefficientsHighlight <- TRUE
options$restrictedModelComparisonMatrix <- TRUE
options$restrictedModelComparisonReference <- "Model 2"
options$restrictedModelComparisonWeights <- TRUE
options$restrictedMarginalMeanTerms <- list(list(variable = "contBinom"))
options$restrictedModels <- list(list(informedHypothesisTest = TRUE, marginalMean = TRUE,
                                      name = "Model 1", summary = TRUE, syntax = ".Intercept. == 0"),
                                 list(informedHypothesisTest = TRUE, marginalMean = TRUE,
                                      name = "Model 2", summary = TRUE, syntax = ".Intercept. > 0"),
                                 list(informedHypothesisTest = TRUE, marginalMean = TRUE,
                                      name = "Model 3", summary = TRUE, syntax = ".Intercept. == 0\ncontBinom1 > 0"))
options$restrictedHeterogeneityCorrection <- "none"
set.seed(1)
results <- jaspTools::runAnalysis("Ancova", "test.csv", options)


## Models with equality restrictions only ----
test_that("Ordinal restrictions: Informative Hypothesis Tests table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_ihtTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-informative-hypothesis-tests")
})

test_that("Ordinal restrictions: Marginal means table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_marginalMeansContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_marginalMeansContainer_contBinom"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-marginal-means")
})

test_that("Ordinal restrictions: Coefficients table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-coefficients")
})

test_that("Ordinal restrictions: Restriction Matrix table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer_restrictionMatrix"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-restriction-matrix")
})

## Models with in-equality restrictions only ----
test_that("Ordinal restrictions: Informative Hypothesis Tests table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_ihtTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-informative-hypothesis-tests-2")
})

test_that("Ordinal restrictions: Marginal means table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_marginalMeansContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_marginalMeansContainer_contBinom"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-marginal-means-2")
})

test_that("Ordinal restrictions: Coefficients table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_modelSummaryContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-coefficients-2")
})

test_that("Ordinal restrictions: Restriction Matrix table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_modelSummaryContainer_restrictionMatrix"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-restriction-matrix-2")
})

## Models with in-equality and equality restrictions ----
test_that("Ordinal restrictions: Informative Hypothesis Tests table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3_ihtTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-informative-hypothesis-tests-3")
})

test_that("Ordinal restrictions: Marginal means table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3_marginalMeansContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3_marginalMeansContainer_contBinom"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-marginal-means-3")
})

test_that("Ordinal restrictions: Coefficients table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3_modelSummaryContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-coefficients-3")
})

test_that("Ordinal restrictions: Restriction Matrix table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 3_modelSummaryContainer_restrictionMatrix"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-restriction-matrix-3")
})

## Model comparison ----
test_that("Ordinal restrictions: Coefficients Comparison table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_modelComparison"]][["collection"]][["anovaContainer_ordinalRestrictions_modelComparison_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-coefficients-comparison")
})

test_that("Ordinal restrictions: Relative GORIC-Weights table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_modelComparison"]][["collection"]][["anovaContainer_ordinalRestrictions_modelComparison_comparisonMatrix"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-relative-goric-weights")
})

test_that("Ordinal restrictions: Model Comparison Table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_modelComparison"]][["collection"]][["anovaContainer_ordinalRestrictions_modelComparison_comparisonTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-model-comparison")
})


## see https://restriktor.org/tutorial/example2.html for comparison ----
options <- initClassicalAnovaOptions("Ancova")
options$contrasts <- list(list(contrast = "none", variable = "Group"))
options$covariates <- "Age"
options$customContrasts <- list()
options$dependent <- "Anger"
options$fixedFactors <- "Group"
options$fixedFactors.types <- "nominal"
options$modelTerms <- list(list(components = "Group"), list(components = "Age"))
options$rainCloudHorizontalAxis <- ""
options$rainCloudHorizontalDisplay <- FALSE
options$rainCloudYAxisLabel <- ""
options$rainCloudSeparatePlots <- ""
options$restrictedBootstrap <- FALSE
options$restrictedBootstrapCiLevel <- 0.95
options$restrictedBootstrapSamples <- 1000
options$restrictedInterceptInclusion <- FALSE
options$restrictedAvailableCoefficients <- FALSE
options$restrictedInformedHypothesisTestForAllModels <- FALSE
options$restrictedMarginalMeanForAllModels <- FALSE
options$restrictedModelSummaryForAllModels <- FALSE
options$restrictedModelComparison <- "none"
options$restrictedModelComparisonCoefficients <- FALSE
options$restrictedModelComparisonCoefficientsHighlight <- TRUE
options$restrictedModelComparisonMatrix <- FALSE
options$restrictedModelComparisonReference <- "Model 1"
options$restrictedModelComparisonWeights <- FALSE
options$restrictedMarginalMeanTerms <- list(list(variable = "Group"))
options$restrictedModels <- list(list(informedHypothesisTest = FALSE, marginalMean = TRUE,
                                      name = "Model 1", summary = FALSE, syntax = "GroupNo < GroupPhysical\nGroupPhysical  == GroupBehavioral\nGroupBehavioral < GroupBoth"))
options$restrictedHeterogeneityCorrection <- "none"
set.seed(1)
results <- jaspTools::runAnalysis("Ancova", "AngerManagement.csv", options)

test_that("Ordinal restrictions: Adjuested marginal means results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_marginalMeansContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_marginalMeansContainer_Group"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-adjuested-marginal-means")
})

test_that("Factor-covariate independence check handles single/multiple covariates, missing covariates, and perfect fits", {
  df <- jaspTools:::loadCorrectDataset("test.csv")
  dfc <- stats::na.omit(df[, c("contNormal", "facExperim", "contGamma")])
  dfc$facExperim <- droplevels(factor(dfc$facExperim))
  ref1 <- summary(stats::aov(contGamma ~ facExperim, data = dfc))[[1L]]

  options <- initClassicalAnovaOptions("Ancova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facExperim"
  options$fixedFactors.types <- "nominal"
  options$covariates <- "contGamma"
  options$modelTerms <- list(
    list(components = "facExperim"),
    list(components = "contGamma")
  )
  options$factorCovariateIndependenceCheck <- TRUE
  options$vovkSellke <- TRUE

  res <- jaspTools::runAnalysis("Ancova", "test.csv", options)
  tbl <- res[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_factorCovariateIndependenceTable"]]
  expect_identical(tbl[["title"]], "Test for Factor-Covariate Independence")
  expect_length(tbl[["data"]], 1L)
  expect_identical(tbl[["data"]][[1L]][["covariate"]], "contGamma")
  expect_equal(tbl[["data"]][[1L]][["F"]], ref1[["F value"]][1L], tolerance = 1e-6)
  expect_equal(tbl[["data"]][[1L]][["df1"]], ref1[["Df"]][1L])
  expect_equal(tbl[["data"]][[1L]][["df2"]], ref1[["Df"]][2L])
  expect_equal(tbl[["data"]][[1L]][["p"]], ref1[["Pr(>F)"]][1L], tolerance = 1e-6)
  expect_equal(tbl[["data"]][[1L]][["vovkSellke"]], jaspBase::VovkSellkeMPR(ref1[["Pr(>F)"]][1L]), tolerance = 1e-6)

  # Multiple fixed factors and multiple covariates
  dfc2 <- stats::na.omit(df[, c("contNormal", "facExperim", "facGender", "contGamma", "contcor1")])
  dfc2$facExperim <- droplevels(factor(dfc2$facExperim))
  dfc2$facGender <- droplevels(factor(dfc2$facGender))
  ref2a <- summary(stats::aov(contGamma ~ facExperim:facGender, data = dfc2))[[1L]]
  ref2b <- summary(stats::aov(contcor1 ~ facExperim:facGender, data = dfc2))[[1L]]

  opts2 <- initClassicalAnovaOptions("Ancova")
  opts2$dependent <- "contNormal"
  opts2$fixedFactors <- c("facExperim", "facGender")
  opts2$fixedFactors.types <- c("nominal", "nominal")
  opts2$covariates <- c("contGamma", "contcor1")
  opts2$modelTerms <- list(
    list(components = "facExperim"),
    list(components = "facGender"),
    list(components = "contGamma"),
    list(components = "contcor1")
  )
  opts2$factorCovariateIndependenceCheck <- TRUE

  res2 <- jaspTools::runAnalysis("Ancova", "test.csv", opts2)
  tbl2 <- res2[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_factorCovariateIndependenceTable"]]
  expect_length(tbl2[["data"]], 2L)
  expect_equal(tbl2[["data"]][[1L]][["F"]], ref2a[["F value"]][1L], tolerance = 1e-6)
  expect_equal(tbl2[["data"]][[2L]][["F"]], ref2b[["F value"]][1L], tolerance = 1e-6)
  expect_true(any(grepl("combinations of fixed factors", vapply(tbl2[["footnotes"]], `[[`, character(1), "text"))))

  # No covariates specified
  opts3 <- initClassicalAnovaOptions("Ancova")
  opts3$dependent <- "contNormal"
  opts3$fixedFactors <- "facExperim"
  opts3$fixedFactors.types <- "nominal"
  opts3$modelTerms <- list(list(components = "facExperim"))
  opts3$factorCovariateIndependenceCheck <- TRUE
  res3 <- jaspTools::runAnalysis("Ancova", "test.csv", opts3)
  tbl3 <- res3[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_factorCovariateIndependenceTable"]]
  expect_true(nzchar(tbl3[["error"]][["errorMessage"]]))

  # Perfect fit covariate (constant within each f1:f2 cell, non-collinear with additive model f1 + f2)
  set.seed(1)
  dp <- data.frame(
    y = rnorm(40),
    f1 = factor(rep(c("A", "B"), each = 20)),
    f2 = factor(rep(c("X", "Y", "X", "Y"), each = 10)),
    cov = rep(c(1, 2, 3, 10), each = 10)
  )
  opts4 <- initClassicalAnovaOptions("Ancova")
  opts4$dependent <- "y"
  opts4$fixedFactors <- c("f1", "f2")
  opts4$fixedFactors.types <- c("nominal", "nominal")
  opts4$covariates <- "cov"
  opts4$modelTerms <- list(list(components = "f1"), list(components = "f2"), list(components = "cov"))
  opts4$factorCovariateIndependenceCheck <- TRUE
  res4 <- jaspTools::runAnalysis("Ancova", dp, opts4)
  tbl4 <- res4[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_factorCovariateIndependenceTable"]]
  expect_true(any(grepl("essentially perfect fit", vapply(tbl4[["footnotes"]], `[[`, character(1), "text"))))
})
