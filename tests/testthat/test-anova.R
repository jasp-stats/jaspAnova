context("ANOVA")

# does not test
# - if analysis handles too few observations

# Main results ----
test_that("Main table results match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- c("facFive", "contBinom")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$wlsWeights <- "facFifty"
  options$wlsWeights.types <- "scale"
  options$modelTerms <- list(
    list(components="facFive"),
    list(components="contBinom"),
    list(components=c("facFive", "contBinom"))
  )
  options$contrasts <- list(
    list(contrast="none", variable="facFive"),
    list(contrast="none", variable="contBinom")
  )
  options$effectSizeEstimates <- TRUE
  options$effectSizeEtaSquared <- TRUE
  options$effectSizeOmegaSquared <- TRUE
  options$effectSizePartialEtaSquared <- TRUE
  options$vovkSellke <- TRUE


  for (type in c("type1", "type2", "type3")) {
    options$sumOfSquares <- type
    results <- jaspTools::runAnalysis("Anova", "test.csv", options)
    table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
    jaspTools::expect_snapshot_table(table, paste0("sum-of-squares-", tolower(type)))
  }
})

# Additional results ----
test_that("Homogeneity of Variances table results match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facExperim"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="facExperim"))
  options$homogeneityTests <- TRUE
  options$vovkSellke <- TRUE
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_leveneTable"]]
  jaspTools::expect_snapshot_table(table, "homogeneity-of-variances")
})

# Contrasts verified with SPSS
# should we put this in verification project???
test_that("Contrasts table results match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facFive"
  options$fixedFactors.types <- "nominal"
  options$contrastCi <- TRUE
  options$modelTerms <- list(list(components="facFive"))


  contrasts <- c("deviation", "simple", "difference", "Helmert", "repeated", "polynomial")
  for (contrast in contrasts) {
    options$contrasts <- list(list(contrast=contrast, variable="facFive"))
    results <- jaspTools::runAnalysis("Anova", "test.csv", options)
    table <- results[["results"]]$anovaContainer$collection$anovaContainer_contrastContainer$collection[[1]]$collection[[1]]
    # table <- results[["results"]][["contrasts"]][["collection"]][[1]][["data"]]
    jaspTools::expect_snapshot_table(table, paste0("contrast-", tolower(contrast)))
  }
})

# https://github.com/jasp-stats/jasp-issues/issues/4488
test_that("Custom contrast Cohen's d is invariant to the scale of the weights", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facFive"
  options$modelTerms <- list(list(components = "facFive"))
  options$contrastCi <- TRUE
  options$contrastEffectSize <- TRUE
  options$contrasts <- list(list(contrast = "custom", variable = "facFive"))

  # two weightings of the same hypothesis, the second exactly half the first
  levelNames <- as.character(1:5)
  options$customContrasts <- list(list(
    value = "facFive",
    values = list(
      list(isContrast = FALSE, levels = levelNames, name = "facFive",    values = levelNames),
      list(isContrast = TRUE,  levels = levelNames, name = "Contrast 1", values = c(1, 0, 1, -2, 0)),
      list(isContrast = TRUE,  levels = levelNames, name = "Contrast 2", values = c(0.5, 0, 0.5, -1, 0))
    )))

  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  collection <- results[["results"]]$anovaContainer$collection$anovaContainer_contrastContainer$collection[[1]]$collection
  table <- collection[[grep("contrastTable", names(collection))]]$data

  # the estimate stays on the scale the user specified, the standardized effect size does not
  expect_equal(table[[1]][["estimate"]], 2 * table[[2]][["estimate"]])
  expect_equal(table[[1]][["t.ratio"]],  table[[2]][["t.ratio"]])
  for (column in c("cohenD", "cohenD_LowerCI", "cohenD_UpperCI"))
    expect_equal(table[[1]][[column]], table[[2]][[column]], label = column)

  expect_equal(unname(unlist(table[[1]][c("cohenD", "cohenD_LowerCI", "cohenD_UpperCI")])), tolerance = 1e-6,
               c(0.245812978460509, -0.298104627927848, 0.789730668164067))
})

test_that("Post Hoc table results match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "contBinom"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="contBinom"))
  options$postHocTypeStandardEffectSize <- TRUE
  options$postHocCorrectionBonferroni <- TRUE
  options$postHocCorrectionHolm <- TRUE
  options$postHocCorrectionScheffe <- TRUE
  options$postHocCorrectionTukey <- TRUE
  options$postHocCorrectionSidak <- TRUE
  options$postHocCi <- TRUE
  options$postHocTerms <- "contBinom"
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  table <- results$results$anovaContainer$collection$anovaContainer_postHocContainer$collection$anovaContainer_postHocContainer_postHocStandardContainer$collection$anovaContainer_postHocContainer_postHocStandardContainer_contBinom
  jaspTools::expect_snapshot_table(table, "post-hoc")
})

test_that("Marginal Means table results match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "contBinom"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="contBinom"))
  options$marginalMeanComparedToZero <- TRUE
  options$marginalMeanTerms <- "contBinom"

  # added df to contrast table

  for (adjustment in c("none", "bonferroni", "sidak")) {
    options$marginalMeanCiCorrection <- adjustment
    results <- jaspTools::runAnalysis("Anova", "test.csv", options)
    table <- results[["results"]]$anovaContainer$collection$anovaContainer_marginalMeansContainer$collection[[1]]
    jaspTools::expect_snapshot_table(table, paste0("marginal-means-interval-", tolower(adjustment)))
  }
})

test_that("Descriptives table results match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "contBinom"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="contBinom"))
  options$descriptives <- TRUE
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  table <- results[["results"]]$anovaContainer$collection$anovaContainer_descriptivesContainer$collection$anovaContainer_descriptivesContainer_tableDescriptives
  # removed new group booleans
  jaspTools::expect_snapshot_table(table, "descriptives")
})

test_that("Descriptives table respects factor order", {

  # tests https://github.com/jasp-stats/jasp-issues/issues/1741

  # test 1: one-way ANOVA

  set.seed(42)
  dat <- data.frame(
    x     = rnorm(100),
    group = sample(c("Sedentary", "Low", "Medium", "High"), 100 , TRUE)
  )

  options <- initClassicalAnovaOptions("Anova")

  options$dependent    <- "x"
  options$fixedFactors <- "group"
  options$fixedFactors.types <- "nominal"
  options$modelTerms   <- list(list(components = "group"))
  options$descriptives <- TRUE

  # change the level order
  levels1 <- c("Medium", "Sedentary", "Low", "High")
  dat$group <- factor(dat$group, levels = levels1)

  result1 <- jaspTools::runAnalysis(name = "Anova", options = options, dataset = dat)

  tb1 <- result1$results$anovaContainer$collection$anovaContainer_descriptivesContainer$collection$anovaContainer_descriptivesContainer_tableDescriptives$data
  rowNms1 <- sapply(tb1, `[[`, "group.")

  expect_identical(rowNms1, levels1)

  # change the level order
  levels2 <- c("Sedentary", "Low", "Medium", "High")
  dat$group <- factor(dat$group, levels = levels2)

  result2 <- jaspTools::runAnalysis(name = "Anova", options = options, dataset = dat, makeTests = FALSE)

  tb2 <- result2$results$anovaContainer$collection$anovaContainer_descriptivesContainer$collection$anovaContainer_descriptivesContainer_tableDescriptives$data
  rowNms2 <- sapply(tb2, `[[`, "group.")

  expect_identical(rowNms2, levels2)

  # test 2: three-way ANOVA
  set.seed(3141593)
  dat <- data.frame(
    x     = rnorm(20),
    group1 = factor(sample(letters[10:13], 100 , TRUE)),
    group2 = factor(sample(letters[1:3], 100 , TRUE)),
    group3 = factor(sample(LETTERS[1:5], 100 , TRUE))
  )

  # alphabetic level order
  set.seed(2718282)
  for (group in 1:3) {
    colName <- sprintf("group%d", group)
    levels(dat[[colName]]) <- sort(levels(dat[[colName]]))
  }


  options <- initClassicalAnovaOptions("Anova")

  options$dependent    <- "x"
  options$fixedFactors <- paste0("group", 1:3)
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))

  options$modelTerms   <- list(list(components = "group1"), list(components = "group2"), list(components = "group3"))
  options$descriptives <- TRUE

  result <- jaspTools::runAnalysis(name = "Anova", options = options, dataset = dat)

  tb <- result$results$anovaContainer$collection$anovaContainer_descriptivesContainer$collection$anovaContainer_descriptivesContainer_tableDescriptives$data
  for (group in 1:3) {

    rowNmsGroup <- sapply(tb, `[[`, sprintf("group%d.", group))
    rowNmsGroup <- rowNmsGroup[!duplicated(rowNmsGroup)]
    levelsGroup <- levels(dat[[sprintf("group%d", group)]])
    expect_identical(rowNmsGroup, levelsGroup)

  }

  # scramble level order
  set.seed(2718282)
  for (group in 1:3) {
    colName <- sprintf("group%d", group)
    levels(dat[[colName]]) <- sample(levels(dat[[colName]]))
  }

  result <- jaspTools::runAnalysis(name = "Anova", options = options, dataset = dat)

  tb <- result$results$anovaContainer$collection$anovaContainer_descriptivesContainer$collection$anovaContainer_descriptivesContainer_tableDescriptives$data
  for (group in 1:3) {

    rowNmsGroup <- sapply(tb, `[[`, sprintf("group%d.", group))
    rowNmsGroup <- rowNmsGroup[!duplicated(rowNmsGroup)]
    levelsGroup <- levels(dat[[sprintf("group%d", group)]])
    expect_identical(rowNmsGroup, levelsGroup)

  }

})

test_that("Q-Q plot matches", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- "contBinom"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="contBinom"))
  options$qqPlot <- TRUE
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  testPlot <- results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(testPlot, "q-q")
})

test_that("Descriptives plots match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- c("facFive", "contBinom")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$wlsWeights <- "facFifty"
  options$wlsWeights.types <- "scale"
  options$modelTerms <- list(
    list(components="facFive"),
    list(components="contBinom"),
    list(components=c("facFive", "contBinom"))
  )
  options$descriptivePlotHorizontalAxis <- "contBinom"
  options$descriptivePlotSeparateLines <- "facFive"
  options$descriptivePlotErrorBar <- TRUE
  options$descriptivePlotCiLevel <- 0.90
  options$descriptivePlotErrorBarType <- "ci"
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  testPlot <- results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(testPlot, "descriptives-ci")

  options$descriptivePlotErrorBarType <- "se"
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  testPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(testPlot, "descriptives-se")
})

test_that("Bar plots match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- c("facFive", "contBinom")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$wlsWeights <- "facFifty"
  options$wlsWeights.types <- "scale"
  options$modelTerms <- list(
    list(components="facFive"),
    list(components="contBinom"),
    list(components=c("facFive", "contBinom"))
  )
  options$barPlotHorizontalAxis <- "contBinom"
  options$barPlotSeparatePlots <- "facFive"
  options$barPlotHorizontalZeroFix <- TRUE
  options$barPlotErrorBars <- TRUE
  options$barPlotCiInterval <- 0.90
  options$barPlotErrorBarType <- "ci"
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  testPlot <- results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(testPlot, "barPlot-ci")

  options$barPlotErrorBarType <- "se"
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  testPlot <- results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(testPlot, "barPlot-se")
})

test_that("Raincloud plots match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- c("facFive", "contBinom")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$wlsWeights <- "facFifty"
  options$wlsWeights.types <- "scale"
  options$modelTerms <- list(
    list(components="facFive"),
    list(components="contBinom"),
    list(components=c("facFive", "contBinom"))
  )
  options$rainCloudHorizontalAxis <- "contBinom"
  options$rainCloudSeparatePlots <- "facFive"
  set.seed(1)
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  testPlot <- results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(testPlot, "raincloud-plots-vertical")

  options$rainCloudHorizontalDisplay <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  testPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(testPlot, "raincloud-plots-horizontal")
})

test_that("Simple Main Effects table results match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- c( "facFive", "facExperim")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$modelTerms <- list(
    list(components="facExperim"),
    list(components="facFive")
  )
  options$simpleMainEffectFactor <- "facExperim"
  options$simpleMainEffectModeratorFactorOne <- "facFive"
  options$simpleMainEffectModeratorFactorTwo <- ""
  options$homogeneityTests <- TRUE
  options$vovkSellke <- TRUE
  options$simpleEffectSizeEstimates <- TRUE
  options$simpleEffectSizePartialEtaSquared <- TRUE
  options$simpleEffectSizePartialOmegaSquared <- TRUE
  options$simpleEffectSizeCi <- TRUE
  results <- jaspTools::runAnalysis("Anova", "debug.csv", options)
  snapshotTableNode <- results$results$anovaContainer$collection$anovaContainer_simpleEffectsContainer$collection$anovaContainer_simpleEffectsContainer_simpleEffectsTable
  table <- snapshotTableNode$data
  jaspTools::expect_snapshot_table(snapshotTableNode, "simple-main-effects")
})

test_that("Nonparametric table results match", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "contNormal"
  options$fixedFactors <- c( "facFive", "facExperim")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$kruskalWallisFactors <- c( "facFive", "facExperim")
  options$modelTerms <- list(
    list(components="facExperim"),
    list(components="facFive")
  )
  options$kruskalEffectSizeEstimates <- TRUE
  options$kruskalEpsilon <- TRUE
  options$kruskalEta <- TRUE
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  snapshotTableNode <- results[["results"]]$anovaContainer$collection$anovaContainer_kruskalContainer$collection$anovaContainer_kruskalContainer_kruskalTable
  table <- snapshotTableNode$data
  # the bootstrapped CIs come from a fixed seed inside the analysis, so they do not depend on set.seed() here
  jaspTools::expect_snapshot_table(snapshotTableNode, "nonparametric")
})

# Error handling ----
test_that("Analysis handles errors", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "debInf"
  options$fixedFactors <- "contBinom"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="contBinom"))
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  expect_identical(results[["results"]][["errorMessage"]],
                   "The following problem(s) occurred while running the analysis:<ul><li>Infinity found in debInf</li></ul>",
                   label="Inf dependent check")

  options$dependent <- "contNormal"
  options$fixedFactors <- "contBinom"
  options$fixedFactors.types <- "nominal"
  options$wlsWeights <- "debInf"
  options$wlsWeights.types <- "scale"
  options$modelTerms <- list(list(components="contBinom"))
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  expect_identical(results[["results"]][["errorMessage"]],
                   "The following problem(s) occurred while running the analysis:<ul><li>Infinity found in debInf</li></ul>",
                  label="Inf WLS weights check")
  options$wlsWeights <- ""
  options$wlsWeights.types <- character(0)

  # the form refuses a factor with fewer than 2 levels, so the analysis never gets to see it
  options$dependent <- "contNormal"
  options$fixedFactors <- "debSame"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="debSame"))
  expect_error(jaspTools::runAnalysis("Anova", "test.csv", options),
               "Minimum number of levels is 2. Variable debSame has only 1 levels", fixed = TRUE,
               label="1-level factor check")

  options$dependent <- "contGamma"
  options$fixedFactors <- "facFive"
  options$fixedFactors.types <- "nominal"
  options$wlsWeights <- "contNormal"
  options$wlsWeights.types <- "scale"
  options$modelTerms <- list(list(components="facFive"))
  results <- jaspTools::runAnalysis("Anova", "test.csv", options)
  expect_identical(results[["results"]][["errorMessage"]],
                   "The following problem(s) occurred while running the analysis:<ul><li>The WLS weights contain negative and/or zero values.<br><br>(only positive WLS weights allowed).</li></ul>",
                  label="Negative WLS weights check")
})

options <- initClassicalAnovaOptions("Anova")
options$contrasts <- list(list(contrast = "none", variable = "Species"))
options$customContrasts <- list()
options$dependent <- "Sepal.Length"
options$fixedFactors <- "Species"
options$fixedFactors.types <- "nominal"
options$modelTerms <- list(list(components = "Species"))
options$postHocTerms <- list(list(variable = "Species"))
options$rainCloudHorizontalAxis <- ""
options$rainCloudHorizontalDisplay <- FALSE
options$rainCloudYAxisLabel <- ""
options$rainCloudSeparatePlots <- ""

# dataset is created from:
# dd <- read.csv("~/github/jasp-desktop/Resources/Data Sets/Data Library/10. Machine Learning/iris.csv")
# newLabels <- c("First species", "Second species", "Third species")
# oldLabels <- unique(dd$Species)
# dd$Species <- newLabels[match(dd$Species, oldLabels)]
# dataset <- dd[c(1:5, 51:55, 101:105), ]
dataset <- data.frame(
   Sepal.Length = c(5.1, 4.9, 4.7, 4.6, 5, 7, 6.4, 6.9, 5.5, 6.5, 6.3, 5.8, 7.1, 6.3, 6.5),
   Sepal.Width  = c(3.5, 3, 3.2, 3.1, 3.6, 3.2, 3.2, 3.1, 2.3, 2.8, 3.3, 2.7, 3, 2.9, 3),
   Petal.Length = c(1.4, 1.4, 1.3, 1.5, 1.4, 4.7, 4.5, 4.9, 4, 4.6, 6, 5.1, 5.9, 5.6, 5.8),
   Petal.Width  = c(0.2, 0.2, 0.2, 0.2, 0.2, 1.4, 1.5, 1.5, 1.3, 1.5, 2.5, 1.9, 2.1, 1.8, 2.2),
   Species      = rep(c("First species", "Second species", "Third species"), each = 5)
)

set.seed(1)
results <- jaspTools::runAnalysis("Anova", dataset, options)

test_that("Post Hoc Comparisons - Species table results match and contrast names do not contain commas", {
   snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_postHocContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer_Species1"]]
   table <- snapshotTableNode[["data"]]
   jaspTools::expect_snapshot_table(snapshotTableNode, "post-hoc-comparisons-species-table-results-contrast-names-do-not-contain-commas")

   # following https://github.com/jasp-stats/jasp-issues/issues/1295, assert that these names do not contain commas.
   contrast_A <- vapply(table, `[[`, "contrast_A", FUN.VALUE = character(1L))
   contrast_B <- vapply(table, `[[`, "contrast_B", FUN.VALUE = character(1L))
   expect_identical(contrast_A, c("First species", "First species", "Second species"))
   expect_identical(contrast_B, c("Second species", "Third species", "Third species"))

})


test_that("ANOVA - factor level with zero variance works and Welch homogeneity correction shows a footnote", {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent <- "value"
  options$fixedFactors <- "group"
  options$fixedFactors.types <- "nominal"
  options$homogeneityCorrectionWelch <- TRUE
  options$modelTerms <- list(list(components = "group"))

  dataset <- data.frame(
    group = rep(c("A","B","C","D"), c(3, 4, 3, 5)),
    value = c(2.3, 2.1, 2.8, rep(3, 4), c(4, 3, 5, 4, 2), 3.6, 4.5, 5.1)
  )

  set.seed(1)
  results <- jaspTools::runAnalysis("Anova", dataset, options)
  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "anova-factor-level-with-zero-welch-homogeneity-correction-shows-a-footnote")

  footnote <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["footnotes"]][[1L]][["text"]]
  testthat::expect_identical(
    footnote,
    "The Welch correction could not be computed because 'value' has zero variance after grouping on the following level(s) of 'group': B"
  )
})

# Ordinal restrictions ----
# Tests from https://restriktor.org

## Basic model ----
options <- initClassicalAnovaOptions("Anova")
options$contrasts <- list(list(contrast = "none", variable = "Group"))
options$customContrasts <- list()
options$dependent <- "Age"
options$fixedFactors <- "Group"
options$fixedFactors.types <- "nominal"
options$modelTerms <- list(list(components = "Group"))
options$restrictedBootstrap <- FALSE
options$restrictedBootstrapCiLevel <- 0.95
options$restrictedBootstrapSamples <- 1000
options$restrictedInterceptInclusion <- FALSE
options$restrictedInformedHypothesisTestForAllModels <- FALSE
options$restrictedMarginalMeanForAllModels <- FALSE
options$restrictedModelComparison <- "none"
options$restrictedModelComparisonCoefficients <- FALSE
options$restrictedModelComparisonCoefficientsHighlight <- TRUE
options$restrictedModelComparisonMatrix <- FALSE
options$restrictedModelComparisonReference <- "Model 1"
options$restrictedModelComparisonWeights <- FALSE
options$restrictedModelMarginalMeanTerms <- list()
options$restrictedAvailableCoefficients <- TRUE
options$restrictedModelSummaryForAllModels <- FALSE
options$restrictedModels <- list(list(informedHypothesisTest = TRUE, marginalMean = FALSE,
                                      name = "Model 1", summary = TRUE, syntax = "GroupActive < GroupPassive\nGroupPassive < GroupNo"))
options$restrictedHeterogeneityCorrection <- "none"
set.seed(1)
dataset <- read.csv("ZelazoKolb1972.csv")
dataset <- subset(dataset, Group != "Control")
results <- jaspTools::runAnalysis("Anova", dataset, options)


### see https://restriktor.org/tutorial/restriktor.html for comparison ----
test_that("Ordinal restrictions: Likelihood, penalty and GORIC match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_modelComparison"]][["collection"]][["anovaContainer_ordinalRestrictions_modelComparison_comparisonTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-likelihood-penalty-and-goric")
})


test_that("Ordinal restrictions: Coefficients table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-coefficients")
})

### see https://restriktor.org/tutorial/contest.html for comparison ----
test_that("Ordinal restrictions: Informative Hypothesis Tests table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_ihtTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-informative-hypothesis-tests")
})

test_that("Ordinal restrictions: Restriction Matrix table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer_restrictionMatrix"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-restriction-matrix")
})

## Ordered means and with effect sizes ----

options <- initClassicalAnovaOptions("Anova")
options$contrasts <- list(list(contrast = "none", variable = "Group"))
options$customContrasts <- list()
options$dependent <- "Age"
options$fixedFactors <- "Group"
options$fixedFactors.types <- "nominal"
options$modelTerms <- list(list(components = "Group"))
options$restrictedBootstrap <- FALSE
options$restrictedBootstrapCiLevel <- 0.95
options$restrictedBootstrapSamples <- 1000
options$restrictedInterceptInclusion <- FALSE
options$restrictedInformedHypothesisTestForAllModels <- FALSE
options$restrictedMarginalMeanForAllModels <- FALSE
options$restrictedModelComparison <- "none"
options$restrictedModelComparisonCoefficients <- FALSE
options$restrictedModelComparisonCoefficientsHighlight <- TRUE
options$restrictedModelComparisonMatrix <- FALSE
options$restrictedModelComparisonReference <- "Model 1"
options$restrictedModelComparisonWeights <- FALSE
options$restrictedModelMarginalMeanTerms <- list()
options$restrictedAvailableCoefficients <- FALSE
options$restrictedModelSummaryForAllModels <- FALSE
options$restrictedModels <- list(list(informedHypothesisTest = TRUE, marginalMean = FALSE,
                                      name = "Model 1", summary = TRUE, syntax = "GroupActive  < GroupPassive\nGroupPassive < GroupControl\nGroupControl < GroupNo"),
                                 list(informedHypothesisTest = TRUE, marginalMean = FALSE,
                                      name = "Model 2", summary = TRUE, syntax = "GroupPassive / 1.516 - GroupActive  / 1.516 > 0.2\nGroupControl / 1.516 - GroupPassive / 1.516 > 0.2\nGroupNo      / 1.516 - GroupControl / 1.516 > 0.2"))
options$restrictedHeterogeneityCorrection <- "none"
set.seed(1)
results <- jaspTools::runAnalysis("Anova", "ZelazoKolb1972.csv", options)


### see https://restriktor.org/tutorial/example1.html for comparison ----
test_that("Ordinal restrictions: Informative Hypothesis Tests table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_ihtTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-informative-hypothesis-tests-2")
})

test_that("Ordinal restrictions: Coefficients table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-coefficients-2")
})

test_that("Ordinal restrictions: Restriction Matrix table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer_restrictionMatrix"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-restriction-matrix-2")
})

### see https://restriktor.org/tutorial/example3.html for comparison
test_that("Ordinal restrictions: Informative Hypothesis Tests table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_ihtTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-informative-hypothesis-tests-3")
})

test_that("Ordinal restrictions: Coefficients table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_modelSummaryContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-coefficients-3")
})

test_that("Ordinal restrictions: Restriction Matrix table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_modelSummaryContainer"]][["collection"]][["anovaContainer_ordinalRestrictions_Model 2_modelSummaryContainer_restrictionMatrix"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-restriction-matrix-3")
})

### see https://restriktor.org/tutorial/example6.html for comparison ----
options <- initClassicalAnovaOptions("Anova")
options$contrasts <- list(list(contrast = "none", variable = "Group"))
options$customContrasts <- list()
options$dependent <- "Anger"
options$fixedFactors <- "Group"
options$fixedFactors.types <- "nominal"
options$modelTerms <- list(list(components = "Group"))
options$restrictedBootstrap <- FALSE
options$restrictedBootstrapCiLevel <- 0.95
options$restrictedBootstrapSamples <- 1000
options$restrictedInterceptInclusion <- FALSE
options$restrictedInformedHypothesisTestForAllModels <- FALSE
options$restrictedMarginalMeanForAllModels <- FALSE
options$restrictedModelComparison <- "unconstrained"
options$restrictedModelComparisonCoefficients <- FALSE
options$restrictedModelComparisonCoefficientsHighlight <- TRUE
options$restrictedModelComparisonMatrix <- FALSE
options$restrictedModelComparisonReference <- "Model 2"
options$restrictedModelComparisonWeights <- FALSE
options$restrictedModelMarginalMeanTerms <- list()
options$restrictedAvailableCoefficients <- FALSE
options$restrictedModelSummaryForAllModels <- FALSE
options$restrictedModels <- list(list(informedHypothesisTest = FALSE, marginalMean = FALSE,
                                      name = "Model 1", summary = FALSE, syntax = "GroupNo = GroupPhysical\nGroupPhysical = GroupBehavioral\nGroupBehavioral = GroupBoth"),
                                 list(informedHypothesisTest = FALSE, marginalMean = FALSE,
                                      name = "Model 2", summary = FALSE, syntax = "GroupNo < GroupPhysical\nGroupPhysical = GroupBehavioral\nGroupBehavioral < GroupBoth"),
                                 list(informedHypothesisTest = FALSE, marginalMean = FALSE,
                                      name = "Model 3", summary = FALSE, syntax = "GroupNo < GroupPhysical\nGroupPhysical < GroupBehavioral\nGroupBehavioral < GroupBoth"))
options$restrictedHeterogeneityCorrection <- "none"
set.seed(1)
results <- jaspTools::runAnalysis("Anova", "AngerManagement.csv", options)

test_that("Ordinal restrictions: Model Comparison Table results match", {
  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_ordinalRestrictions"]][["collection"]][["anovaContainer_ordinalRestrictions_modelComparison"]][["collection"]][["anovaContainer_ordinalRestrictions_modelComparison_comparisonTable"]]
  jaspTools::expect_snapshot_table(table, "ordinal-restrictions-model-comparison")
})

# Kruskal-Wallis follow-ups ----
kruskalCoverageData <- function() {
  set.seed(11)
  dataset   <- data.frame(g = rep(c("lo", "mid", "hi"), each = 15))
  dataset$y <- round(c(lo = 0, mid = 0.5, hi = 1.2)[dataset$g] + rnorm(45), 2)
  dataset
}

kruskalCoverageOptions <- function() {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent                  <- "y"
  options$fixedFactors               <- "g"
  options$fixedFactors.types         <- "nominal"
  options$modelTerms                 <- list(list(components = "g"))
  options$kruskalWallisFactors       <- "g"
  options$kruskalEffectSizeEstimates <- TRUE
  options$kruskalEpsilon             <- TRUE
  options$kruskalEta                 <- TRUE
  options
}

test_that("Kruskal-Wallis effect size intervals use the chosen confidence level and do not change between runs", {
  dataset <- kruskalCoverageData()
  options <- kruskalCoverageOptions()
  options$kruskalCiLevel <- 0.8
  kruskalRow <- function()
    jaspTools::runAnalysis("Anova", dataset, options)$results$anovaContainer$collection$anovaContainer_kruskalContainer$collection$anovaContainer_kruskalContainer_kruskalTable$data[[1]]

  row <- kruskalRow()
  expect_identical(kruskalRow(), row)

  # same bootstrap as the analysis: seed 1, 1000 replicates
  reference <- function(effectSize) {
    set.seed(1)
    effectSize(dataset$y, factor(dataset$g), ci = 0.8, alternative = "two.sided", iterations = 1000)
  }
  epsilon <- reference(effectsize::rank_epsilon_squared)
  eta     <- reference(effectsize::rank_eta_squared)
  expect_equal(c(row$lowerEpsiCI, row$upperEpsiCI), c(epsilon$CI_low, epsilon$CI_high))
  expect_equal(c(row$lowerEtaCI,  row$upperEtaCI),  c(eta$CI_low, eta$CI_high))
})

test_that("Dunn's rank-biserial correlation has the same sign as z", {
  dataset <- kruskalCoverageData()
  options <- kruskalCoverageOptions()
  options$postHocTypeDunn <- TRUE
  results <- jaspTools::runAnalysis("Anova", dataset, options)
  rows    <- results$results$anovaContainer$collection$anovaContainer_kruskalContainer$collection$anovaContainer_kruskalContainer_dunnContainer$collection$anovaContainer_kruskalContainer_dunnContainer_g$data

  for (row in rows) {
    levelsIJ  <- strsplit(row$contrast, " - ", fixed = TRUE)[[1]]
    groupI    <- dataset$y[dataset$g == levelsIJ[1]]
    groupJ    <- dataset$y[dataset$g == levelsIJ[2]]
    # r_rb = P(i > j) - P(i < j), the proportion of favourable minus unfavourable pairs (Kerby, 2014)
    reference <- mean(outer(groupI, groupJ, ">")) - mean(outer(groupI, groupJ, "<"))
    expect_equal(row$rbs, reference, label = row$contrast)
    expect_equal(sign(row$rbs), sign(row$z), label = row$contrast)
  }
})

test_that("Kruskal-Wallis and Dunn note that they ignore the other factors and covariates", {
  note      <- "Tests are conducted separately for each factor, without accounting for the other factors or covariates."
  footnotes <- function(table) vapply(table$footnotes, `[[`, character(1), "text")
  runKruskal <- function(analysis, fixedFactors, covariates = NULL) {
    options <- initClassicalAnovaOptions(analysis)
    options$dependent          <- "contNormal"
    options$fixedFactors       <- fixedFactors
    options$fixedFactors.types <- rep("nominal", length(fixedFactors))
    if (!is.null(covariates)) {
      options$covariates       <- covariates
      options$covariates.types <- rep("scale", length(covariates))
    }
    options$modelTerms           <- lapply(c(fixedFactors, covariates), function(x) list(components = x))
    options$kruskalWallisFactors <- "facExperim"
    options$postHocTypeDunn      <- TRUE
    results <- jaspTools::runAnalysis(analysis, "test.csv", options)
    results$results$anovaContainer$collection$anovaContainer_kruskalContainer$collection
  }

  # one factor in the Kruskal-Wallis box, while the model also has another factor or a covariate
  for (design in list(list("Anova", c("facExperim", "facFive")), list("Ancova", "facExperim", "contGamma"))) {
    kruskal <- do.call(runKruskal, design)
    expect_true(note %in% footnotes(kruskal$anovaContainer_kruskalContainer_kruskalTable))
    expect_true(note %in% footnotes(kruskal$anovaContainer_kruskalContainer_dunnContainer$collection[[1]]))
  }

  # a one-way design has nothing to ignore
  kruskal <- runKruskal("Anova", "facExperim")
  expect_false(note %in% footnotes(kruskal$anovaContainer_kruskalContainer_kruskalTable))
})

# The tests below check results against independent references (stats, emmeans, textbook formulas)
# instead of against stored output, so a bug cannot be locked in as the expected value.

# one-way design with unequal group sizes and unequal variances, plus a second factor and a covariate
anovaCoverageData <- function() {
  set.seed(2612)
  g <- rep(c("g1", "g2", "g3"), c(12, 18, 15))
  data.frame(
    g = g,
    h = rep(c("h1", "h2"), length.out = length(g)),
    y = round(c(g1 = 0, g2 = 0.6, g3 = 1)[g] + rnorm(length(g), sd = c(g1 = 0.5, g2 = 1, g3 = 1.8)[g]), 3),
    x = round(rnorm(length(g)), 3)
  )
}

anovaCoverageOptions <- function() {
  options <- initClassicalAnovaOptions("Anova")
  options$dependent          <- "y"
  options$fixedFactors       <- "g"
  options$fixedFactors.types <- "nominal"
  options$modelTerms         <- list(list(components = "g"))
  options
}

anovaColumn     <- function(rows, col) vapply(rows, function(row) as.numeric(row[[col]]), numeric(1))
anovaPostHoc    <- function(results) results$results$anovaContainer$collection$anovaContainer_postHocContainer$collection$anovaContainer_postHocContainer_postHocStandardContainer$collection$anovaContainer_postHocContainer_postHocStandardContainer_g
anovaVovkSellke <- function(p) ifelse(p < exp(-1), 1 / (-exp(1) * p * log(p)), 1) # Sellke, Bayarri & Berger (2001)

test_that("Brown-Forsythe ANOVA matches the Brown-Forsythe (1974) F* statistic", {
  dataset <- anovaCoverageData()
  options <- anovaCoverageOptions()
  options$homogeneityCorrectionBrown <- TRUE
  options$vovkSellke                 <- TRUE
  results <- jaspTools::runAnalysis("Anova", dataset, options)

  rows  <- results$results$anovaContainer$collection$anovaContainer_anovaTable$data
  brown <- Filter(function(row) identical(row[["correction"]], "Brown-Forsythe"), rows)
  none  <- Filter(function(row) identical(row[["correction"]], "None"), rows)
  brownResidual <- rows[[which(vapply(rows, function(row) identical(row[["correction"]], "Brown-Forsythe"), logical(1))) + 1]]

  n  <- tapply(dataset$y, dataset$g, length)
  m  <- tapply(dataset$y, dataset$g, mean)
  s2 <- tapply(dataset$y, dataset$g, var)
  N  <- sum(n)
  w  <- (1 - n / N) * s2
  fStar <- sum(n * (m - mean(dataset$y))^2) / sum(w)
  df2   <- 1 / sum((w / sum(w))^2 / (n - 1))

  expect_equal(brown[[1]][["F value"]], fStar)
  expect_equal(brown[[1]][["Df"]], length(n) - 1)
  expect_equal(brownResidual[["Df"]], df2)
  expect_equal(brown[[1]][["Pr(>F)"]], stats::pf(fStar, length(n) - 1, df2, lower.tail = FALSE))
  expect_equal(brown[[1]][["Sum Sq"]], none[[1]][["Sum Sq"]])
  expect_equal(brown[[1]][["vovkSellke"]], anovaVovkSellke(brown[[1]][["Pr(>F)"]]))
  expect_equal(none[[1]][["vovkSellke"]],  anovaVovkSellke(none[[1]][["Pr(>F)"]]))
})

test_that("Post hoc table without corrections matches unadjusted emmeans pairwise comparisons", {
  dataset <- anovaCoverageData()
  options <- anovaCoverageOptions()
  options$postHocTerms <- "g"
  for (correction in grep("^postHocCorrection", names(options), value = TRUE))
    options[[correction]] <- FALSE
  results <- jaspTools::runAnalysis("Anova", dataset, options)

  rows <- anovaPostHoc(results)$data
  ref  <- summary(emmeans::contrast(emmeans::emmeans(stats::lm(y ~ g, data = dataset), ~ g), "pairwise", adjust = "none"))
  expect_equal(paste(vapply(rows, `[[`, character(1), "contrast_A"), "-", vapply(rows, `[[`, character(1), "contrast_B")), as.character(ref$contrast))
  expect_equal(anovaColumn(rows, "estimate"), ref$estimate)
  expect_equal(anovaColumn(rows, "SE"),       ref$SE)
  expect_equal(anovaColumn(rows, "t.ratio"),  ref$t.ratio)
  expect_equal(anovaColumn(rows, "df"),       ref$df)
})

test_that("Bootstrapped post hoc tests bracket the model-based mean differences and Cohen's d", {
  dataset <- anovaCoverageData()
  options <- anovaCoverageOptions()
  options$postHocTerms                        <- "g"
  options$postHocCi                           <- TRUE
  options$postHocTypeStandardEffectSize       <- TRUE
  options$postHocTypeStandardBootstrap        <- TRUE
  options$postHocTypeStandardBootstrapSamples <- 100
  set.seed(1)
  results <- jaspTools::runAnalysis("Anova", dataset, options)

  table <- anovaPostHoc(results)
  rows  <- table$data
  fit   <- stats::lm(y ~ g, data = dataset)
  ref   <- summary(emmeans::contrast(emmeans::emmeans(fit, ~ g), "pairwise", adjust = "none"))
  d     <- ref$estimate / stats::sigma(fit)

  expect_true(all(anovaColumn(rows, "lower.CL") < ref$estimate & ref$estimate < anovaColumn(rows, "upper.CL")))
  expect_true(all(abs(anovaColumn(rows, "estimate") - ref$estimate) < 0.5 * ref$SE)) # bootstrap median near the estimate
  expect_true(all(anovaColumn(rows, "cohenD_LowerCI") < d & d < anovaColumn(rows, "cohenD_UpperCI")))
  expect_equal(anovaColumn(rows, "t.ratio"), ref$t.ratio) # tests are not bootstrapped
  footnotes <- vapply(table$footnotes, `[[`, character(1), "text")
  expect_true(any(startsWith(footnotes, "Bootstrapping based on 100 replicates.")))
})

test_that("Bootstrapped marginal means bracket the model-based marginal means", {
  dataset <- anovaCoverageData()
  options <- anovaCoverageOptions()
  options$marginalMeanTerms            <- list(list(variable = "g"))
  options$marginalMeanBootstrap        <- TRUE
  options$marginalMeanBootstrapSamples <- 100
  set.seed(1)
  results <- jaspTools::runAnalysis("Anova", dataset, options)

  table <- results$results$anovaContainer$collection$anovaContainer_marginalMeansContainer$collection$anovaContainer_marginalMeansContainer_g
  rows  <- table$data
  ref   <- summary(emmeans::emmeans(stats::lm(y ~ g, data = dataset), ~ g))

  expect_equal(vapply(rows, `[[`, character(1), "g"), as.character(ref$g))
  expect_true(all(anovaColumn(rows, "lower.CL") < ref$emmean & ref$emmean < anovaColumn(rows, "upper.CL")))
  expect_true(all(abs(anovaColumn(rows, "lsmean") - ref$emmean) < 0.5 * ref$SE))
  expect_true("Bootstrapping based on 100 replicates." %in% vapply(table$footnotes, `[[`, character(1), "text"))
})

test_that("Residuals are saved to a new scale column for each residual type", {
  # jaspTools returns the column's name and type, not its values
  for (type in c("raw", "standard", "student")) {
    options <- anovaCoverageOptions()
    options$residualsSavedToData       <- TRUE
    options$residualsSavedToDataType   <- type
    options$residualsSavedToDataColumn <- paste0("residuals_", type)
    results <- jaspTools::runAnalysis("Anova", anovaCoverageData(), options)

    column <- results$results$anovaContainer$collection$anovaContainer_residualsSavedToDataColumn
    expect_equal(column[["columnName"]], paste0("residuals_", type), label = paste(type, "column name"))
    expect_equal(column[["columnType"]], "scale",                    label = paste(type, "column type"))
  }
})

test_that("ANOVA reports zero residual variance and empty cells", {
  dataset   <- anovaCoverageData()
  dataset$y <- c(g1 = 1, g2 = 2, g3 = 3)[dataset$g]
  results   <- jaspTools::runAnalysis("Anova", dataset, anovaCoverageOptions())
  expect_match(results$results$anovaContainer$collection$anovaContainer_anovaTable$error$errorMessage, "Residual sum of squares is 0")

  dataset <- anovaCoverageData()
  dataset <- dataset[!(dataset$g == "g3" & dataset$h == "h2"), ]
  options <- anovaCoverageOptions()
  options$fixedFactors       <- c("g", "h")
  options$fixedFactors.types <- c("nominal", "nominal")
  options$modelTerms         <- list(list(components = "g"), list(components = "h"), list(components = c("g", "h")))
  results <- jaspTools::runAnalysis("Anova", dataset, options)
  expect_match(results$results$anovaContainer$collection$anovaContainer_anovaTable$error$errorMessage, "Your design contains empty cells")
})
