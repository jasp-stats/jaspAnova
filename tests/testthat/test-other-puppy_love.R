context("Other: puppy_love")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

test_that("Ancova (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("jaspfiles", "other", "puppy_love.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Ancova(
          data = NULL,
          version = "0.96.8",
          formula = Happiness ~ Dose + `Puppy love`,
          covariates = "Puppy love",
          contrastCi = TRUE,
          contrastEffectSize = TRUE,
          contrasts = list(optionKey = "variable", types = "nominal", value = list(list(contrast = "simple", variable = "Dose"))),
          descriptivePlotHorizontalAxis = ~ `Puppy love`,
          descriptives = TRUE,
          effectSizeCi = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeOmegaSquared = FALSE,
          effectSizePartialOmegaSquared = TRUE,
          marginalMeanTerms = ~ Dose,
          postHocCi = TRUE,
          postHocCorrectionSidak = TRUE,
          postHocTerms = ~ Dose,
          postHocTypeStandardEffectSize = TRUE,
          qqPlot = TRUE,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1"))))

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-anova")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_qqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_q-q-plot")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_contrastContainer"]][["collection"]][["anovaContainer_contrastContainer_simpleContrast_Dose"]][["collection"]][["anovaContainer_contrastContainer_simpleContrast_Dose_contrastTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-simple-contrast-dose-contrast")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_Puppy love - Happiness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_puppy-love-happiness")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-anova-descriptives")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Dose"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-dose")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_postHocContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer_Dose1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-dose1")

})

test_that("Ancova (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("jaspfiles", "other", "puppy_love.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Ancova(
          data = NULL,
          version = "0.96.8",
          formula = Happiness ~ Dose * `Puppy love`,
          covariates = "Puppy love",
          contrastCi = TRUE,
          contrasts = list(optionKey = "variable", types = "nominal", value = list(list(variable = "Dose"))),
          descriptivePlotHorizontalAxis = ~ `Puppy love`,
          descriptivePlotSeparateLines = ~ Dose,
          effectSizeCi = TRUE,
          effectSizeEstimates = TRUE,
          marginalMeanBootstrap = TRUE,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1"))))

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-anova")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_Puppy love - Happiness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_puppy-love-happiness")

})

