context("Other: goggles")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

test_that("Anova results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("jaspfiles", "other", "goggles.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.8",
          formula = Attractiveness ~ Facetype * Alcohol,
          barPlotErrorBars = TRUE,
          contrastCi = TRUE,
          contrastEffectSize = TRUE,
          contrasts = list(optionKey = "variable", types = list("nominal", "nominal", list("nominal", "nominal")), value = list(list(variable = "Facetype"), list(contrast = "Helmert", variable = "Alcohol"), list(variable = list("Facetype", "Alcohol")))),
          descriptivePlotHorizontalAxis = ~ Alcohol,
          descriptivePlotSeparateLines = ~ Facetype,
          descriptives = TRUE,
          effectSizeCi = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeOmegaSquared = FALSE,
          effectSizePartialOmegaSquared = TRUE,
          marginalMeanCiCorrection = "sidak",
          marginalMeanComparedToZero = TRUE,
          marginalMeanTerms = ~ Facetype : Alcohol,
          postHocCi = TRUE,
          postHocConditionalTable = TRUE,
          postHocCorrectionFdr = TRUE,
          postHocTerms = ~ Facetype : Alcohol,
          postHocTypeStandardEffectSize = TRUE,
          restrictedModels = list(list(name = "Model 1")),
          simpleMainEffectFactor = ~ Alcohol,
          simpleMainEffectModeratorFactorOne = ~ Facetype))

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "anova")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_contrastContainer"]][["collection"]][["anovaContainer_contrastContainer_HelmertContrast_Alcohol"]][["collection"]][["anovaContainer_contrastContainer_HelmertContrast_Alcohol_contrastTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "helmert-contrast-alcohol-contrast")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "anova-descriptives")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Facetype ✻ Alcohol"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "facetype-alcohol")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_postHocContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer_Facetype ✻ Alcohol1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "facetype-alcohol1")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_postHocContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer_Facetype ✻ Alcohol2"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "facetype-alcohol2")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer_simpleEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "simple-effects")

})

