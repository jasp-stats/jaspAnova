context("Library: Alcohol Attitudes")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaRepeatedMeasures results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Alcohol Attitudes.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasures(
          data = NULL,
          version = "0.96.9",
          contrasts = list(optionKey = "variable", types = list("unknown", "unknown"), value = list(list(variable = "Drink"), list(variable = "Imagery"))),
          descriptivePlotHorizontalAxis = list("Drink"),
          descriptivePlotSeparateLines = list("Imagery"),
          descriptivePlotYAxisLabel = "Alcohol Attitudes",
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          plotWidthDescriptivesPlotLegend = 450,
          postHocCorrectionBonferroni = TRUE,
          postHocCorrectionHolm = FALSE,
          postHocTerms = list("Drink", "Imagery"),
          repeatedMeasuresCells = list("beerpos", "beerneut", "beerneg", "winepos", "wineneut", "wineneg", "waterpos", "waterneu", "waterneg"),
          repeatedMeasuresFactors = list(list(levels = list("Beer", "Wine", "Water"), name = "Drink"), list(levels = list("Positive", "Neutral", "Negative"), name = "Imagery")),
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          simpleMainEffectFactor = list("Imagery"),
          simpleMainEffectModeratorFactorOne = list("Drink"),
          sphericityCorrectionGreenhouseGeisser = TRUE,
          sphericityCorrectionHuynhFeldt = TRUE,
          sphericityTests = TRUE,
          withinModelTerms = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Drink"), list(components = "Imagery"), list(components = list("Drink", "Imagery"))))))

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer_sphericityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "sphericity")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "between")

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Drink1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "drink1")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Imagery1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "imagery1")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_simpleEffectsContainer"]][["collection"]][["rmAnovaContainer_simpleEffectsContainer_simpleEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "simple-effects")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "within-anova")

})

