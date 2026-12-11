context("Other: alien_scents")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

test_that("AnovaRepeatedMeasures results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("jaspfiles", "other", "alien_scents.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasures(
          data = NULL,
          version = "0.96.8",
          barPlotErrorBars = TRUE,
          contrastCi = TRUE,
          contrastEffectSize = TRUE,
          contrasts = list(optionKey = "variable", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(contrast = "simple", variable = "Entity"), list(contrast = "simple", variable = "Scent"), list(variable = list("Entity", "Scent")))),
          descriptivePlotHorizontalAxis = list("Scent"),
          descriptivePlotSeparateLines = list("Entity"),
          descriptivePlotYAxisLabel = "Vocalizations",
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeOmegaSquared = FALSE,
          effectSizePartialOmegaSquared = TRUE,
          labelYAxisTwo = "Vocalizations",
          marginalMeanCiCorrection = "bonferroni",
          marginalMeanTerms = list(list("Entity", "Scent")),
          postHocCi = TRUE,
          postHocConditionalTable = TRUE,
          postHocEffectSize = TRUE,
          postHocLetterTable = TRUE,
          postHocTerms = list(list("Entity", "Scent")),
          qqPlot = TRUE,
          qqPlotCi = TRUE,
          rainCloudHorizontalAxis = list("Entity"),
          repeatedMeasuresCells = list("human_none", "human_human", "human_fox", "shapeshifter_none", "shapeshifter_human", "shapeshifter_fox", "alien_none", "alien_human", "alien_fox"),
          repeatedMeasuresFactors = list(list(levels = list("Human", "Shapeshifter", "Alien"), name = "Entity"), list(levels = list("None", "Human", "Fox"), name = "Scent")),
          restrictedModels = list(list(name = "Model 1")),
          simpleMainEffectFactor = list("Scent"),
          simpleMainEffectModeratorFactorOne = list("Entity"),
          withinModelTerms = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Entity"), list(components = "Scent"), list(components = list("Entity", "Scent"))))))

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer_qqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_q-q-plot")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "between")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_contrastContainer"]][["collection"]][["rmAnovaContainer_contrastContainer_simpleContrast_Entity"]][["collection"]][["rmAnovaContainer_contrastContainer_simpleContrast_Entity_contrastTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "simple-contrast-entity-contrast")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_contrastContainer"]][["collection"]][["rmAnovaContainer_contrastContainer_simpleContrast_Scent"]][["collection"]][["rmAnovaContainer_contrastContainer_simpleContrast_Scent_contrastTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "simple-contrast-scent-contrast")

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_")

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerRainCloudPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerRainCloudPlots_rainCloudPlotSingle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_dependent")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_tableDescriptives"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "rm-anova-descriptives")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_marginalMeansContainer"]][["collection"]][["rmAnovaContainer_marginalMeansContainer_Entity:Scent"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "entity-scent")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Entity:Scent1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "entity-scent1")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Entity:Scent2"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "entity-scent2")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Entity:ScentLetterTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "entity-scent-letter")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_simpleEffectsContainer"]][["collection"]][["rmAnovaContainer_simpleEffectsContainer_simpleEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "simple-effects")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "within-anova")

})

