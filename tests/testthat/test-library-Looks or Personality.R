context("Library: Looks or Personality")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaRepeatedMeasures results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Looks or Personality.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasures(
          data = NULL,
          version = "0.96.9",
          betweenModelTerms = ~ gender,
          betweenSubjectFactors = ~ gender,
          contrasts = list(optionKey = "variable", types = list("unknown", "unknown", "nominal"), value = list(list(contrast = "repeated", variable = "Looks"), list(contrast = "repeated", variable = "Charisma"), list(variable = "gender"))),
          descriptivePlotHorizontalAxis = list("Looks"),
          descriptivePlotSeparateLines = list("Charisma"),
          descriptivePlotSeparatePlot = ~ gender,
          descriptivePlotYAxisLabel = "Mean Rating of Date",
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          effectSizePartialEtaSquared = TRUE,
          homogeneityTests = TRUE,
          plotWidthDescriptivesPlotLegend = 450,
          postHocCorrectionBonferroni = TRUE,
          postHocCorrectionHolm = FALSE,
          postHocEffectSize = TRUE,
          postHocTerms = list("Looks", "Charisma", "gender"),
          repeatedMeasuresCells = list("att_high", "att_some", "att_none", "av_high", "av_some", "av_none", "ug_high", "ug_some", "ug_none"),
          repeatedMeasuresFactors = list(list(levels = list("Attractive", "Average", "Ugly"), name = "Looks"), list(levels = list("High", "Some", "None"), name = "Charisma")),
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          sphericityCorrectionGreenhouseGeisser = TRUE,
          sphericityCorrectionHuynhFeldt = TRUE,
          sphericityTests = TRUE,
          withinModelTerms = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Looks"), list(components = "Charisma"), list(components = list("Looks", "Charisma"))))))

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer_rmAnovaLevenesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "rm-anova-levenes")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer_sphericityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "sphericity")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "between")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_contrastContainer"]][["collection"]][["rmAnovaContainer_contrastContainer_repeatedContrast_Charisma"]][["collection"]][["rmAnovaContainer_contrastContainer_repeatedContrast_Charisma_contrastTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "repeated-contrast-charisma-contrast")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_contrastContainer"]][["collection"]][["rmAnovaContainer_contrastContainer_repeatedContrast_Looks"]][["collection"]][["rmAnovaContainer_contrastContainer_repeatedContrast_Looks_contrastTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "repeated-contrast-looks-contrast")

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_gender: Female"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_gender-female")

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_gender: Male"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_gender-male")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_tableDescriptives"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "rm-anova-descriptives")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Charisma1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "charisma1")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Looks1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "looks1")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_gender1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "gender1")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "within-anova")

})

