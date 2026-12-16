context("Library: Bugs")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaRepeatedMeasures results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Bugs.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasures(
          data = NULL,
          version = "0.96.9",
          betweenModelTerms = ~ Gender,
          betweenSubjectFactors = ~ Gender,
          contrasts = list(optionKey = "variable", types = list("unknown", "unknown", "nominal"), value = list(list(variable = "Disgustingness"), list(variable = "Frighteningness"), list(variable = "Gender"))),
          descriptivePlotHorizontalAxis = list("Disgustingness"),
          descriptivePlotSeparateLines = list("Frighteningness"),
          descriptivePlotSeparatePlot = ~ Gender,
          descriptivePlotYAxisLabel = "Hostility",
          effectSizeEstimates = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          homogeneityTests = TRUE,
          plotWidthDescriptivesPlotLegend = 450,
          postHocCorrectionHolm = FALSE,
          postHocCorrectionTukey = TRUE,
          repeatedMeasuresCells = list("Lo D, Lo F", "Lo D, Hi F", "Hi D, Lo F", "Hi D, Hi F"),
          repeatedMeasuresFactors = list(list(levels = list("Low", "High"), name = "Disgustingness"), list(levels = list("Low", "High"), name = "Frighteningness")),
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          sphericityCorrectionGreenhouseGeisser = TRUE,
          sphericityCorrectionHuynhFeldt = TRUE,
          withinModelTerms = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Disgustingness"), list(components = "Frighteningness"), list(components = list("Disgustingness", "Frighteningness"))))))

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer_rmAnovaLevenesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "rm-anova-levenes")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "between")

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_Gender: Female"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_gender-female")

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_Gender: Male"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_gender-male")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "within-anova")

})

