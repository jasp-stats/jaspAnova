context("Library: Pain Thresholds")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Anova (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Pain Thresholds.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = `Pain Tolerance` ~ `Hair Color`,
          contrasts = list(optionKey = "variable", types = "nominal", value = list(list(variable = "Hair Color"))),
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          plotHeightDescriptivesPlotNoLegend = 291,
          plotWidthDescriptivesPlotLegend = 450,
          plotWidthDescriptivesPlotNoLegend = 549,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1"))))

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-anova")

})

test_that("AnovaBayesian (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Pain Thresholds.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaBayesian(
          data = NULL,
          version = "0.96.9",
          formula = `Pain Tolerance` ~ `Hair Color`,
          bayesFactorOrder = "nullModelTop",
          descriptivePlotHorizontalAxis = ~ `Hair Color`))

  plotName <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_")

  snapshotTableNode <- results[["results"]][["tableModelComparison"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-table-model-comparison")

})

