context("Library: Pain Thresholds")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Anova (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Pain Thresholds.jasp")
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

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 3, 6.79140704626409, 453.575438596491, 0.00411422733307741,
     1360.72631578947, "Hair Color", "TRUE", 15, "", 66.7866666666666,
     "", 1001.8, "Residuals"))

})

test_that("AnovaBayesian (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Pain Thresholds.jasp")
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

  table <- results[["results"]][["tableModelComparison"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 0.0835502922057163, "Null model", 0.5, 0.0771079042723879,
     "", 11.9688390501115, 11.9688390501115, "Hair Color", 0.5, 0.922892095727612,
     0.00405715936773665))

})

