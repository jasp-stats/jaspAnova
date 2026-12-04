context("Library: Beer Goggles")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Anova results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Beer Goggles.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = Attractiveness ~ FaceType * Alcohol,
          contrasts = list(optionKey = "variable", types = list("nominal", "nominal"), value = list(list(variable = "FaceType"), list(variable = "Alcohol"))),
          descriptivePlotHorizontalAxis = ~ Alcohol,
          descriptivePlotSeparateLines = ~ FaceType,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          homogeneityTests = TRUE,
          plotWidthDescriptivesPlotLegend = 450,
          qqPlot = TRUE,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          simpleMainEffectFactor = ~ Alcohol,
          simpleMainEffectModeratorFactorOne = ~ FaceType))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1, 15.5826086956522, 21.3333333333333, 0.000295223592290035,
     21.3333333333333, "FaceType", "FALSE", 2, 6.04130434782608,
     8.27083333333333, 0.00494338949698302, 16.5416666666667, "Alcohol",
     "TRUE", 2, 8.50652173913045, 11.6458333333333, 0.000791273868880286,
     23.2916666666667, "FaceType <unicode> Alcohol", "TRUE", 42,
     "", 1.36904761904762, "", 57.5, "Residuals"))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_leveneTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(0.701598903608954, 5, 42, 0.62534320110588))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_qqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_q-q-plot")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_")

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer_simpleEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 2, 14.3347826086957, 19.625, 1.79619834116911e-05, 39.25,
     0, "FALSE", 2, 0.21304347826087, 0.291666666666668, 0.808988904940452,
     0.583333333333336, 1))

})

