context("Library: Facebook Friends")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Anova (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Facebook Friends.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = Score ~ Friends,
          contrasts = list(optionKey = "variable", types = "nominal", value = list(list(contrast = "polynomial", variable = "Friends"))),
          descriptivePlotHorizontalAxis = ~ Friends,
          effectSizeEstimates = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          plotWidthDescriptivesPlotLegend = 450,
          postHocCorrectionTukey = FALSE,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1"))))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 4, 4.14201087261428, 4.97255742764698, 0.00343956128050642,
     19.8902297105879, "Friends", 0.113816488105394, "TRUE", 129,
     "", 1.2005177148433, "", 154.866785214785, "Residuals", ""
    ))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_contrastContainer"]][["collection"]][["anovaContainer_contrastContainer_polynomialContrast_Friends"]][["collection"]][["anovaContainer_contrastContainer_polynomialContrast_Friends_contrastTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "linear", 0.224756069680757, 129, -0.0393710413447792,
     0.861218889370285, -0.175172316372598, "FALSE", "quadratic",
     0.221979397634141, 129, -0.746793590488239, 0.00101104581686936,
     -3.36424730604539, "FALSE", "cubic", 0.203168749835474, 129,
     0.35355906982324, 0.0842044784954647, 1.74022368159253, "FALSE",
     "quartic", 0.206736191068175, 129, -0.234915556272785, 0.257935092178219,
     -1.13630591266585))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_")

})

