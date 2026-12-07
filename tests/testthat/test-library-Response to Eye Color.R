context("Library: Response to Eye Color")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Anova (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Response to Eye Color.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = Score ~ Group,
          contrasts = list(optionKey = "variable", types = "nominal", value = list(list(variable = "Group"))),
          descriptivePlotHorizontalAxis = ~ Group,
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          homogeneityTests = TRUE,
          kruskalWallisFactors = ~ Group,
          plotWidthDescriptivesPlotLegend = 450,
          qqPlot = TRUE,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          vovkSellke = TRUE))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 3, 2.89411700466775, 8.13988621557606, 0.0361840573553123,
     24.4196586467282, "Group", 0.0383018394469841, 3.06311372027031,
     "TRUE", 218, "", 2.81256293454885, "", 613.13871973165, "Residuals",
     "", ""))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_leveneTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(0.51898597616043, 3, 218, 0.669641744917167, 1))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_qqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_q-q-plot")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-2_")

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Down", 3.10731707317073, 41, 1.52535081930395, 0.238219775650565,
     0.490889981094676, "Blue", 3.19402985074627, 67, 1.75472354699199,
     0.214373600734937, 0.549376063777867, "Brown", 3.72432432432432,
     37, 1.71535636164834, 0.28200284872279, 0.460581896814142, "Green",
     3.85974025974026, 77, 1.66593262486652, 0.189850642272707, 0.431617806577128
    ))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_kruskalContainer"]][["collection"]][["anovaContainer_kruskalContainer_kruskalTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(3, "Group", 0.0341205679049326, 8.66321157876209))

})

