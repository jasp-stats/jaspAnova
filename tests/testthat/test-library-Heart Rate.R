context("Library: Heart Rate")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Anova (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Heart Rate.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = `Heart Rate` ~ Gender * Group,
          contrasts = list(optionKey = "variable", types = list("nominal", "nominal"), value = list(list(variable = "Gender"), list(variable = "Group"))),
          descriptivePlotHorizontalAxis = ~ Group,
          descriptivePlotSeparateLines = ~ Gender,
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          homogeneityTests = TRUE,
          marginalMeanTerms = ~ Gender + Group,
          plotWidthDescriptivesPlotLegend = 450,
          qqPlot = TRUE,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          vovkSellke = TRUE))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1, 185.979949133977, 45030.0050000001, 3.28794519803805e-38,
     45030.0050000001, "Gender", 0.110371468211452, 1.29637319387815e+35,
     "FALSE", 1, 695.647039589045, 168432.08, 1.14992642735649e-110,
     168432.08, "Group", 0.412837972447676, 1.26376606310246e+107,
     "TRUE", 1, 7.40948082608698, 1794.005, 0.00662995269352904,
     1794.005, "Gender <unicode> Group", 0.0043972228257289, 11.0617519281231,
     "TRUE", 796, "", 242.12290201005, "", 192729.83, "Residuals",
     "", ""))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_leveneTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(5.5619041361503, 3, 796, 0.000885464662007481, 59.1039015614895
    ))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_qqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_q-q-plot")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_")

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Female", "Control", 148, 200, 16.2709470711746, 1.15052970103549,
     0.10993883156199, "Female", "Runners", 115.985, 200, 15.9715442625519,
     1.12935872540715, 0.137703532892631, "Male", "Control", 130,
     200, 17.1003541060635, 1.20917763490887, 0.131541185431258,
     "Male", "Runners", 103.975, 200, 12.4994220971939, 0.883842612583878,
     0.120215648927087))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Gender"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "Female", 0.778014945245351, 130.465296586757, 131.9925,
     133.519703413243, "FALSE", "Male", 0.778014945245351, 115.460296586757,
     116.9875, 118.514703413243))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Group"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "Control", 0.778014945245351, 137.472796586757, 139, 140.527203413243,
     "FALSE", "Runners", 0.778014945245351, 108.452796586757, 109.98,
     111.507203413243))

})

