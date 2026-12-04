context("Library: Viagra")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Anova (analysis 3) results match", {

  # Run the R syntax of analysis 3 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Viagra.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = partnerLibido ~ dose,
          contrasts = list(optionKey = "variable", types = "nominal", value = list(list(variable = "dose"))),
          descriptivePlotHorizontalAxis = ~ dose,
          descriptives = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          plotWidthDescriptivesPlotLegend = 450,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1"))))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 2, 1.97925370754266, 6.38472222222222, 0.157717769133386,
     12.7694444444444, "dose", "TRUE", 27, "", 3.22582304526749,
     "", 87.0972222222222, "Residuals"))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-1_")

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(3.44444444444444, 9, 2.06827894099848, 0.689426313666159, 0.600468079644719,
     "Placebo", 3.125, 8, 1.7268882005338, 0.610547178474241, 0.552604224170815,
     "Low Dose", 2, 13, 1.63299316185545, 0.452910813657838, 0.816496580927726,
     "High Dose"))

})

test_that("Anova (analysis 4) results match", {

  # Run the R syntax of analysis 4 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Viagra.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = libido ~ dose,
          contrasts = list(optionKey = "variable", types = "nominal", value = list(list(variable = "dose"))),
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          plotWidthDescriptivesPlotLegend = 450,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1"))))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 2, 2.41589915890078, 8.42190170940172, 0.108339034329675,
     16.8438034188034, "dose", "TRUE", 27, "", 3.48603197214308,
     "", 94.1228632478633, "Residuals"))

})

test_that("Ancova (analysis 5) results match", {

  # Run the R syntax of analysis 5 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Viagra.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Ancova(
          data = NULL,
          version = "0.96.9",
          formula = libido ~ dose + partnerLibido,
          covariates = "partnerLibido",
          contrasts = list(optionKey = "variable", types = "nominal", value = list(list(contrast = "simple", variable = "dose"))),
          descriptivePlotHorizontalAxis = ~ dose,
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          effectSizePartialEtaSquared = TRUE,
          homogeneityTests = TRUE,
          marginalMeanCiCorrection = "sidak",
          marginalMeanComparedToZero = TRUE,
          marginalMeanTerms = ~ dose,
          plotWidthDescriptivesPlotLegend = 450,
          postHocTypeStandardEffectSize = TRUE,
          qqPlot = TRUE,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1"))))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 2, 4.14192880386377, 12.592597104191, 0.0274465428639958,
     25.1851942083821, "dose", 0.211093825055516, 0.241625598335829,
     "FALSE", 1, 4.95868113327519, 15.0757477099169, 0.034833380647441,
     15.0757477099169, "partnerLibido", 0.126359845523809, 0.160170942422527,
     "TRUE", 26, "", 3.0402736745364, "", 79.0471155379463, "Residuals",
     "", ""))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_leveneTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(4.61793805846833, 2, 27, 0.0188381162291259))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_qqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-5_figure-1_q-q-plot")

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_contrastContainer"]][["collection"]][["anovaContainer_contrastContainer_simpleContrast_dose"]][["collection"]][["anovaContainer_contrastContainer_simpleContrast_dose_contrastTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "Low Dose - Placebo", 0.849355306996752, 26, 1.78568011481422,
     0.0453535580857103, 2.1023947223315, "FALSE", "High Dose - Placebo",
     0.802810905470398, 26, 2.22488132183556, 0.0101750138508479,
     2.77136409916095))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-5_figure-2_")

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(3.22222222222222, 9, 1.7873008824606, 0.5957669608202, 0.554679584211911,
     "Placebo", 4.875, 8, 1.45773797371133, 0.515388203202208, 0.299023174094631,
     "Low Dose", 4.84615384615385, 13, 2.11526806205714, 0.586669804546028,
     0.436483885821315, "High Dose"))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_dose"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 0.59620445705692, 26, "Placebo", 1.40515503755062, 2.92637006325413,
     0.000128401346146556, 4.90833308710866, 4.44758508895765, "FALSE",
     0.620797059348148, 26, "Low Dose", 3.12808715428506, 4.71205017806836,
     1.40156663386293e-07, 7.59032296805035, 6.29601320185166, "FALSE",
     0.502632306147453, 26, "High Dose", 3.8687856009694, 5.15125138508969,
     3.80521281151402e-10, 10.248548137649, 6.43371716920998))

})

