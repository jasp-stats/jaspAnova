context("Library: Alcohol Attitudes")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaRepeatedMeasures results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Alcohol Attitudes.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasures(
          data = NULL,
          version = "0.96.9",
          contrasts = list(optionKey = "variable", types = list("unknown", "unknown"), value = list(list(variable = "Drink"), list(variable = "Imagery"))),
          descriptivePlotHorizontalAxis = list("Drink"),
          descriptivePlotSeparateLines = list("Imagery"),
          descriptivePlotYAxisLabel = "Alcohol Attitudes",
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          plotWidthDescriptivesPlotLegend = 450,
          postHocCorrectionBonferroni = TRUE,
          postHocCorrectionHolm = FALSE,
          postHocTerms = list("Drink", "Imagery"),
          repeatedMeasuresCells = list("beerpos", "beerneut", "beerneg", "winepos", "wineneut", "wineneg", "waterpos", "waterneu", "waterneg"),
          repeatedMeasuresFactors = list(list(levels = list("Beer", "Wine", "Water"), name = "Drink"), list(levels = list("Positive", "Neutral", "Negative"), name = "Imagery")),
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          simpleMainEffectFactor = list("Imagery"),
          simpleMainEffectModeratorFactorOne = list("Drink"),
          sphericityCorrectionGreenhouseGeisser = TRUE,
          sphericityCorrectionHuynhFeldt = TRUE,
          sphericityTests = TRUE,
          withinModelTerms = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Drink"), list(components = "Imagery"), list(components = list("Drink", "Imagery"))))))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer_sphericityTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("FALSE", 0.577114320365429, 0.590744227025686, 0.5, 0.267241056560857,
     23.7528754979348, "Drink", 2, 6.95230186958065e-06, "FALSE",
     0.747440723179836, 0.796842044848417, 0.5, 0.662101262364056,
     7.42206186804271, "Imagery", 2, 0.0244523015633458, "FALSE",
     0.798397939908784, 0.97858783367844, 0.25, 0.595043993796251,
     9.04133890303752, "Drink <unicode> Imagery", 9, 0.435658665786593
    ))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "", 101.058187134503, "", 1920.10555555556, "Residuals",
     19))

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_")

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Drink1"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 2.84948954082566, 0.703009687611414, "Beer", "Wine", 19,
     3.5, 1.22829017262715, "FALSE", 3.3351289023547, 0.0660988675936688,
     "Beer", "Water", 19, 8.31666666666667, 2.49365674016224, "TRUE",
     1.1164571680934, 0.00112213065327868, "Wine", "Water", 19, 4.81666666666667,
     4.31424223366509))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Imagery1"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1.11255461788524, 8.64627761186185e-10, "Positive", "Neutral",
     19, 13.2666666666667, 11.9245082024684, "FALSE", 1.91462133431161,
     5.36180351283326e-11, "Positive", "Negative", 19, 26.85, 14.0236607201777,
     "TRUE", 1.97985098972637, 4.54655986206156e-06, "Neutral", "Negative",
     19, 13.5833333333333, 6.86078568731614))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_simpleEffectsContainer"]][["collection"]][["rmAnovaContainer_simpleEffectsContainer_simpleEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 2, 17.5738771897633, 1428.21666666667, 2856.43333333333,
     "Beer", 3.94520318697165e-06, "FALSE", 2, 138.919888041234,
     7140.11666666666, 14280.2333333333, "Wine", 3.35752068509334e-18,
     "FALSE", 2, 110.990423290557, 3558.21666666667, 7116.43333333333,
     "Water", 1.35519757822087e-16))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 1, 1, 1, 1, 1, "TRUE", 5.10598105687077, 1046.17222222222,
     2092.34444444444, "Drink", "None", 2, 0.0108629307294978, "FALSE",
     5.10598105687077, 1812.76427443316, 2092.34444444444, "Drink",
     "Greenhouse-Geisser", 1.15422864073086, 0.0297686804863522,
     "FALSE", 5.10598105687077, 1770.93939197604, 2092.34444444444,
     "Drink", "Huynh-Feldt", 1.18148845405137, 0.028813909529067,
     "TRUE", "", 204.891520467836, 7785.87777777778, "Residuals",
     "None", 38, "", 0, "", 355.027614525488, 7785.87777777778, "Residuals",
     "Greenhouse-Geisser", 21.9303441738863, "", 0, "", 346.836263638895,
     7785.87777777778, "Residuals", "Huynh-Feldt", 22.4482806269761,
     "", 1, 1, 1, 1, 1, 1, "TRUE", 122.564824909945, 10814.3388888889,
     21628.6777777778, "Imagery", "None", 2, 2.68019659683573e-17,
     "FALSE", 122.564824909945, 14468.4903478117, 21628.6777777778,
     "Imagery", "Greenhouse-Geisser", 1.49488144635967, 1.75728558571484e-13,
     "FALSE", 122.564824909945, 13571.4963320567, 21628.6777777778,
     "Imagery", "Huynh-Feldt", 1.59368408969683, 3.14280380271787e-14,
     "TRUE", "", 88.2336257309941, 3352.87777777778, "Residuals",
     "None", 38, "", 0, "", 118.047656482539, 3352.87777777778, "Residuals",
     "Greenhouse-Geisser", 28.4027474808338, "", 0, "", 110.729129193702,
     3352.87777777778, "Residuals", "Huynh-Feldt", 30.2799977042398,
     "", "TRUE", 17.1549223629789, 656.105555555555, 2624.42222222222,
     "Drink <unicode> Imagery", "None", 4, 4.58904028152486e-10,
     "FALSE", 17.1549223629789, 821.777615847198, 2624.42222222222,
     "Drink <unicode> Imagery", "Greenhouse-Geisser", 3.19359175963514,
     1.90024850184095e-08, "FALSE", 17.1549223629789, 670.4615906467,
     2624.42222222222, "Drink <unicode> Imagery", "Huynh-Feldt",
     3.91435133471376, 6.80963952075067e-10, "TRUE", "", 38.2459064327485,
     2906.68888888889, "Residuals", "None", 76, "", 0, "", 47.9033130234756,
     2906.68888888889, "Residuals", "Greenhouse-Geisser", 60.6782434330676,
     "", 0, "", 39.0827528367944, 2906.68888888889, "Residuals",
     "Huynh-Feldt", 74.3726753595614, ""))

})

