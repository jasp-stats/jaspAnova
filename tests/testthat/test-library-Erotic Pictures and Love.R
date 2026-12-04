context("Library: Erotic Pictures and Love")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Anova (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Erotic Pictures and Love.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = AveragePleasantness ~ Gender * Condition,
          contrasts = list(optionKey = "variable", types = list("nominal", "nominal"), value = list(list(variable = "Gender"), list(variable = "Condition"))),
          descriptivePlotHorizontalAxis = ~ Condition,
          descriptivePlotSeparateLines = ~ Gender,
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeOmegaSquared = FALSE,
          effectSizePartialEtaSquared = TRUE,
          marginalMeanCiCorrection = "sidak",
          marginalMeanTerms = ~ Gender + Condition,
          plotWidthDescriptivesPlotLegend = 450,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          simpleMainEffectFactor = ~ Condition,
          simpleMainEffectModeratorFactorOne = ~ Gender))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1, 10.1847121042168, 14.2347131307829, 0.00162397421995905,
     14.2347131307829, "Gender", 0.0444388808080075, "FALSE", 1,
     0.121059616179637, 0.169199569944283, 0.728222276672542, 0.169199569944283,
     "Condition", 0.000552478234596388, "TRUE", 1, 22.290869506616,
     31.1549437642936, 4.18113929201243e-06, 31.1549437642936, "Gender <unicode> Condition",
     0.0923817364171121, "TRUE", 219, "", 1.39765493468286, "", 306.086430695547,
     "Residuals", ""))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_")

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Abstract Art", "Female", 4.90409482758621, 58, 1.08102500683905,
     0.141945537480193, 0.220433136969159, "Nudes", "Female", 4.20121951219512,
     41, 1.59053058383351, 0.24839914467616, 0.378587831275319, "Abstract Art",
     "Male", 4.658203125, 64, 0.925751032383077, 0.115718879047885,
     0.198735651396283, "Nudes", "Male", 5.47291666666667, 60, 1.19527265936521,
     0.154309036796617, 0.218397745144767))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Condition"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "Abstract Art", 0.107163260061765, 4.53982789707654, 4.78114897629311,
     5.02247005550968, "FALSE", "Nudes", 0.119774155872358, 4.56734851818314,
     4.8370680894309, 5.10678766067866))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Gender"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "Female", 0.120609539032165, 4.28105639826166, 4.55265716989067,
     4.82425794151967, "FALSE", "Male", 0.106222181376821, 4.82635803288312,
     5.06555989583334, 5.30476175878355))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer_simpleEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1, 8.4905001944052, 11.8667894946362, 0.00394032599917693,
     11.8667894946362, "Female", "FALSE", 1, 14.7068426839592, 20.5550912508401,
     0.0001642139179678, 20.5550912508401, "Male"))

})

test_that("Anova (analysis 3) results match", {

  # Run the R syntax of analysis 3 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Erotic Pictures and Love.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = PartnerAttractiveness ~ Gender * Condition,
          contrasts = list(optionKey = "variable", types = list("nominal", "nominal"), value = list(list(variable = "Gender"), list(variable = "Condition"))),
          descriptivePlotHorizontalAxis = ~ Condition,
          descriptivePlotSeparateLines = ~ Gender,
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeOmegaSquared = FALSE,
          effectSizePartialEtaSquared = TRUE,
          marginalMeanTerms = ~ Gender + Condition,
          plotWidthDescriptivesPlotLegend = 450,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          simpleMainEffectFactor = ~ Gender,
          simpleMainEffectModeratorFactorOne = ~ Condition))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1, 0.0608989614302314, 1.28171061705507, 0.805311865123079,
     1.28171061705507, "Gender", 0.000278000143882153, "FALSE", 1,
     0.0849050407942519, 1.7869548128856, 0.771032916477398, 1.7869548128856,
     "Condition", 0.000387544001620935, "TRUE", 1, 0.0260014017917876,
     0.547238769794603, 0.872045550430907, 0.547238769794603, "Gender <unicode> Condition",
     0.000118713767431152, "TRUE", 219, "", 21.046510268052, "",
     4609.18574870339, "Residuals", ""))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-1_")

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Abstract Art", "Female", 21.5689655172414, 58, 5.08907349981402,
     0.668228087821523, 0.235944254987381, "Nudes", "Female", 21.4878048780488,
     41, 4.6212657963999, 0.721720464110918, 0.215064583033367, "Abstract Art",
     "Male", 21.515625, 64, 4.18990543326249, 0.523738179157811,
     0.194737797914887, "Nudes", "Male", 21.2333333333333, 60, 4.4583445535526,
     0.575569806918791, 0.209969131250515))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Condition"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "Abstract Art", 0.41584930853281, 20.7227164169693, 21.5422952586207,
     22.3618741002721, "FALSE", "Nudes", 0.464786157783119, 20.4445428120428,
     21.3605691056911, 22.2765953993394))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Gender"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "Female", 0.46802787989166, 20.6059699385803, 21.5283851976451,
     22.4508004567098, "FALSE", "Male", 0.412197432692306, 20.5620976441157,
     21.3744791666667, 22.1868606892177))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer_simpleEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1, 0.00411322518917795, 0.0865690361788438, 0.94892168806266,
     0.0865690361788438, "Abstract Art", "FALSE", 1, 0.0749397241204885,
     1.57721967318685, 0.784533833400445, 1.57721967318685, "Nudes"
    ))

})

test_that("Anova (analysis 4) results match", {

  # Run the R syntax of analysis 4 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Erotic Pictures and Love.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = LoveForPartner ~ Gender * Condition,
          contrasts = list(optionKey = "variable", types = list("nominal", "nominal"), value = list(list(variable = "Gender"), list(variable = "Condition"))),
          descriptivePlotHorizontalAxis = ~ Condition,
          descriptivePlotSeparateLines = ~ Gender,
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeOmegaSquared = FALSE,
          effectSizePartialEtaSquared = TRUE,
          marginalMeanTerms = ~ Gender + Condition,
          plotWidthDescriptivesPlotLegend = 450,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          simpleMainEffectFactor = ~ Gender,
          simpleMainEffectModeratorFactorOne = ~ Condition))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1, 2.37400166924256, 675.312021012811, 0.124814102363975,
     675.312021012811, "Gender", 0.0107239407127382, "FALSE", 1,
     0.119301409362044, 33.9366551042331, 0.73012493823114, 33.9366551042331,
     "Condition", 0.000544458697133042, "TRUE", 1, 1.19257325802765,
     339.241150298534, 0.276011018458628, 339.241150298534, "Gender <unicode> Condition",
     0.00541604669213871, "TRUE", 219, "", 284.461476907164, "",
     62297.0634426689, "Residuals", ""))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-1_")

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Abstract Art", "Female", 95.2241379310345, 58, 15.7925622105352,
     2.07366500958063, 0.165846208258381, "Nudes", "Female", 93.5121951219512,
     41, 17.9779336287844, 2.80768152579093, 0.192252289718351, "Abstract Art",
     "Male", 89.1875, 64, 16.2117682123644, 2.02647102654555, 0.181771752906679,
     "Nudes", "Male", 92.4833333333333, 60, 17.7530056339637, 2.29190317218227,
     0.191958972434281))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Condition"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "Abstract Art", 1.52882461381381, 89.1927267699368, 92.2058189655173,
     95.2189111610977, "FALSE", "Nudes", 1.70873560109026, 89.6300934971771,
     92.9977642276423, 96.3654349581075))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Gender"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "Female", 1.72065343875162, 90.9770074617079, 94.3681665264929,
     97.7593255912779, "FALSE", "Male", 1.51539889070451, 87.8487846295342,
     90.8354166666667, 93.8220487037992))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer_simpleEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1, 3.8977585499953, 1108.76215375919, 0.0496073621872502,
     1108.76215375919, "Abstract Art", "FALSE", 1, 0.0906367550997323,
     25.7826652177428, 0.763654849159783, 25.7826652177428, "Nudes"
    ))

})

