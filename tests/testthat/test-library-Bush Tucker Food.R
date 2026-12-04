context("Library: Bush Tucker Food")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaRepeatedMeasures results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Bush Tucker Food.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasures(
          data = NULL,
          version = "0.96.9",
          contrasts = list(optionKey = "variable", types = "unknown", value = list(list(contrast = "repeated", variable = "Animal"))),
          descriptivePlotHorizontalAxis = list("Animal"),
          descriptivePlotYAxisLabel = "Seconds to Retch ",
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeOmegaSquared = FALSE,
          plotHeightDescriptivesPlotNoLegend = 386,
          plotWidthDescriptivesPlotLegend = 450,
          plotWidthDescriptivesPlotNoLegend = 571,
          postHocCorrectionBonferroni = TRUE,
          postHocCorrectionHolm = FALSE,
          postHocTerms = list("Animal"),
          repeatedMeasuresCells = list("Stick Insect", "Kangaroo Testicle", "Fish Eye", "Witchetty Grub"),
          repeatedMeasuresFactors = list(list(levels = list("Stick Insect", "Kangaroo Testicle", "Fish Eye", "Witchetty Grub"), name = "Animal")),
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          sphericityCorrectionGreenhouseGeisser = TRUE,
          sphericityCorrectionHuynhFeldt = TRUE,
          sphericityTests = TRUE,
          withinModelTerms = list(optionKey = "components", types = "unknown", value = list(list(components = "Animal")))))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer_sphericityTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("FALSE", 0.532845552798474, 0.66576361409737, 0.333333333333333,
     0.136248029372535, 11.4059814340564, "Animal", 5, 0.0468458123067897
    ))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "", 2.48214285714286, "", 17.375, "Residuals", 7))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_contrastContainer"]][["collection"]][["rmAnovaContainer_contrastContainer_repeatedContrast_Animal"]][["collection"]][["rmAnovaContainer_contrastContainer_repeatedContrast_Animal_contrastTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Stick Insect - Kangaroo Testicle", 0.811469126250126, 7, 3.875,
     0.00202328287588719, 4.77528950227193, "Kangaroo Testicle - Fish Eye",
     1.20174723988509, 7, 0.125, 0.920074728368496, 0.104015217053423,
     "Fish Eye - Witchetty Grub", 1.82186619392628, 7, -1.625, 0.4020421326867,
     -0.891942561653215))

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_")

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_tableDescriptives"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Stick Insect", 8.125, 8, 2.23207142742853, 0.789156421213727,
     0.27471648337582, "Kangaroo Testicle", 4.25, 8, 1.83225076262581,
     0.647798469543466, 0.43111782650019, "Fish Eye", 4.125, 8, 2.74837614393871,
     0.971697704315199, 0.666273004591203, "Witchetty Grub", 5.75,
     8, 2.91547594742265, 1.03077640640442, 0.507039295203939))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Animal1"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 0.811469126250126, 0.0121396972553231, "Stick Insect",
     "Kangaroo Testicle", 7, 3.875, 4.77528950227193, "FALSE", 0.7319250547114,
     0.00564485983507569, "Stick Insect", "Fish Eye", 7, 4, 5.46504040851178,
     "FALSE", 1.79222029098785, 1, "Stick Insect", "Witchetty Grub",
     7, 2.375, 1.32517191772833, "TRUE", 1.20174723988509, 1, "Kangaroo Testicle",
     "Fish Eye", 7, 0.125, 0.104015217053423, "FALSE", 1.33630620956212,
     1, "Kangaroo Testicle", "Witchetty Grub", 7, -1.5, -1.12249721603218,
     "TRUE", 1.82186619392628, 1, "Fish Eye", "Witchetty Grub", 7,
     -1.625, -0.891942561653215))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 1, 1, 1, 1, 1, "TRUE", 3.79380603096984, 27.7083333333333,
     83.1249999999999, "Animal", "None", 3, 0.0255702968630395, "FALSE",
     3.79380603096984, 52.0006842279357, 83.1249999999999, "Animal",
     "Greenhouse-Geisser", 1.59853665839542, 0.0625841206869633,
     "FALSE", 3.79380603096984, 41.6188760494214, 83.1249999999999,
     "Animal", "Huynh-Feldt", 1.99729084229211, 0.0483306135519432,
     "TRUE", "", 7.30357142857143, 153.375, "Residuals", "None",
     21, "", 0, "", 13.7067324484806, 153.375, "Residuals", "Greenhouse-Geisser",
     11.1897566087679, "", 0, "", 10.9702171670548, 153.375, "Residuals",
     "Huynh-Feldt", 13.9810358960448, ""))

})

