context("Library: Bugs")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaRepeatedMeasures results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Bugs.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasures(
          data = NULL,
          version = "0.96.9",
          betweenModelTerms = ~ Gender,
          betweenSubjectFactors = ~ Gender,
          contrasts = list(optionKey = "variable", types = list("unknown", "unknown", "nominal"), value = list(list(variable = "Disgustingness"), list(variable = "Frighteningness"), list(variable = "Gender"))),
          descriptivePlotHorizontalAxis = list("Disgustingness"),
          descriptivePlotSeparateLines = list("Frighteningness"),
          descriptivePlotSeparatePlot = ~ Gender,
          descriptivePlotYAxisLabel = "Hostility",
          effectSizeEstimates = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          homogeneityTests = TRUE,
          plotWidthDescriptivesPlotLegend = 450,
          postHocCorrectionHolm = FALSE,
          postHocCorrectionTukey = TRUE,
          repeatedMeasuresCells = list("Lo D, Lo F", "Lo D, Hi F", "Hi D, Lo F", "Hi D, Hi F"),
          repeatedMeasuresFactors = list(list(levels = list("Low", "High"), name = "Disgustingness"), list(levels = list("Low", "High"), name = "Frighteningness")),
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          sphericityCorrectionGreenhouseGeisser = TRUE,
          sphericityCorrectionHuynhFeldt = TRUE,
          withinModelTerms = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Disgustingness"), list(components = "Frighteningness"), list(components = list("Disgustingness", "Frighteningness"))))))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer_rmAnovaLevenesTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 0.69988207979839, "Lo D, Lo F", 1, 90, 0.405039135013071,
     "FALSE", 0.745082794031175, "Lo D, Hi F", 1, 90, 0.390331976908317,
     "FALSE", 0.45530778500491, "Hi D, Lo F", 1, 90, 0.501554824145941,
     "FALSE", 0.00934479311381642, "Hi D, Hi F", 1, 90, 0.923204619613278
    ))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1.03509590108204, 18.2565149716808, 0.311692008409897,
     18.2565149716808, "Gender", 0.00627855110737578, 1, "TRUE",
     "", 17.6375106428267, "", 1587.37595785441, "Residuals", "",
     90))

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_Gender: Female"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_gender-female")

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_Gender: Male"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_gender-male")

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 10.7756932882225, 49.526829219319, 49.526829219319, "Disgustingness",
     "None", 0.0170326444516994, 1, 0.00146508060006875, "TRUE",
     0.435070700108245, 1.99965530627543, 1.99965530627543, "Disgustingness <unicode> Gender",
     "None", 0.00068769631318247, 1, 0.511195620172033, "TRUE", "",
     4.59616174055829, 413.654556650246, "Residuals", "None", "",
     90, "", "TRUE", 29.7484987437052, 133.091401100045, 133.091401100045,
     "Frighteningness", "None", 0.0457711214355578, 1, 4.28046241594826e-07,
     "TRUE", 0.902359380515813, 4.03705327395826, 4.03705327395826,
     "Frighteningness <unicode> Gender", "None", 0.00138837260797382,
     1, 0.34469380449879, "TRUE", "", 4.4738863042024, 402.649767378216,
     "Residuals", "None", "", 90, "", "TRUE", 4.26884981486433, 12.7469840228696,
     12.7469840228696, "Disgustingness <unicode> Frighteningness",
     "None", 0.00438378248951864, 1, 0.0416914693885677, "TRUE",
     5.24986194311591, 15.6763318489565, 15.6763318489565, "Disgustingness <unicode> Frighteningness <unicode> Gender",
     "None", 0.00539120696598066, 1, 0.0242828422421798, "TRUE",
     "", 2.98604649394879, 268.744184455391, "Residuals", "None",
     "", 90, ""))

})

