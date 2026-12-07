context("Library: Stroop")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaRepeatedMeasures (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Stroop.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasures(
          data = NULL,
          version = "0.96.9",
          contrasts = list(optionKey = "variable", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(variable = "Preceding trial"), list(variable = "Congruency"), list(variable = list("Preceding trial", "Congruency")))),
          descriptivePlotErrorBar = FALSE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          plotWidthDescriptivesPlotLegend = 450,
          repeatedMeasuresCells = list("Congruent-Stroop", "Incongruent-Stroop", "Neutral-Stroop", "Congruent-Break", "Incongruent-Break", "Neutral-Break"),
          repeatedMeasuresFactors = list(list(levels = list("Stroop", "Break"), name = "Preceding trial"), list(levels = list("Congruent", "Incongruent", "Neutral"), name = "Congruency")),
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          withinModelTerms = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Preceding trial"), list(components = "Congruency"), list(components = list("Preceding trial", "Congruency"))))))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", "", 23134.2748538011, "", 416416.94736842, "Residuals",
     18))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 2.24249966663666, 57532.6403508772, 57532.6403508772,
     "Preceding trial", 1, 0.151594693565073, "TRUE", "", 25655.5847953216,
     461800.52631579, "Residuals", 18, "", 1, 1, 1, 1, 1, 1, "TRUE",
     22.1583891379767, 16863.8947368421, 33727.7894736842, "Congruency",
     2, 5.33251375368029e-07, "TRUE", "", 761.061403508773, 27398.2105263158,
     "Residuals", 36, "", 1, 1, 1, 1, 1, 1, "TRUE", 2.2965904987878,
     1562.24561403506, 3124.49122807011, "Preceding trial <unicode> Congruency",
     2, 0.115156771357963, "TRUE", "", 680.245614035088, 24488.8421052632,
     "Residuals", 36, ""))

})

test_that("AnovaRepeatedMeasuresBayesian (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Stroop.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasuresBayesian(
          data = NULL,
          version = "0.96.9",
          customPriorSpecification = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Preceding trial"), list(components = "Congruency"), list(components = list("Preceding trial", "Congruency")))),
          descriptivePlotCi = FALSE,
          effects = TRUE,
          legacyResults = TRUE,
          modelTerms = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Preceding trial"), list(components = "Congruency"), list(components = list("Preceding trial", "Congruency")))),
          repeatedMeasuresCells = list("Congruent-Stroop", "Incongruent-Stroop", "Neutral-Stroop", "Congruent-Break", "Incongruent-Break", "Neutral-Break"),
          repeatedMeasuresFactors = list(list(levels = list("Stroop", "Break"), name = "Preceding trial"), list(levels = list("Congruent", "Incongruent", "Neutral"), name = "Congruency")),
          singleModelTerms = list("Preceding trial", "Congruency", list("Preceding trial", "Congruency"))))

  table <- results[["results"]][["tableEffects"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(11.8199829665976, "Preceding trial", 0.4, 0.0533903557997396,
     0.6, 0.94660964420026, 0.737457869291176, "Congruency", 0.4,
     0.474791693752357, 0.6, 0.525208306247643, 0.322870975309262,
     "Preceding trial<unicode><unicode><unicode>Congruency", 0.8,
     0.925310984955741, 0.2, 0.0746890150442585))

  table <- results[["results"]][["tableModelComparison"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 3.20073980312053, "Preceding trial", 0.2, 0.4445015221538,
     "", 0.961569501339778, 2.98591246916684, "Preceding trial + Congruency",
     0.2, 0.427419107002202, 2.15061279866628, 0.168028704789037,
     0.322870975309262, "Preceding trial + Congruency + Preceding trial<unicode><unicode><unicode>Congruency",
     0.2, 0.0746890150442585, 3.32028894917161, 0.0681441346967459,
     0.124945301002013, "Null model (incl. subject)", 0.2, 0.0302901715985571,
     1.68622274019499, 0.0519687403751787, 0.0945856835167622, "Congruency",
     0.2, 0.0231001842011826, 1.76199912637302))

})

test_that("AnovaRepeatedMeasuresBayesian (analysis 3) results match", {

  # Run the R syntax of analysis 3 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Stroop.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasuresBayesian(
          data = NULL,
          version = "0.96.9",
          customPriorSpecification = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Preceding trial"), list(components = "Congruency"), list(components = list("Preceding trial", "Congruency")))),
          descriptivePlotCi = FALSE,
          effects = TRUE,
          modelTerms = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Preceding trial"), list(components = "Congruency"), list(components = list("Preceding trial", "Congruency")))),
          repeatedMeasuresCells = list("Congruent-Stroop", "Incongruent-Stroop", "Neutral-Stroop", "Congruent-Break", "Incongruent-Break", "Neutral-Break"),
          repeatedMeasuresFactors = list(list(levels = list("Stroop", "Break"), name = "Preceding trial"), list(levels = list("Congruent", "Incongruent", "Neutral"), name = "Congruency")),
          singleModelTerms = list("Preceding trial", "Congruency", list("Preceding trial", "Congruency"))))

  table <- results[["results"]][["tableEffects"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(0.92667081799759, "Preceding trial", 0.4, 0.418408951702498, 0.6,
     0.581591048297502, 6733.32062495943, "Congruency", 0.4, 9.90002858329841e-05,
     0.6, 0.999900999714167, 1.48220764564239, "Preceding trial<unicode><unicode><unicode>Congruency",
     0.8, 0.729633070936206, 0.2, 0.270366929063795))

  table <- results[["results"]][["tableModelComparison"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 2.87698719362097, "Congruency", 0.2, 0.418349942005074, "",
     0.743836911160667, 1.80706712249989, "Preceding trial + Congruency",
     0.2, 0.311184128645299, 15.1045177441823, 0.64626978975538,
     1.48220764564239, "Preceding trial + Congruency + Preceding trial<unicode><unicode><unicode>Congruency",
     0.2, 0.270366929063795, 16.5238810759, 0.000141053437560015,
     0.000236052719090923, "Null model (incl. subject and random slopes)",
     0.2, 5.90096974228486e-05, 3.21926718566626, 9.55912368901991e-05,
     0.000159968750881307, "Preceding trial", 0.2, 3.99905884092081e-05,
     10.9856504710885))

})

