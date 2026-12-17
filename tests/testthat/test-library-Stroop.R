context("Library: Stroop")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaRepeatedMeasures (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Stroop.jasp", source = "library")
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

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-between")

  snapshotTableNode <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-within-anova")

})

test_that("AnovaRepeatedMeasuresBayesian (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Stroop.jasp", source = "library")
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

  snapshotTableNode <- results[["results"]][["tableEffects"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-table-effects")

  snapshotTableNode <- results[["results"]][["tableModelComparison"]]
  table <- snapshotTableNode[["data"]]
  # Windows and Linux integration error differs by up to 3.1e-8 relative.
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-table-model-comparison",
                                  columns = list("error %" = list(rtol = 4e-8)))

})

test_that("AnovaRepeatedMeasuresBayesian (analysis 3) results match", {

  # Run the R syntax of analysis 3 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Stroop.jasp", source = "library")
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

  snapshotTableNode <- results[["results"]][["tableEffects"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-table-effects")

  snapshotTableNode <- results[["results"]][["tableModelComparison"]]
  table <- snapshotTableNode[["data"]]
  # The reported integration error differed by 3.0e-8 relative on macOS.
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-table-model-comparison",
                                  columns = list("error %" = list(rtol = 3.5e-8)))

})

