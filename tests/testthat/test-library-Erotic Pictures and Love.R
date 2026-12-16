context("Library: Erotic Pictures and Love")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Anova (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Erotic Pictures and Love.jasp", source = "library")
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

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-anova")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-anova-descriptives")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Condition"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-condition")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Gender"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-gender")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer_simpleEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-simple-effects")

})

test_that("Anova (analysis 3) results match", {

  # Run the R syntax of analysis 3 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Erotic Pictures and Love.jasp", source = "library")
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

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-anova")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-1_")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-anova-descriptives")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Condition"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-condition")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Gender"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-gender")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer_simpleEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-simple-effects")

})

test_that("Anova (analysis 4) results match", {

  # Run the R syntax of analysis 4 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Erotic Pictures and Love.jasp", source = "library")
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

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-anova")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-1_")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-anova-descriptives")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Condition"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-condition")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Gender"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-gender")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer_simpleEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-simple-effects")

})

