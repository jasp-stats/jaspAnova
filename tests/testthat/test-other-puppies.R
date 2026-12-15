context("Other: puppies")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

test_that("Anova results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("jaspfiles", "other", "puppies.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.8",
          formula = Happiness ~ Dose,
          contrastCi = TRUE,
          contrastEffectSize = TRUE,
          contrasts = list(optionKey = "variable", types = "nominal", value = list(list(contrast = "custom", variable = "Dose"))),
          customContrasts = list(list(value = list(types = "nominal", value = "Dose"), values = list(list(isContrast = FALSE, levels = list("1", "2", "3"), name = "Dose", values = list("No puppies", "15 mins", "30 mins")), list(isContrast = TRUE, levels = list("1", "2", "3"), name = "Contrast 1", values = list(-2, 1, 1)), list(isContrast = TRUE, levels = list("1", "2", "3"), name = "Contrast 2", values = list(0, -1, 1))))),
          descriptivePlotHorizontalAxis = ~ Dose,
          descriptives = TRUE,
          effectSizeCi = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizePartialEtaSquared = TRUE,
          effectSizePartialOmegaSquared = TRUE,
          kruskalEffectSizeEstimates = TRUE,
          kruskalEta = TRUE,
          kruskalWallisFactors = ~ Dose,
          marginalMeanTerms = ~ Dose,
          postHocCi = TRUE,
          postHocLetterTable = TRUE,
          postHocSignificanceFlag = TRUE,
          postHocTerms = ~ Dose,
          postHocTypeDunn = TRUE,
          postHocTypeDunnet = TRUE,
          postHocTypeGames = TRUE,
          postHocTypeStandardEffectSize = TRUE,
          qqPlot = TRUE,
          rainCloudHorizontalAxis = ~ Dose,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1"))))

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "anova")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_qqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_q-q-plot")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_contrastContainer"]][["collection"]][["anovaContainer_contrastContainer_customContrast_Dose"]][["collection"]][["anovaContainer_contrastContainer_customContrast_Dose_contrastTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "custom-contrast-dose-contrast")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_contrastContainer"]][["collection"]][["anovaContainer_contrastContainer_customContrast_Dose"]][["collection"]][["anovaContainer_contrastContainer_customContrast_Dose_customCoefTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "custom-contrast-dose-custom-coef")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_")

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerRainCloudPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerRainCloudPlots_rainCloudPlotSingle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_happiness")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "anova-descriptives")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_kruskalContainer"]][["collection"]][["anovaContainer_kruskalContainer_dunnContainer"]][["collection"]][["anovaContainer_kruskalContainer_dunnContainer_Dose"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "dose")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_kruskalContainer"]][["collection"]][["anovaContainer_kruskalContainer_kruskalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "kruskal")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_marginalMeansContainer"]][["collection"]][["anovaContainer_marginalMeansContainer_Dose"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "dose-2")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_postHocContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocDunnettContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocDunnettContainer_Dose"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "dose-3")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_postHocContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocGamesContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocGamesContainer_Dose"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "dose-4")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_postHocContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer_Dose1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "dose1")

  snapshotTableNode <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_postHocContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer_DoseLetterTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "dose-letter")

})

