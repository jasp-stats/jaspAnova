context("Library: Singers")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaBayesian results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Singers.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaBayesian(
          data = NULL,
          version = "0.96.9",
          formula = Height ~ Gender * Pitch,
          bayesFactorOrder = "nullModelTop",
          descriptivePlotHorizontalAxis = ~ Pitch,
          effects = TRUE,
          postHocTerms = ~ Pitch))

  snapshotTableNode <- results[["results"]][["collectionPosthoc"]][["collection"]][["collectionPosthoc_postHoc_Pitch"]]
  table <- snapshotTableNode[["data"]]
  # macOS integration errors differ by 7.1e-7 relative or 1.1e-11 near zero.
  jaspTools::expect_snapshot_table(snapshotTableNode, "collection-posthoc-post-hoc-pitch",
                                  columns = list("error %" = list(rtol = 8e-7, atol = 1.2e-11)))

  plotName <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_")

  table <- results[["results"]][["tableEffects"]][["data"]]
  # Gender's posterior exclusion probability can round to zero, yielding an infinite BF.
  genderExclusion <- table[[1L]][["P(excl|data)"]]
  genderBF <- if (genderExclusion == 0) "<unicode>" else
    ((1 - genderExclusion) / genderExclusion) * (0.4 / 0.6)
  jaspTools::expect_equal_tables(table,
    list(genderBF, "Gender", 0.4, 0, 0.6, 1, 158.538765168983, "Pitch",
     0.4, 0.00418746181571794, 0.6, 0.995812538184282, 0.40015328389393,
     "Gender<unicode><unicode><unicode>Pitch", 0.8, 0.909059239968156,
     0.2, 0.0909407600318445))

  snapshotTableNode <- results[["results"]][["tableModelComparison"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "table-model-comparison")

})

