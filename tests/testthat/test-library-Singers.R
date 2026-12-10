context("Library: Singers")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaBayesian results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Singers.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaBayesian(
          data = NULL,
          version = "0.96.9",
          formula = Height ~ Gender * Pitch,
          bayesFactorOrder = "nullModelTop",
          descriptivePlotHorizontalAxis = ~ Pitch,
          effects = TRUE,
          postHocTerms = ~ Pitch))

  table <- results[["results"]][["collectionPosthoc"]][["collection"]][["collectionPosthoc_postHoc_Pitch"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("1. very high", "2. high", 0.24687245421236, 0.10225791871109,
     0.414213562373095, 0.0265196575549731, "1. very high", "3. low",
     12.9140286241243, 5.34916580098666, 0.414213562373095, 2.43681873478186e-07,
     "1. very high", "4. very low", 198.338237271062, 82.1543878148468,
     0.414213562373095, 8.05857236988544e-09, "2. high", "3. low",
     1.7421843941561, 0.721636404214212, 0.414213562373095, 0.0105426016696108,
     "2. high", "4. very low", 12.7074723511874, 5.26360739134296,
     0.414213562373095, 2.58319503158297e-07, "3. low", "4. very low",
     0.307967298507257, 0.127564231809109, 0.414213562373095, 0.0279998434452472
    ))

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

  table <- results[["results"]][["tableModelComparison"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 4.39964769416848e-40, "Null model", 0.2, 1.09991192354212e-40,
     "", 8.22676578719523e+39, 38.0485101299357, "Gender + Pitch",
     0.2, 0.904871778152438, 1.52038254344151, 8.26800383606919e+38,
     0.40015328389393, "Gender + Pitch + Gender<unicode><unicode><unicode>Pitch",
     0.2, 0.0909407600318445, 1.35736762107257, 3.80708830052431e+37,
     0.0168202815496163, "Gender", 0.2, 0.00418746181572438, 1.60641742234674e-43,
     81.2381559288581, 3.57419265410902e-38, "Pitch", 0.2, 8.93548163527252e-39,
     0.00270014074075327))

})

