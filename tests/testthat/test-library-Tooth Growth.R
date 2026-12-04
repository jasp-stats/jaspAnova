context("Library: Tooth Growth")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Anova results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Tooth Growth.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::Anova(
          data = NULL,
          version = "0.96.9",
          formula = len ~ supp * dose,
          contrasts = list(optionKey = "variable", types = list("nominal", "nominal"), value = list(list(variable = "supp"), list(variable = "dose"))),
          descriptivePlotErrorBarType = "se",
          descriptivePlotHorizontalAxis = ~ dose,
          descriptivePlotSeparateLines = ~ supp,
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          homogeneityTests = TRUE,
          plotWidthDescriptivesPlotLegend = 450,
          postHocTerms = ~ supp + dose,
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          simpleMainEffectFactor = ~ supp,
          simpleMainEffectModeratorFactorOne = ~ dose))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_anovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1, 15.5719794524972, 205.35, 0.000231182809773425, 205.35,
     "supp", 0.0594836466077569, "FALSE", 2, 91.999964892867, 1213.21716666667,
     4.04629119599228e-18, 2426.43433333333, "dose", 0.702864194793904,
     "TRUE", 2, 4.10699109402252, 54.1595, 0.0218602689647909, 108.319,
     "supp <unicode> dose", 0.0313767183681793, "TRUE", 54, "", 13.1871481481481,
     "", 712.106, "Residuals", ""))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_assumptionsContainer"]][["collection"]][["anovaContainer_assumptionsContainer_leveneTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1.94013030866143, 5, 54, 0.102729774898857))

  plotName <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["anovaContainer_descriptivesContainer_containerDescriptivesPlots_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_")

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_descriptivesContainer"]][["collection"]][["anovaContainer_descriptivesContainer_tableDescriptives"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(13.23, 10, 4.45970851065403, 1.4102836594104, 0.337090590374454,
     500, "OJ", 22.7, 10, 3.91095327964367, 1.23675201861794, 0.172288690733201,
     1000, "OJ", 26.06, 10, 2.65505806590616, 0.83960308082649, 0.101882504447665,
     2000, "OJ", 7.98, 10, 2.74663430401646, 0.868562030024338, 0.344189762408078,
     500, "VC", 16.77, 10, 2.51530868439199, 0.795410446108032, 0.149988591794394,
     1000, "VC", 26.14, 10, 4.79773094516796, 1.51717573874032, 0.183539821926854,
     2000, "VC"))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_postHocContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer_dose1"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1.14835308804166, 500, 1000, 54, -9.13, -7.9505163482164,
     3.55320661782343e-10, "FALSE", 1.14835308804166, 500, 2000,
     54, -15.495, -13.4932366720277, 4.52415882534751e-13, "FALSE",
     1.14835308804166, 1000, 2000, 54, -6.365, -5.54272032381132,
     2.70757231912722e-06))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_postHocContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer"]][["collection"]][["anovaContainer_postHocContainer_postHocStandardContainer_supp1"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 0.937626370083811, "OJ", "VC", 54, 3.7, 3.94613474839586,
     0.000231182809773424))

  table <- results[["results"]][["anovaContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer"]][["collection"]][["anovaContainer_simpleEffectsContainer_simpleEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1, 10.450515793997, 137.8125, 0.00209246982879018, 137.8125,
     500, "FALSE", 1, 13.3330192415174, 175.8245, 0.000589700666928293,
     175.8245, 1000, "FALSE", 1, 0.0024266050279018, 0.0319999999999823,
     0.960893384081392, 0.0319999999999823, 2000))

})

