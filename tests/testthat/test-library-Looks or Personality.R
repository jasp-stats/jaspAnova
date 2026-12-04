context("Library: Looks or Personality")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("AnovaRepeatedMeasures results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Looks or Personality.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspAnova::AnovaRepeatedMeasures(
          data = NULL,
          version = "0.96.9",
          betweenModelTerms = ~ gender,
          betweenSubjectFactors = ~ gender,
          contrasts = list(optionKey = "variable", types = list("unknown", "unknown", "nominal"), value = list(list(contrast = "repeated", variable = "Looks"), list(contrast = "repeated", variable = "Charisma"), list(variable = "gender"))),
          descriptivePlotHorizontalAxis = list("Looks"),
          descriptivePlotSeparateLines = list("Charisma"),
          descriptivePlotSeparatePlot = ~ gender,
          descriptivePlotYAxisLabel = "Mean Rating of Date",
          descriptives = TRUE,
          effectSizeEstimates = TRUE,
          effectSizeEtaSquared = TRUE,
          effectSizeOmegaSquared = FALSE,
          effectSizePartialEtaSquared = TRUE,
          homogeneityTests = TRUE,
          plotWidthDescriptivesPlotLegend = 450,
          postHocCorrectionBonferroni = TRUE,
          postHocCorrectionHolm = FALSE,
          postHocEffectSize = TRUE,
          postHocTerms = list("Looks", "Charisma", "gender"),
          repeatedMeasuresCells = list("att_high", "att_some", "att_none", "av_high", "av_some", "av_none", "ug_high", "ug_some", "ug_none"),
          repeatedMeasuresFactors = list(list(levels = list("Attractive", "Average", "Ugly"), name = "Looks"), list(levels = list("High", "Some", "None"), name = "Charisma")),
          restrictedModelComparisonReference = "complement",
          restrictedModels = list(list(name = "Model 1")),
          sphericityCorrectionGreenhouseGeisser = TRUE,
          sphericityCorrectionHuynhFeldt = TRUE,
          sphericityTests = TRUE,
          withinModelTerms = list(optionKey = "components", types = list("unknown", "unknown", list("unknown", "unknown")), value = list(list(components = "Looks"), list(components = "Charisma"), list(components = list("Looks", "Charisma"))))))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer_rmAnovaLevenesTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1.13105200239091, "att_high", 1, 18, 0.301611198987336,
     "FALSE", 0.598562976996908, "att_some", 1, 18, 0.449169168742317,
     "FALSE", 1.94893878806521, "att_none", 1, 18, 0.179682774529316,
     "FALSE", 0.101977401129943, "av_high", 1, 18, 0.75314583007766,
     "FALSE", 1.76314835904338, "av_some", 1, 18, 0.200826123727507,
     "FALSE", 0.00399511707912522, "av_none", 1, 18, 0.950298338730637,
     "FALSE", 0.00491266375545861, "ug_high", 1, 18, 0.944894541517533,
     "FALSE", 0.123626373626375, "ug_some", 1, 18, 0.729216564281403,
     "FALSE", 0.0819838056680168, "ug_none", 1, 18, 0.777896246470084
    ))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer"]][["collection"]][["rmAnovaContainer_assumptionsContainer_sphericityTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("FALSE", 0.961728404411513, 1, 0.5, 0.960205401636332, 0.690336975266099,
     "Looks", 2, 0.708101037148711, "FALSE", 0.933994437414186, 1,
     0.5, 0.929329811889936, 1.24595694485671, "Charisma", 2, 0.536344568684774,
     "FALSE", 0.799354278085917, 0.992241110561882, 0.25, 0.613354486153375,
     8.02466743180251, "Looks <unicode> Charisma", 9, 0.533938195513748
    ))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 0.00473545746857626, 0.199999999999992, 0.945895847556856,
     0.199999999999992, "gender", 3.12440441040914e-06, 1, 0.000263011777082897,
     "TRUE", "", 42.2345679012345, "", 760.222222222222, "Residuals",
     "", 18, ""))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_contrastContainer"]][["collection"]][["rmAnovaContainer_contrastContainer_repeatedContrast_Charisma"]][["collection"]][["rmAnovaContainer_contrastContainer_repeatedContrast_Charisma_contrastTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("High - Some", 1.22078197970617, 18, 12.8, 4.28742902441883e-09,
     10.4850826869847, "Some - None", 0.993528442185778, 18, 15,
     1.15626668317651e-11, 15.0977056751388))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_contrastContainer"]][["collection"]][["rmAnovaContainer_contrastContainer_repeatedContrast_Looks"]][["collection"]][["rmAnovaContainer_contrastContainer_repeatedContrast_Looks_contrastTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Attractive - Average", 0.950259873487508, 18, 14.3166666666667,
     1.19762398578357e-11, 15.0660541038355, "Average - Ugly", 0.945848629342788,
     18, 11.9666666666667, 2.14385214281673e-10, 12.6517777744009
    ))

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_gender: Female"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_gender-female")

  plotName <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots"]][["collection"]][["rmAnovaContainer_descriptivesContainer_containerDescriptivesPlots_gender: Male"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_gender-male")

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer"]][["collection"]][["rmAnovaContainer_descriptivesContainer_tableDescriptives"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("High", "Attractive", 88.3, 10, 5.69697775628057, 1.80154254891622,
     0.0645184343859634, "Male", "High", "Attractive", 89.6, 10,
     6.63659886119724, 2.09867683182629, 0.0740691837187192, "Female",
     "Some", "Attractive", 88.5, 10, 5.73972511924085, 1.81506045200826,
     0.0648556510648684, "Male", "Some", "Attractive", 87.1, 10,
     6.80604306643899, 2.15225979431439, 0.0781405633345464, "Female",
     "None", "Attractive", 87.3, 10, 5.43752394630742, 1.71949605020386,
     0.0622854976667517, "Male", "None", "Attractive", 51.8, 10,
     3.45768066130398, 1.09341463112378, 0.0667505919170653, "Female",
     "High", "Average", 82.8, 10, 7.0047602861673, 2.21509969677815,
     0.0845985541807646, "Male", "High", "Average", 88.4, 10, 8.32933237287226,
     2.63396616868512, 0.0942232168876952, "Female", "Some", "Average",
     71.8, 10, 4.41713833959398, 1.39682178931713, 0.0615200325848744,
     "Male", "Some", "Average", 68.9, 10, 5.95259047250299, 1.88237438713273,
     0.0863946367562117, "Female", "None", "Average", 47.8, 10, 4.18462795372672,
     1.32329554941861, 0.0875445178603917, "Male", "None", "Average",
     47, 10, 3.74165738677394, 1.18321595661992, 0.0796097316334881,
     "Female", "High", "Ugly", 56.8, 10, 5.73100728008999, 1.81230362920909,
     0.100898015494542, "Male", "High", "Ugly", 86.7, 10, 5.43752394630742,
     1.71949605020386, 0.062716539173096, "Female", "Some", "Ugly",
     48.3, 10, 5.37587202228625, 1.7, 0.11130169818398, "Male", "Some",
     "Ugly", 51.2, 10, 5.45282801244761, 1.72433562085034, 0.106500547118117,
     "Female", "None", "Ugly", 45.8, 10, 3.58391468152416, 1.13333333333333,
     0.0782514122603529, "Male", "None", "Ugly", 46.1, 10, 3.07137319994385,
     0.971253485622231, 0.066624147504205, "Female"))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Charisma1"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 1.22078197970617, 1.28622870732565e-08, 2.32511491355835,
     "High", "Some", 18, 12.8, 10.4850826869847, "FALSE", 1.03034214621727,
     1.55958540802924e-15, 5.04985895288453, "High", "None", 18,
     27.8, 26.9813285829985, "TRUE", 0.993528442185778, 3.46880004952954e-11,
     2.72474403932618, "Some", "None", 18, 15, 15.0977056751388
    ))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_Looks1"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 0.950259873487508, 3.5928719573507e-11, 2.600616810868,
     "Attractive", "Average", 18, 14.3166666666667, 15.0660541038355,
     "FALSE", 0.808920176440081, 5.86305497951345e-17, 4.77435705557488,
     "Attractive", "Ugly", 18, 26.2833333333333, 32.4918750932901,
     "TRUE", 0.945848629342788, 6.43155642845019e-10, 2.17374024470689,
     "Average", "Ugly", 18, 11.9666666666667, 12.6517777744009))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer"]][["collection"]][["rmAnovaContainer_postHocStandardContainer_gender1"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 0.968785813975807, 0.945895847556855, 0.0121099735081103,
     "Male", "Female", 18, 0.0666666666666661, 0.0688146602736391
    ))

  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("TRUE", 423.732515986103, 10389.8166666667, 20779.6333333333,
     "Looks", "None", 0.32461989016677, 2, 9.59481160054853e-26,
     0.959251358347896, "FALSE", 423.732515986103, 10803.2752479888,
     20779.6333333333, "Looks", "Greenhouse-Geisser", 0.32461989016677,
     1.92345680882303, 7.6241142416802e-25, 0.959251358347896, "FALSE",
     423.732515986103, 10389.8166666667, 20779.6333333333, "Looks",
     "Huynh-Feldt", 0.32461989016677, 2, 9.59481160054853e-26, 0.959251358347896,
     "TRUE", 80.42699259856, 1972.05, 3944.1, "Looks <unicode> gender",
     "None", 0.0616148171754759, 2, 5.2341867186304e-14, 0.8171233365484,
     "FALSE", 80.42699259856, 2050.52693770307, 3944.1, "Looks <unicode> gender",
     "Greenhouse-Geisser", 0.0616148171754759, 1.92345680882303,
     1.48702643589775e-13, 0.8171233365484, "FALSE", 80.42699259856,
     1972.05, 3944.1, "Looks <unicode> gender", "Huynh-Feldt", 0.0616148171754759,
     2, 5.2341867186304e-14, 0.8171233365484, "TRUE", "", 24.5197530864198,
     882.711111111111, "Residuals", "None", "", 36, "", "", 0, "",
     25.4955068124701, 882.711111111111, "Residuals", "Greenhouse-Geisser",
     "", 34.6222225588145, "", "", 0, "", 22.8215439236725, 882.711111111111,
     "Residuals", "Huynh-Feldt", "", 38.6788516177246, "", "", "TRUE",
     328.249773250541, 11616.8, 23233.6, "Charisma", "None", 0.362955811548424,
     2, 7.6894297549215e-24, 0.948014406389299, "FALSE", 328.249773250541,
     12437.761441237, 23233.6, "Charisma", "Greenhouse-Geisser",
     0.362955811548424, 1.86798887482837, 2.05662051852819e-22, 0.948014406389299,
     "FALSE", 328.249773250541, 11616.8, 23233.6, "Charisma", "Huynh-Feldt",
     0.362955811548424, 2, 7.6894297549215e-24, 0.948014406389299,
     "TRUE", 62.4486848531361, 2210.06666666667, 4420.13333333333,
     "Charisma <unicode> gender", "None", 0.0690514204063184, 2,
     1.97498596390757e-12, 0.776254888033781, "FALSE", 62.4486848531361,
     2366.25249373578, 4420.13333333333, "Charisma <unicode> gender",
     "Greenhouse-Geisser", 0.0690514204063184, 1.86798887482837,
     9.44242565849377e-12, 0.776254888033781, "FALSE", 62.4486848531361,
     2210.06666666667, 4420.13333333333, "Charisma <unicode> gender",
     "Huynh-Feldt", 0.0690514204063184, 2, 1.97498596390757e-12,
     0.776254888033781, "TRUE", "", 35.3901234567901, 1274.04444444444,
     "Residuals", "None", "", 36, "", "", 0, "", 37.8911501387199,
     1274.04444444444, "Residuals", "Greenhouse-Geisser", "", 33.6237997469107,
     "", "", 0, "", 34.0927665449055, 1274.04444444444, "Residuals",
     "Huynh-Feldt", "", 37.3699342576476, "", "", "TRUE", 36.6325333452291,
     1013.81666666667, 4055.26666666667, "Looks <unicode> Charisma",
     "None", 0.0633514652935952, 4, 1.10130813253694e-16, 0.67052598702945,
     "FALSE", 36.6325333452291, 1268.29454030607, 4055.26666666667,
     "Looks <unicode> Charisma", "Greenhouse-Geisser", 0.0633514652935952,
     3.19741711234367, 9.00359842439324e-14, 0.67052598702945, "FALSE",
     36.6325333452291, 1021.74426747201, 4055.26666666667, "Looks <unicode> Charisma",
     "Huynh-Feldt", 0.0633514652935952, 3.96896444224753, 1.42688312475862e-16,
     0.67052598702945, "TRUE", 24.1159611009502, 667.416666666667,
     2669.66666666667, "Looks <unicode> Charisma <unicode> gender",
     "None", 0.0417055915382797, 4, 1.10780095456462e-12, 0.572608589962965,
     "FALSE", 24.1159611009502, 834.944760994862, 2669.66666666667,
     "Looks <unicode> Charisma <unicode> gender", "Greenhouse-Geisser",
     0.0417055915382797, 3.19741711234367, 1.47042182668054e-10,
     0.572608589962965, "FALSE", 24.1159611009502, 672.635571699629,
     2669.66666666667, "Looks <unicode> Charisma <unicode> gender",
     "Huynh-Feldt", 0.0417055915382797, 3.96896444224753, 1.3378764445002e-12,
     0.572608589962965, "TRUE", "", 27.6753086419753, 1992.62222222222,
     "Residuals", "None", "", 72, "", "", 0, "", 34.6220810980643,
     1992.62222222222, "Residuals", "Greenhouse-Geisser", "", 57.553508022186,
     "", "", 0, "", 27.8917173934705, 1992.62222222222, "Residuals",
     "Huynh-Feldt", "", 71.4413599604555, "", ""))

})

