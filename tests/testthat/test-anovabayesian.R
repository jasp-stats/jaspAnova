context("Bayesian ANOVA")

# does not test
# - descriptives table (code is from regular ANOVA)
# - descriptives plot (code is from regular ANOVA)
# - bar plot (code is from regular ANOVA)
# - raincloud plot (code is from regular ANOVA)
# - bftype (01, 10)

test_that("Main table results match", {
  set.seed(0)
  options <- initOpts("AnovaBayesian")
  options$dependent <- "contNormal"
  options$fixedFactors <- c("facGender", "facFive")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$randomFactors <- "facExperim"
  options$randomFactors.types <- "nominal"
  options$cauchyPriorScaleFixedEffects <- 0.4
  options$cauchyPriorScaleRandomEffects <- 1.5
  options$modelTerms <- list(
    list(components="facGender", isNuisance=FALSE),
    list(components="facFive", isNuisance=FALSE),
    list(components="facExperim", isNuisance=TRUE),
    list(components=c("facGender", "facFive"), isNuisance=FALSE)
  )

  refTables <- list(
    nullModelTop = list(1, 1.41515454399297, "Null model (incl. facExperim)", 0.2, 0.261332254231377,
                        "", 2.00332261201345, 4.39512167635538, "facGender", 0.2, 0.523532814150165,
                        9.62720372546739, 0.401181393133429, 0.468483085242258, "facGender + facFive",
                        0.2, 0.104841637823243, 6.2498241589592, 0.222705808690043,
                        0.247187190721878, "facFive", 0.2, 0.0582002110153907, 10.0625720222831,
                        0.199336599047212, 0.219823621216276, "facGender + facFive + facGender<unicode><unicode><unicode>facFive",
                        0.2, 0.052093082779824, 11.3817252921811),
    bestModelTop = list(1, 4.21639241016948, "facGender", 0.2, 0.513168334675791, "",
                        0.557229895101266, 1.60187008473189, "Null model (incl. facExperim)",
                        0.2, 0.285952737300683, 9.16694377991762, 0.170933572813501,
                        0.384607688225024, "facGender + facFive", 0.2, 0.0877176969008876,
                        11.1751652460885, 0.111306827359461, 0.242317525409106, "facFive",
                        0.2, 0.0571191392341002, 10.5510401181212, 0.109208008564957,
                        0.237477079886579, "facGender + facFive + facGender<unicode><unicode><unicode>facFive",
                        0.2, 0.0560420918885384, 27.3111684178124)
  )

  for (order in c("nullModelTop", "bestModelTop")) {
    options$bayesFactorOrder <- order
    results <- jaspTools::runAnalysis("AnovaBayesian", "test.csv", options)
    table <- results[["results"]][["tableModelComparison"]][["data"]]
    jaspTools::expect_equal_tables(table, refTables[[order]], label=paste("Table with order", order))
  }
})

test_that("Effects table results match", {
  set.seed(0)
  options <- initOpts("AnovaBayesian")
  options$dependent <- "contNormal"
  options$fixedFactors <- c("facFive", "contBinom")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$effects <- TRUE
  options$modelTerms <- list(
    list(components="facFive", isNuisance=FALSE),
    list(components="contBinom", isNuisance=FALSE),
    list(components=c("facFive", "contBinom"), isNuisance=FALSE)
  )

  refTables <- list(
    allModels = list(0.100079365029265, "facFive", 0.4, 0.869475209662443, 0.6, 0.130524790337557,
                     0.182996095173109, "contBinom", 0.4, 0.784625026078738, 0.6,
                     0.215374973921262, 0.0167308526719061, "facFive<unicode><unicode><unicode>contBinom",
                     0.8, 0.995834709049331, 0.2, 0.0041652909506687),
    matchedModels = list(0.144917151448562, "facFive", 0.4, 0.86976502191077, 0.4, 0.126043869404905,
                         0.268729708096219, "contBinom", 0.4, 0.784886556183765, 0.4,
                         0.21092233513191, 0.181766000786924, "facFive<unicode><unicode><unicode>contBinom",
                         0.2, 0.0230577152282617, 0.2, 0.00419110868432489)
  )

  for (effectsType in c("allModels", "matchedModels")) {
    options$effectsType <- effectsType
    results <- jaspTools::runAnalysis("AnovaBayesian", "test.csv", options)
    table <- results[["results"]][["tableEffects"]][["data"]]
    jaspTools::expect_equal_tables(table, refTables[[effectsType]], label=paste("Table with effects type", effectsType))
  }
})

test_that("Post-hoc Comparisons table results match", {
  options <- jaspTools::analysisOptions("AnovaBayesian")
  options$dependent <- "contNormal"
  options$fixedFactors <- "facFive"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(
    list(components="facFive", isNuisance=FALSE)
  )
  options$postHocNullControl <- TRUE
  options$postHocTerms <- "facFive"
  options <- addCommonQMLoptions(options)

  results <- jaspTools::runAnalysis("AnovaBayesian", "test.csv", options)
  snapshotTableNode <- results[["results"]][["collectionPosthoc"]][["collection"]][["collectionPosthoc_postHoc_facFive"]]
  table <- snapshotTableNode[["data"]]
  # The reported integration error differed by up to 2.1e-8 relative across platforms.
  jaspTools::expect_snapshot_table(snapshotTableNode, "post-hoc-comparisons",
                                  columns = list("error %" = list(rtol = 2.5e-8)))
})

test_that("Analysis handles errors", {
  options <- initOpts("AnovaBayesian")
  options$dependent <- "debInf"
  options$fixedFactors <- "facFive"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="facFive", isNuisance=FALSE))
  results <- jaspTools::runAnalysis("AnovaBayesian", "test.csv", options)
  expect_true(results[["results"]][["error"]], label = "Inf check")

  # the form refuses a factor with fewer than 2 levels, so the analysis never gets to see it
  options$dependent <- "contNormal"
  options$fixedFactors <- "debSame"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="debSame", isNuisance=FALSE))
  expect_error(jaspTools::runAnalysis("AnovaBayesian", "test.csv", options),
               "Minimum number of levels is 2. Variable debSame has only 1 levels", fixed = TRUE,
               label = "1-level factor check")

  options$dependent <- "contNormal"
  options$fixedFactors <- "facFive"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="facFive", isNuisance=TRUE))
  results <- jaspTools::runAnalysis("AnovaBayesian", "test.csv", options)
  expect_identical(results[["results"]][["tableModelComparison"]][["error"]][["type"]], "badData",
                   label="All nuisance check")

  # options$dependent <- "debSame"
  # options$fixedFactors <- "facFive"
  # options$modelTerms <- list(list(components="facFive", isNuisance=FALSE))
  # results <- jaspTools::runAnalysis("AnovaBayesian", "test.csv", options)
  # expect_identical(results[["results"]][["model comparison"]][["error"]][["errorType"]], "badData",
  #                  label="No variance check")

  options$dependent <- "debMiss99"
  options$fixedFactors <- "facFive"
  options$fixedFactors.types <- "nominal"
  options$modelTerms <- list(list(components="facFive", isNuisance=FALSE))
  results <- jaspTools::runAnalysis("AnovaBayesian", "test.csv", options)
  expect_true(results[["results"]][["error"]], label = "Too few obs check")

  options$dependent <- "contGamma"
  options$fixedFactors <- c("facFive", "facFifty")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$modelTerms <- list(list(components=c("facFive", "facFifty")))
  results <- jaspTools::runAnalysis("AnovaBayesian", "test.csv", options)
  expect_true(results[["results"]][["error"]], label = "Missing interaction cells check")

})

test_that("Model Comparison table results match", {
  options <- initOpts("AnovaBayesian")

  options$dependent <- "contNormal"
  options$fixedFactors <- c("contBinom", "facGender")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$modelTerms <- list(
    list(components = c("contBinom", "facGender"), isNuisance = FALSE),
    list(components = "facGender", isNuisance = FALSE),
    list(components = "contBinom", isNuisance = FALSE)
  )

  set.seed(1)
  results <- jaspTools::runAnalysis("AnovaBayesian", "debug.csv", options)
  snapshotTableNode <- results[["results"]][["tableModelComparison"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "model-comparison")
})

test_that("Model prior changes posterior model probabilities", {

  options <- initOpts("AnovaBayesian")

  options$dependent <- "contNormal"
  options$fixedFactors <- c("contBinom", "facGender")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$modelTerms <- list(
    list(components = c("contBinom", "facGender"), isNuisance = FALSE),
    list(components = "facGender", isNuisance = FALSE),
    list(components = "contBinom", isNuisance = FALSE)
  )
  options$effects <- TRUE

  # so that the priors actually differ
  options[["bernoulliParameter"]] <- .3
  options[["betaBinomialParameterA"]] <- 1.1
  options[["betaBinomialParameterB"]] <- 1.1
  options[["wilsonParameterLambda"]] <- 0.8
  options[["castilloParameterU"]] <- 2.1
  options[["customPriorSpecification"]] <- list(list(components = "contBinom",                 inclusionProbability = 0.1, scaleFixedEffects = 0.5),
                                                list(components = "facGender",                 inclusionProbability = 0.2, scaleFixedEffects = 0.5),
                                                list(components = c("contBinom", "facGender"), inclusionProbability = 0.3, scaleFixedEffects = 0.5))

  # set to TRUE to regenerate the reference object, set to FALSE to test
  createReference <- FALSE

  referencePath <- testthat::test_path("BANOVA_modelPriors.rds")
  reference <- if (createReference) list() else readRDS(referencePath)

  modelPriors <- c("uniform", "betaBinomial", "Wilson", "Castillo", "Bernoulli", "custom")
  for (modelPrior in modelPriors) {

    options$modelPrior <- modelPrior

    set.seed(1)
    results <- jaspTools::runAnalysis("AnovaBayesian", "debug.csv", options)
    tableModelComparison <- results[["results"]][["tableModelComparison"]][["data"]]
    tableEffects <- results[["results"]][["tableEffects"]][["data"]]

    if (createReference) {
      reference[[modelPrior]][["modelComparison"]]  <- jaspTools:::collapseTestTable(tableModelComparison)
      reference[[modelPrior]][["posteriorSummary"]] <- jaspTools:::collapseTestTable(tableEffects)
    } else {
      jaspTools::expect_equal_tables(tableModelComparison, reference[[modelPrior]][["modelComparison"]])
      jaspTools::expect_equal_tables(tableEffects,         reference[[modelPrior]][["posteriorSummary"]])

      # internal consistency check
      BFM              <- vapply(tableModelComparison, `[[`, "BFM",       FUN.VALUE = numeric(1))
      prior_model_prob <- vapply(tableModelComparison, `[[`, "P(M)",      FUN.VALUE = numeric(1))
      post_model_prob  <- vapply(tableModelComparison, `[[`, "P(M|data)", FUN.VALUE = numeric(1))
      testthat::expect_equal(BFM, post_model_prob / (1 - post_model_prob) * (1 - prior_model_prob) / prior_model_prob)
    }
  }
  if (createReference) saveRDS(reference, referencePath)
})

test_that("Changing the number of models shown affects the main table", {
  set.seed(0)
  options <- initOpts("AnovaBayesian")
  options$dependent <- "contNormal"
  options$fixedFactors <- c("facGender", "facFive", "facExperim")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$modelTerms <- list(
    list(components="facGender", isNuisance=FALSE),
    list(components="facFive", isNuisance=FALSE),
    list(components="facExperim", isNuisance=FALSE),
    list(components=c("facGender", "facFive"), isNuisance=FALSE),
    list(components=c("facGender", "facExperim"), isNuisance=FALSE),
    list(components=c("facExperim", "facFive"), isNuisance=FALSE),
    list(components=c("facGender", "facExperim", "facFive"), isNuisance=FALSE)
  )

  options$modelsShown <- "limited"
  options$numModelsShown <- 5

  results <- jaspTools::runAnalysis("AnovaBayesian", "test.csv", options)
  snapshotTableNode <- results[["results"]][["tableModelComparison"]]
  table <- snapshotTableNode[["data"]]

  # Windows and Linux integration error differs by up to 4.8e-8 relative.
  jaspTools::expect_snapshot_table(snapshotTableNode, "table-with-5-rows",
                                  columns = list("error %" = list(rtol = 6e-8)))

  options$modelsShown <- "limited"
  options$numModelsShown <- 10

  results <- jaspTools::runAnalysis("AnovaBayesian", "test.csv", options)
  snapshotTableNode <- results[["results"]][["tableModelComparison"]]
  table <- snapshotTableNode[["data"]]

  jaspTools::expect_snapshot_table(snapshotTableNode, "table-with-10-rows",
                                  columns = list("error %" = list(rtol = 6e-8)))

})

test_that("Single model inference works", {
  options <- initOpts("AnovaBayesian")
  options$dependent <- "contNormal"
  options$fixedFactors <- c("facGender", "facFive")
  options$fixedFactors.types <- rep("nominal", length(options$fixedFactors))
  options$modelTerms <- list(
    list(components="facGender", isNuisance=FALSE),
    list(components="facFive", isNuisance=FALSE),
    list(components=c("facGender", "facFive"), isNuisance=FALSE)
  )

  # single model inference for full model without interaction effect
  options$singleModelEstimates <- TRUE
  options$singleModelTerms <- list(
    list(components="facGender"),
    list(components="facFive")
  )

  # increase samples to reduce cross-platform MCMC variability
  options$samplingMethodNumericAccuracy <- "manual"
  options$samplesNumericAccuracy <- 10000
  options$samplingMethodMCMC <- "manual"
  options$samplesMCMC <- 10000

  set.seed(123)
  result <- jaspTools::runAnalysis(name = "AnovaBayesian", options = options, dataset = "debug.csv")
  table <- result[["results"]][["containerSingleModel"]][["collection"]][["containerSingleModel_SMItablePosteriorEstimates"]][["data"]]
  if (jaspTools:::getOS() == "osx") {
    # done manually because of arbitrary fail on other OS'es due to rng difference
    options("jaspRoundToPrecision" = function(x) signif(round(x, digits = 1), digits = 1))
    jaspTools::expect_equal_tables(
      table,
      list("", -0.394568448047121, -0.191502787797702, 0.102840319875696,
           0.00817134938288836, "Intercept", "f", -0.408912708622728, -0.208577067028164,
           0.102172520015515, -0.00968278419450234, "facGender", "m", 0.00968278419450232,
           0.208577067028164, 0.102172520015515, 0.408912708622728, "",
           1, -0.459757429348219, -0.112176890821275, 0.171535018243551,
           0.219146319106075, "facFive", 2, -0.454491008479544, -0.104063606991922,
           0.171717875661032, 0.226468530241225, "", 3, -0.101119651687433,
           0.239662514873954, 0.17845699340398, 0.599200493518155, "",
           4, -0.455101246099966, -0.115624672007521, 0.171067747519006,
           0.213597806285335, "", 5, -0.239636817926841, 0.0922026549467655,
           0.170936135318783, 0.429413131423132, "")
    )
    options("jaspRoundToPrecision" = NULL) # reset default
  }

})
