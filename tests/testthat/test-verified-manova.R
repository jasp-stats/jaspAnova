context("MANOVA -- Verification project")

## Testing Andy Field example
options <- jaspTools::analysisOptions("Manova")
options$dependent <- c("Actions", "Thoughts")
options$fixedFactors <- c("Group")
options$fixedFactors.types <- "nominal"
options$modelTerms <- list(
  list(components = "Group")
)
options$includeIntercept    <- TRUE
options$testPillai          <- TRUE
options$testWilks           <- TRUE
options$testHotellingLawley <- TRUE
options$testRoy             <- TRUE
options$anovaTables         <- TRUE
results <- jaspTools::runAnalysis("Manova", "manova_ocd.csv", options)

# https://jasp-stats.github.io/jasp-verification-project/anova.html#manova
test_that("Andy Field Pillai table results match with R, SPSS, SAS and MiniTab", { 
  # Pillai table
  table <- results[['results']][['manovaContainer']][['collection']][['manovaContainer_Pillai']]
  jaspTools::expect_snapshot_table(table, "pillai")
})

# https://jasp-stats.github.io/jasp-verification-project/anova.html#manova
test_that("Andy Field Wilks table results match with R, SPSS, SAS and MiniTab", { 
  # Wilks table
  table <- results[['results']][['manovaContainer']][['collection']][['manovaContainer_Wilks']]
  jaspTools::expect_snapshot_table(table, "wilks")
})

# https://jasp-stats.github.io/jasp-verification-project/anova.html#manova
test_that("Andy Field Hotelling table results match with R, SPSS, SAS and MiniTab", { 
  # Hotelling table
  table <- results[['results']][['manovaContainer']][['collection']][['manovaContainer_Hotelling-Lawley']]
  jaspTools::expect_snapshot_table(table, "hotelling")
})

# https://jasp-stats.github.io/jasp-verification-project/anova.html#manova
test_that("Andy Field Roy table results match with R, SPSS, SAS and MiniTab", { 
  # Roy
  table <- results[['results']][['manovaContainer']][['collection']][['manovaContainer_Roy']]
  jaspTools::expect_snapshot_table(table, "roy")
})

# https://jasp-stats.github.io/jasp-verification-project/anova.html#manova
test_that("Andy Field ANOVA tables for Actions factor results match with R, SPSS, SAS and MiniTab", { 
  # ANOVA tables
  # for Actions
  table <- results[['results']][['anovaContainer']][['collection']][["anovaContainer_ Response Actions"]]
  jaspTools::expect_snapshot_table(table, "anova-actions")
})

# https://jasp-stats.github.io/jasp-verification-project/anova.html#manova
test_that("Andy Field ANOVA tables for Thoughts factor results match with R, SPSS, SAS and MiniTab", { 
  # for Thoughts
  table <- results[['results']][['anovaContainer']][['collection']][["anovaContainer_ Response Thoughts"]]
  jaspTools::expect_snapshot_table(table, "anova-actions-2")
})
