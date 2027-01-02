.manovaLocalizationFunctions <- function() {
  ns <- asNamespace("jaspAnova")
  scope <- new.env(parent = ns)
  scope$.v <- identity
  scope$.unv <- identity
  keys <- c("Trace<sub>Pillai</sub>", "Wilks' \u039B", "Trace<sub>H-L</sub>", "Largest Root",
            "Cases", "Approx. F", "Num df", "Den df", "Residuals", "Intercept",
            "Sum of Squares", "Mean Square")
  scope$gettext <- function(message, ...) {
    if (message %in% keys) paste0("LOC_", message) else gettext(message, ...)
  }
  scope$gettextf <- function(message, ...) {
    if (identical(message, "MANOVA: %s Test")) sprintf("LOC_MANOVA_%s", ...)
    else if (identical(message, "ANOVA: %s")) sprintf("LOC_ANOVA_%s", ...)
    else gettextf(message, ...)
  }
  # Plain R collectors; they never create native jaspResults objects.
  scope$createJaspContainer <- function(...) {
    value <- new.env(parent = emptyenv())
    value$dependOn <- function(...) NULL
    value
  }
  scope$createJaspState <- function(object) {
    value <- new.env(parent = emptyenv())
    value$object <- object
    value$dependOn <- function(...) NULL
    value
  }
  scope$createJaspTable <- function(title) {
    value <- new.env(parent = emptyenv())
    value$title <- title
    value$columns <- list()
    value$rows <- list()
    value$rowNames <- character()
    value$dependOn <- function(...) NULL
    value$addColumnInfo <- function(name, title, ...) value$columns[[name]] <- list(title = title, ...)
    value$addRows <- function(row, rowNames) {
      value$rows[[length(value$rows) + 1L]] <- row
      value$rowNames <- c(value$rowNames, rowNames)
    }
    value$addFootnote <- function(...) NULL
    value
  }
  lapply(c(compute = ".manovaComputeResults", main = ".manovaTableMain", univariate = ".uniAnovaTables"),
         function(name) {
           fun <- get(name, envir = ns)
           environment(fun) <- scope
           fun
         })
}

test_that("MANOVA translates every statistic and canonical row while preserving fitted values (PR617)", {
  functions <- .manovaLocalizationFunctions()
  i <- seq_len(30)
  dataset <- data.frame(y1 = sin(i) + rep(c(0, 1, 2), each = 10),
                        y2 = cos(i * 0.7) + rep(c(0, 0.5, 1.5), each = 10),
                        grupp = factor(rep(c("A", "B", "C"), each = 10)))
  for (intercept in c(FALSE, TRUE)) for (vs in c(FALSE, TRUE)) {
    options <- list(dependent = c("y1", "y2"), fixedFactors = "grupp",
                    modelTerms = list(list(components = "grupp")), includeIntercept = intercept,
                    testPillai = TRUE, testWilks = TRUE, testHotellingLawley = TRUE, testRoy = TRUE,
                    vovkSellke = vs, anovaTables = TRUE)
    result <- new.env(parent = emptyenv())
    fitted <- functions$compute(result, dataset, options, TRUE)
    before <- fitted
    functions$main(result, dataset, options, fitted, TRUE)
    statistics <- c(Pillai = "Trace<sub>Pillai</sub>", Wilks = "Wilks' \u039B",
                    `Hotelling-Lawley` = "Trace<sub>H-L</sub>", Roy = "Largest Root")
    for (test in names(statistics)) {
      table <- result$manovaContainer[[test]]
      expect_identical(table$title, paste0("LOC_MANOVA_", test))
      expect_identical(table$columns$cases$title, "LOC_Cases")
      expect_identical(table$columns$appF$title, "LOC_Approx. F")
      expect_identical(table$columns$dfNum$title, "LOC_Num df")
      expect_identical(table$columns$dfDen$title, "LOC_Den df")
      expect_identical(table$columns$testStat$title, stats::setNames(paste0("LOC_", statistics[[test]]), test))
      expect_identical(table$columns$df$title, "df")
      expect_identical(table$columns$p$title, "p")
      cases <- names(fitted$manova[[test]])
      expect_identical(table$rowNames, paste0(test, " - ", cases))
      for (j in seq_along(cases)) {
        raw <- fitted$manova[[test]][[cases[j]]]
        expected <- if (cases[j] == "Residuals") "LOC_Residuals" else
          if (cases[j] == "(Intercept)") "LOC_Intercept" else cases[j]
        expect_identical(table$rows[[j]]$cases, expected)
        actual <- table$rows[[j]]
        actual$cases <- NULL
        raw$cases <- NULL
        if (cases[j] == "Residuals") raw$vovkSellke <- ""
        expect_identical(actual, raw)
      }
    }
    expect_identical(fitted, before)
  }
})

test_that("univariate follow-up tables translate labels and retain original row keys and numbers (PR617)", {
  functions <- .manovaLocalizationFunctions()
  i <- seq_len(30)
  dataset <- data.frame(y1 = sin(i) + rep(c(0, 1, 2), each = 10),
                        y2 = cos(i * 0.7) + rep(c(0, 0.5, 1.5), each = 10),
                        grupp = factor(rep(c("A", "B", "C"), each = 10)))
  for (intercept in c(FALSE, TRUE)) for (vs in c(FALSE, TRUE)) {
    options <- list(dependent = c("y1", "y2"), fixedFactors = "grupp",
                    modelTerms = list(list(components = "grupp")), includeIntercept = intercept,
                    testPillai = TRUE, testWilks = TRUE, testHotellingLawley = TRUE, testRoy = TRUE,
                    vovkSellke = vs, anovaTables = TRUE)
    result <- new.env(parent = emptyenv())
    fitted <- functions$compute(result, dataset, options, TRUE)
    before <- fitted
    functions$univariate(result, dataset, options, fitted, TRUE)
    for (variable in names(fitted$anova)) {
      table <- result$anovaContainer[[variable]]
      name <- gsub(" Response ", "", variable, fixed = TRUE)
      expect_identical(table$title, paste0("LOC_ANOVA_", name))
      expect_identical(table$columns$cases$title, "LOC_Cases")
      expect_identical(table$columns[["Sum Sq"]]$title, "LOC_Sum of Squares")
      expect_identical(table$columns[["Mean Sq"]]$title, "LOC_Mean Square")
      expect_identical(table$columns$Df$title, "df")
      expect_identical(table$columns[["Pr(>F)"]]$title, "p")
      cases <- rownames(fitted$anova[[variable]])
      expect_identical(table$rowNames, paste0(variable, " - ", cases))
      for (j in seq_along(cases)) {
        display <- trimws(cases[j])
        expected <- if (display == "Residuals") "LOC_Residuals" else
          if (display == "(Intercept)") "LOC_Intercept" else display
        expect_identical(table$rows[[j]]$cases, expected)
        actual <- table$rows[[j]]
        actual$cases <- NULL
        actual$vovkSellke <- NULL
        expect_identical(actual, as.list(fitted$anova[[variable]][cases[j], ]))
      }
    }
    expect_identical(fitted, before)
  }
})

test_that("MANOVA placeholder tables expose translated headers before fitting (PR617)", {
  functions <- .manovaLocalizationFunctions()
  options <- list(testPillai = TRUE, testWilks = TRUE, testHotellingLawley = TRUE, testRoy = TRUE,
                  vovkSellke = FALSE)
  result <- new.env(parent = emptyenv())
  functions$main(result, NULL, options, NULL, FALSE)
  for (test in c("Pillai", "Wilks", "Hotelling-Lawley", "Roy")) {
    table <- result$manovaContainer[[test]]
    expect_identical(table$title, paste0("LOC_MANOVA_", test))
    expect_identical(table$columns$cases$title, "LOC_Cases")
    expect_length(table$rows, 0)
  }
})
