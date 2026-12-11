context("[Quality Control] DoE Analysis - blocks in a response surface design")

# A central composite design in three blocks (RSM3contCCD, with two factorial blocks, one axial block and two center
# points per block), full quadratic model. Verified against lm() with sum-to-zero contrasts for the blocks and
# car::Anova() type III, both on the factors coded as in the analysis, with the lowest setting at -1 and the highest at
# +1. Here that divides A, B and C by their axial distance (1.633). Pure error comes from runs at the same settings
# within a block.

blockData        <- read.csv("datasets/doeAnalysis/RSM3contCCD.csv", fileEncoding = "UTF-8-BOM")
blockData$Blocks <- factor(blockData$Blocks)
codedBlockData   <- blockData
for (column in c("A", "B", "C"))
  codedBlockData[[column]] <- 2 * (blockData[[column]] - min(blockData[[column]])) / diff(range(blockData[[column]])) - 1

referenceFit   <- stats::lm(Result ~ Blocks + A + B + C + I(A^2) + I(B^2) + I(C^2) + A:B + A:C + B:C,
                            data = codedBlockData, contrasts = list(Blocks = "contr.sum"))
referenceAnova <- car::Anova(referenceFit, type = 3)

# Term labels of lm() and car::Anova() as the tables of the analysis show them. Interactions are A✻B in the
# coefficients table and A ✻ B, with thin spaces, in the ANOVA table.
coefficientsInteraction <- "\u273B"
anovaInteraction        <- "\u2009\u273B\u2009"
analysisLabel <- function(x, interaction) {
  x <- gsub("I\\((.)\\^2\\)", "\\1^2", x)
  gsub(":", interaction, x, fixed = TRUE)
}

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C"), blocks = "Blocks")
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", options, view = FALSE)

tableRows <- function(name) results[["results"]][["Result"]][["collection"]][[paste0("Result_", name)]][["data"]]
anovaRows <- tableRows("tableAnova")
# the ANOVA table indents its rows with no-break spaces
rowLabel  <- function(row) trimws(gsub("\u00A0", " ", row[["terms"]], fixed = TRUE))
anovaRow  <- function(label) Filter(function(row) rowLabel(row) == label, anovaRows)[[1]]

test_that("Response surface design with blocks: the ANOVA table has a block row before the model terms", {
  expect_identical(results[["status"]], "complete")
  expect_identical(vapply(anovaRows, rowLabel, character(1)),
                   c("Model", "Blocks", "Linear terms", "A", "B", "C", "Squared terms", "A^2", "B^2", "C^2",
                     "Interaction terms", paste0(c("A", "A", "B"), anovaInteraction, c("B", "C", "C")), "Error", "Lack of fit",
                     "Pure error", "Total"))
})

test_that("Response surface design with blocks: the coded coefficients match lm() with sum-to-zero block contrasts", {
  reference <- stats::coef(summary(referenceFit))
  rownames(reference) <- analysisLabel(rownames(reference), coefficientsInteraction)
  rows <- tableRows("tableCoefficients")
  expect_setequal(vapply(rows, function(row) row[["terms"]], character(1)), rownames(reference))
  for (row in rows) {
    expected <- reference[row[["terms"]], ]
    expect_equal(c(row[["coef"]], row[["se"]], row[["tval"]], row[["pval"]]), unname(expected), tolerance = 1e-8,
                 label = row[["terms"]])
  }
})

test_that("Response surface design with blocks: the ANOVA terms match a type III ANOVA", {
  for (term in setdiff(rownames(referenceAnova), c("(Intercept)", "Residuals"))) {
    row <- anovaRow(analysisLabel(term, anovaInteraction))
    expect_equal(c(row[["adjss"]], row[["df"]], row[["fval"]], row[["pval"]]),
                 unname(unlist(referenceAnova[term, c("Sum Sq", "Df", "F value", "Pr(>F)")])), tolerance = 1e-8, label = term)
  }
  expect_equal(c(anovaRow("Error")[["adjss"]], anovaRow("Error")[["df"]]),
               unname(unlist(referenceAnova["Residuals", c("Sum Sq", "Df")])), tolerance = 1e-8)
  expect_equal(anovaRow("Total")[["adjss"]], sum((blockData$Result - mean(blockData$Result))^2), tolerance = 1e-8)
})

test_that("Response surface design with blocks: lack of fit is tested against the pure error within blocks", {
  # the six center points are three pairs, one pair per block, which gives 3 df of pure error instead of 5
  settings   <- interaction(blockData$Blocks, blockData$A, blockData$B, blockData$C, drop = TRUE)
  pureSS     <- sum(tapply(blockData$Result, settings, function(y) sum((y - mean(y))^2)))
  pureDf     <- nrow(blockData) - nlevels(settings)
  errorSS    <- referenceAnova["Residuals", "Sum Sq"]
  errorDf    <- referenceAnova["Residuals", "Df"]
  lackOfFitF <- ((errorSS - pureSS) / (errorDf - pureDf)) / (pureSS / pureDf)
  expect_equal(pureDf, 3)
  expect_equal(c(anovaRow("Pure error")[["adjss"]], anovaRow("Pure error")[["df"]]), c(pureSS, pureDf), tolerance = 1e-8)
  expect_equal(c(anovaRow("Lack of fit")[["adjss"]], anovaRow("Lack of fit")[["df"]], anovaRow("Lack of fit")[["fval"]],
                 anovaRow("Lack of fit")[["pval"]]),
               c(errorSS - pureSS, errorDf - pureDf, lackOfFitF,
                 stats::pf(lackOfFitF, errorDf - pureDf, pureDf, lower.tail = FALSE)), tolerance = 1e-8)
})

# Two block-like variables (Blocks and the point type of the design) with a linear model: each enters as a main effect
# with sum-to-zero contrasts and gets its own row in the block section of the ANOVA table. Verified against lm() and
# car::Anova() type III on the coded factors.
twoBlockData        <- codedBlockData
twoBlockData$PtType <- factor(blockData$PtType)
twoBlockFit   <- stats::lm(Result ~ A + B + C + Blocks + PtType, data = twoBlockData,
                           contrasts = list(Blocks = "contr.sum", PtType = "contr.sum"))
twoBlockAnova <- car::Anova(twoBlockFit, type = 3)

twoBlockOptions <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C"),
                              blocks = c("Blocks", "PtType"))
twoBlockOptions$rsmPredefinedModel <- TRUE
twoBlockOptions$rsmPredefinedTerms <- "linear"
set.seed(123)
twoBlockResults <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", twoBlockOptions, view = FALSE)
twoBlockRows    <- function(name) twoBlockResults[["results"]][["Result"]][["collection"]][[paste0("Result_", name)]][["data"]]

test_that("Two block variables: each has its own row in the block section of the ANOVA table, matching a type III ANOVA", {
  expect_identical(twoBlockResults[["status"]], "complete")
  anova  <- twoBlockRows("tableAnova")
  labels <- vapply(anova, rowLabel, character(1))
  expect_identical(labels[1:5], c("Model", "Blocks", "PtType", "Linear terms", "A"))
  for (term in c("Blocks", "PtType", "A", "B", "C")) {
    row <- Filter(function(row) rowLabel(row) == term, anova)[[1]]
    expect_equal(c(row[["adjss"]], row[["df"]], row[["fval"]], row[["pval"]]),
                 unname(unlist(twoBlockAnova[term, c("Sum Sq", "Df", "F value", "Pr(>F)")])), tolerance = 1e-8, label = term)
  }
})

test_that("Two block variables: the coded coefficients match lm() with sum-to-zero contrasts for both, without effects", {
  reference <- stats::coef(summary(twoBlockFit))
  rows      <- twoBlockRows("tableCoefficients")
  terms     <- vapply(rows, function(row) row[["terms"]], character(1))
  expect_setequal(terms, rownames(reference))
  for (row in rows) {
    expect_equal(c(row[["coef"]], row[["se"]], row[["tval"]], row[["pval"]]), unname(reference[row[["terms"]], ]),
                 tolerance = 1e-8, label = row[["terms"]])
    if (grepl("^(Blocks|PtType)", row[["terms"]])) # blocks have no effect
      expect_true(is.null(row[["effects"]]) || identical(row[["effects"]], ""), label = row[["terms"]])
  }
})

test_that("Two block variables with different numbers of levels: predictions average over the levels of each block", {
  # Blocks has 3 levels and PtType 3 (centre, cube, axial); a 2-level block checks the recycling of the shorter one
  predictionData          <- twoBlockData
  predictionData$Half     <- factor(rep_len(c("x", "y"), nrow(predictionData)))
  for (block in c("Blocks", "PtType", "Half"))
    contrasts(predictionData[[block]]) <- "contr.sum"
  fit      <- stats::lm(Result ~ A + B + C + Blocks + PtType + Half, data = predictionData)
  settings <- list(A = 0.3, B = -0.5, C = 0.1)
  x0       <- jaspQualityControl:::.doePredictionModelRow(fit, settings, predictionData, blocks = c("Blocks", "PtType", "Half"))
  grid     <- expand.grid(Blocks = levels(predictionData$Blocks), PtType = levels(predictionData$PtType),
                          Half = levels(predictionData$Half))
  grid$A   <- settings$A
  grid$B   <- settings$B
  grid$C   <- settings$C
  expect_true(attr(x0, "estimable"))
  expect_equal(unname(drop(x0 %*% stats::coef(fit))), mean(stats::predict(fit, grid)), tolerance = 1e-10)
})
