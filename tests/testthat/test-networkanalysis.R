context("Network Analysis")

# does not test
# - error handling
# - bootstrapping
# - plots or graphical options

options <- jaspTools::analysisOptions("NetworkAnalysis")
options$estimator <- "ebicGlasso"
options$variables <- c("contNormal", "contcor1", "contcor2")
options$variables.types <- rep("scale", length(options$variables))
options$centralityTable <- TRUE
options$clusteringTable <- TRUE
results <- jaspTools::runAnalysis("NetworkAnalysis", "test.csv", options)

test_that("generalTB table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_generalTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.333333333333333, 3, "2 / 3")
  )
})

test_that("centralityTB table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_centralityTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(-0.577350269189626, -1.12003079401266, -1.14291478283658, -1.14291478283658,
                           "contNormal", 1.15470053837925, 0.803219560925303, 0.713968266021615,
                           0.713968266021615, "contcor1", -0.577350269189626, 0.316811233087358,
                           0.428946516814968, 0.428946516814968, "contcor2")
  )
})

test_that("clusteringTB table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_clusteringTable"]][["data"]]
  # All four coefficients are tied at zero, so compare them by variable name.
  table <- table[order(vapply(table, `[[`, character(1L), "Variable"), method = "radix")]
  jaspTools::expect_equal_tables(table,
                      list("contNormal", 0, 0, 0, 0, "contcor1", 0, 0, 0, 0, "contcor2", 0, 0, 0, 0))
})

options <- jaspTools::analysisOptions("NetworkAnalysis")
options$bootstrap <- TRUE
options$bootstrapSamples <- 2
options$centralityPlot <- TRUE
options$clusteringPlot <- TRUE
options$networkPlot <- TRUE
options$legend <- "allPlots"
options$variableNamesShown <- "inNodes"
options$centralityTable <- TRUE
options$clusteringTable <- TRUE
options$variables <- c("A1", "A2", "A3", "A4", "A5")
options$variables.types <- rep("scale", length(options$variables))
estimators <- c("ebicGlasso","cor","pcor","isingFit","isingSampler","huge")
file <- testthat::test_path("networkResults.rds")

# run the code below to create the .rds object
# clearEverythingButData <- function(x) {
#  # a small helper to remove everything but the data from the jaspResults objects to save.
#   if (is.list(x) && !is.null(x[["data"]])) {
#     return(x["data"])
#   } else {
#     x <- Filter(is.list, x)
#     return(lapply(x, clearEverythingButData))
#   }
# }
#
# results <- vector("list", length(estimators))
# names(results) <- names(estimators)
# for (e in estimators) {
#   options$estimator <- e
#   set.seed(1)
#   results[[e]] <- jaspTools::runAnalysis(name = "NetworkAnalysis", dataset = "BFI Network.csv", options = options, view = FALSE)["results"]
#   results[[e]] <- clearEverythingButData(results[[e]])
#   cat(sprintf("\n\t\t\tFinished estimator %s [%2d/%2d]\n\n", e, which(estimators == e), length(estimators)))
# }
# saveRDS(results, file = file)
storedResults <- readRDS(file)

options("jaspRoundToPrecision" = function(x) signif(round(x, digits = 3), digits = 3))
for (estimator in estimators) {


  # These three references use polychoric correlations for the ordered
  # BFI responses. The other estimators consume the numeric scores.
  type <- if (estimator %in% c("ebicGlasso", "cor", "pcor")) "ordinal" else "scale"
  options$variables.types <- rep(type, length(options$variables))
  options$estimator <- estimator
  # Reproduce the two bootstrap samples used by the references. jaspBase
  # stopped selecting the historical sampler in 0.20.5.
  results <- withr::with_seed(1, .rng_sample_kind = "Rounding",
    jaspTools::runAnalysis("NetworkAnalysis", "BFI Network.csv", options))

  test_that(paste0(estimator, ": Centrality measures per variable table results match"), {
    table    <- results                   [["results"]][["mainContainer"]][["collection"]][["mainContainer_centralityTable"]][["data"]]
    oldTable <- storedResults[[estimator]][["results"]][["mainContainer"]][["collection"]][["mainContainer_centralityTable"]][["data"]]
    jaspTools::expect_equal_tables(table, jaspTools:::collapseTestTable(oldTable))
  })

  test_that(paste0(estimator, ": Clustering measures per variable table results match"), {
    table    <- results                   [["results"]][["mainContainer"]][["collection"]][["mainContainer_clusteringTable"]][["data"]]
    oldTable <- storedResults[[estimator]][["results"]][["mainContainer"]][["collection"]][["mainContainer_clusteringTable"]][["data"]]
    # The clustering results have the same values but a different row order.
    # Match each variable to its own four coefficients in the archived table.
    byVariable <- function(rows) rows[order(vapply(rows, `[[`, character(1L), "Variable"), method = "radix")]
    table <- byVariable(table)
    oldTable <- byVariable(oldTable)
    jaspTools::expect_equal_tables(table, jaspTools:::collapseTestTable(oldTable))
  })

  test_that(paste0(estimator, ": Summary of Network table results match"), {
    table    <- results                   [["results"]][["mainContainer"]][["collection"]][["mainContainer_generalTable"]][["data"]]
    oldTable <- storedResults[[estimator]][["results"]][["mainContainer"]][["collection"]][["mainContainer_generalTable"]][["data"]]
    jaspTools::expect_equal_tables(table, jaspTools:::collapseTestTable(oldTable))
  })

  test_that(paste0(estimator, ": Bootstrapped edge plot matches"), {
    if (estimator == "isingSampler")
      skip("Cannot reliably test Bootstrapped edge plot for isingSampler")
    plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_bootstrapContainer"]][["collection"]][["mainContainer_bootstrapContainer_EdgeStabilityPlots"]][["collection"]][["mainContainer_bootstrapContainer_EdgeStabilityPlots_Network"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, paste0(estimator, "-bootstrapped-edges"))
  })

  test_that(paste0(estimator, ": Bootstrapped centrality plot matches"), {
    plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_bootstrapContainer"]][["collection"]][["mainContainer_bootstrapContainer_statisticsCentralityPlots"]][["collection"]][["mainContainer_bootstrapContainer_statisticsCentralityPlots_Network"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    # The diagonal fill values are internal palette keys. Decode the node
    # labels but keep these keys paired with the original manual scale.
    decoded <- jaspTools:::decode_ggplot_data(testPlot)
    decoded$data$fill <- testPlot$data$fill
    # Draw the non-overlapping tiles in label order, independent of how
    # the native column IDs sort (for example 10 before 4).
    tiles <- decoded$data
    decoded$data <- tiles[order(as.character(tiles$id1), as.character(tiles$id2)), ]
    jaspTools:::expect_plot_with_fallback(paste0(estimator, "-bootstrapped-centrality"), decoded)
  })

  test_that(paste0(estimator, ": Centrality Plot matches"), {
    skip("Cannot reliably test Centrality Plots")
    plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_centralityPlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, paste0(estimator, "-centrality-plot"))
  })

  test_that(paste0(estimator, ": Clustering Plot matches"), {
    skip("Cannot reliably test Clustering Plots")
    plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_clusteringPlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, paste0(estimator, "-clustering-plot"))
  })

  test_that(paste0(estimator, ": Network plot matches"), {
    if (estimator == "isingSampler")
      skip("Cannot reliably test Network plot for isingSampler")
    plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_networkPlotContainer"]][["collection"]][["mainContainer_plotContainer_networkPlotContainer_Network"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, paste0(estimator, "-network-plot"))
  })
}
options("jaspRoundToPrecision" = NULL)

# test error check

set.seed(123)
n <- 50
p <- 5
dataset <- matrix(rnorm(n * p), n, p)
dataset[sample(n, 0.5 * n), ] <- NA
dataset <- as.data.frame(dataset)
options <- jaspTools::analysisOptions("NetworkAnalysis")
options$estimator <- "ebicGlasso"
options$variables <- c("V1", "V2", "V3")
options$variables.types <- rep("scale", length(options$variables))
results <- jaspTools::runAnalysis("NetworkAnalysis", dataset, options)

test_that("Too many missing rows returns an error", {
  r <- results[["results"]]
  expect_identical(results[["status"]], "validationError")
  expect_true(any(grepl("rows", results[["results"]][["errorMessage"]], ignore.case = TRUE)), label = "Entirely missing rows check")
})


# test incorrect layout input does not crash ----

set.seed(123)
n <- 50
p <- 3
dataset <- as.data.frame(matrix(rnorm(n * (p-1)), n, p-1))
dataset$V3 <- dataset$V1 + dataset$V2 + rnorm(n)
dataset$layoutX <- factor(c("V1 = 1", "V2 = 0"))
dataset$layoutY <- factor(c("V1 = 1", "V2 = 0"))
options <- jaspTools::analysisOptions("NetworkAnalysis")
options$estimator <- "ebicGlasso"
options$variables <- c("V1", "V2", "V3")
options$variables.types <- rep("scale", length(options$variables))
options$layoutX <- "layoutX"
options$layoutY <- "layoutY"
options$networkPlot <- TRUE
results <- jaspTools::runAnalysis("NetworkAnalysis", dataset, options)

test_that("Incorrect user layout shows a warning", {
  footnote <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_generalTable"]][["footnotes"]][[1]]$text
  expect_identical(footnote, "Supplied data for layout was not understood and instead a circle layout was used. X-Coordinates for variable V3 was not understood. Y-Coordinates for variable V3 was not understood.")

  layout <- results[["state"]][["figures"]][[1L]][["obj"]][["layout"]]
  expect_equal(layout, structure(c(-0.154179671844446, -1, 1, -1, 1, 0.354868971143063), .Dim = 3:2))
})

# test partial correlation networks work for all thresholds.
options <- jaspTools::analysisOptions("NetworkAnalysis")
options$estimator <- "pcor"
options$variables <- c(paste0("A", 1:5), paste0("O", 1:5), paste0("E", 1:5))
options$variables.types <- rep("ordinal", length(options$variables))
options$networkPlot <- TRUE
options$thresholdBox <- "method"

thresholdWeights <- readRDS(testthat::test_path("networkResultsParCorThresholds.rds"))
set.seed(147)
thresholdMethods <- c("sig", "bonferroni", "locfdr", "holm", "hochberg", "hommel", "BH", "BY", "fdr")
for (thresholdMethod in thresholdMethods) {

  options$thresholdMethod <- thresholdMethod
  results <- jaspTools::runAnalysis(dataset = "BFI Network.csv", options = options)

  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_networkPlotContainer"]][["collection"]][["mainContainer_plotContainer_networkPlotContainer_Network"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  test_that(paste0("parcor-threshold-", thresholdMethod, ": Network Plot matches"), {
    # The archived weights have rows in CSV order (A, E, O) and columns
    # in selection order (A, O, E). Check every weight before the layout.
    nodes <- jaspBase::decodeColNames(testPlot$graphAttributes$Nodes$labels)
    expect_identical(nodes, c(paste0("A", 1:5), paste0("E", 1:5), paste0("O", 1:5)))
    reference <- as.matrix(thresholdWeights[[thresholdMethod]][nodes])
    edges <- testPlot$Edgelist
    weights <- matrix(0, length(nodes), length(nodes))
    weights[cbind(edges$from, edges$to)] <- edges$weight
    weights <- weights + t(weights)
    expect_identical(weights != 0, unname(reference) != 0)
    expect_equal(weights, unname(reference), tolerance = 1e-6)
    jaspTools::expect_equal_plots(test = testPlot, paste0("parcor-threshold-", thresholdMethod))
  })
}


# test that the threshold options of (partial) correlation networks do not change EBICglasso.
# The form only shows them for cor and pcor, but they keep their values when the estimator changes.
options <- jaspTools::analysisOptions("NetworkAnalysis")
options$estimator <- "ebicGlasso"
options$variables <- c(paste0("A", 1:5), paste0("C", 1:5), paste0("E", 1:5))
options$variables.types <- rep("scale", length(options$variables))
options$centralityTable <- TRUE
results <- jaspTools::runAnalysis("NetworkAnalysis", "BFI Network.csv", options)
refCentralityTable <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_centralityTable"]][["data"]]

# bootnet::estimateNetwork(data, default = "EBICglasso", corMethod = "cor_auto", tuning = 0.5, sampleSize = "maximum")
# on these 15 variables gives 80 nonzero edges out of 105 (sparsity 25 / 105); with threshold = TRUE it gives 49 out of 105
for (thresholdBox in c("method", "value")) {

  options$thresholdBox    <- thresholdBox
  options$thresholdMethod <- "sig"
  options$thresholdValue  <- 0.3
  results <- jaspTools::runAnalysis("NetworkAnalysis", "BFI Network.csv", options)

  test_that(paste0("EBICglasso ignores the threshold ", thresholdBox, " of (partial) correlation networks"), {
    table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_generalTable"]][["data"]]
    jaspTools::expect_equal_tables(table, list(25 / 105, 15, "80 / 105"))

    table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_centralityTable"]][["data"]]
    jaspTools::expect_equal_tables(table, jaspTools:::collapseTestTable(refCentralityTable))
  })
}
