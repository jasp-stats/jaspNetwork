context("Library: BFI Network")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("NetworkAnalysis results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("BFI Network.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspNetwork::NetworkAnalysis(
          data = NULL,
          version = "0.96.3",
          centralityPlot = TRUE,
          centralityTable = TRUE,
          colorGroupVariables = list(optionKey = "variable", types = list("ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal", "ordinal"), value = list(list(variable = "A1"), list(variable = "A2"), list(variable = "A3"), list(variable = "A4"), list(variable = "A5"), list(group = "Conscientiousness", variable = "C1"), list(group = "Conscientiousness", variable = "C2"), list(group = "Conscientiousness", variable = "C3"), list(group = "Conscientiousness", variable = "C4"), list(group = "Conscientiousness", variable = "C5"), list(group = "Extraversion", variable = "E1"), list(group = "Extraversion", variable = "E2"), list(group = "Extraversion", variable = "E3"), list(group = "Extraversion", variable = "E4"), list(group = "Extraversion", variable = "E5"), list(group = "Neuroticism", variable = "N1"), list(group = "Neuroticism", variable = "N2"), list(group = "Neuroticism", variable = "N3"), list(group = "Neuroticism", variable = "N4"), list(group = "Neuroticism", variable = "N5"), list(group = "Openness", variable = "O1"), list(group = "Openness", variable = "O2"), list(group = "Openness", variable = "O3"), list(group = "Openness", variable = "O4"), list(group = "Openness", variable = "O5"))),
          legend = "specificPlot",
          manualColorGroups = list(list(name = "Agreeableness"), list(name = "Conscientiousness"), list(name = "Extraversion"), list(name = "Openness"), list(name = "Neuroticism")),
          networkPlot = TRUE,
          variables = ~ A1 + A2 + A3 + A4 + A5 + C1 + C2 + C3 + C4 + C5 + E1 + E2 + E3 + E4 + E5 + N1 + N2 + N3 + N4 + N5 + O1 + O2 + O3 + O4 + O5))

  snapshotTableNode <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_centralityTable"]]
  table <- snapshotTableNode[["data"]]
  # Absolute bounds on the standardized scores cover the observed platform
  # drift and allow for measured optimizer error.
  centralityPrecision <- list(closeness1 = list(rtol = 0, atol = 1e-6),
                              Strength1 = list(rtol = 0, atol = 7.5e-7),
                              "Expected influence1" = list(rtol = 0, atol = 3e-7))
  jaspTools::expect_snapshot_table(snapshotTableNode, "centrality", columns = centralityPrecision)

  reference <- jsonlite::read_json(testthat::test_path("_snaps", "library-BFI Network",
                                                     "centrality.table.json"))$data
  variables <- function(rows) vapply(rows, `[[`, character(1L), "Variable")
  scores <- function(rows, metric) vapply(rows, `[[`, numeric(1L), metric)
  nodes <- variables(table)
  expect_identical(nodes, variables(reference))
  for (metric in c("betweenness1", "closeness1", "Strength1", "Expected influence1")) {
    observed <- scores(table, metric)
    expected <- scores(reference, metric)
    expect_identical(rank(observed, ties.method = "min"), rank(expected, ties.method = "min"),
                     info = metric)
    if (metric %in% names(centralityPrecision)) {
      delta <- observed - expected
      worst <- which.max(abs(delta))
      bound <- centralityPrecision[[metric]]$atol
      expect_lte(abs(delta[worst]), bound,
                 label = sprintf("%s at %s (change %+.9g)", metric, nodes[worst], delta[worst]),
                 expected.label = sprintf("absolute bound %.9g", bound))
    }
  }

  snapshotTableNode <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_generalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "general")

  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_centralityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_centrality-plot")

  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_networkPlotContainer"]][["collection"]][["mainContainer_plotContainer_networkPlotContainer_Network"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  # qgraph 1.10.1 draws the second copy of the legend text transparently.
  name <- if (utils::packageVersion("qgraph") >= "1.10.1") "analysis-1_figure-2_single-label" else "analysis-1_figure-2_"
  jaspTools::expect_equal_plots(testPlot, name)

})

