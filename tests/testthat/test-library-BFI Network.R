context("Library: BFI Network")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("NetworkAnalysis results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "BFI Network.jasp")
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

  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_centralityTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-1.6513292300779, -1.05798470449231, "A1", -1.09565746914242,
     -1.14118582335767, 0.152089404774279, 0.689144196754591, "A2",
     0.59647761833622, 0.14293662979987, 0.823670805232667, -0.359101093192487,
     "A3", 1.01951139020588, 0.522764098902241, -0.135270553717043,
     -1.50222545011437, "A4", 0.38496073240139, -0.0632630294191374,
     0.788137225299712, -0.748161188583052, "A5", -0.0380730394682693,
     0.738528487196611, -0.240479691094557, -1.32254605243412, "C1",
     -1.30717435507725, -1.17835856377718, 0.88968732488647, 1.22229047850819,
     "C2", 1.54830360504295, 0.68411621759284, -0.803714831609128,
     -1.70618747322019, "C3", -1.41293279804466, -1.14953610748174,
     -0.598703785047482, 1.64920796902063, "C4", 0.38496073240139,
     0.0855646388376266, -0.909781372040937, 0.149361973487395, "C5",
     0.59647761833622, 0.661833888128196, -1.77612425886579, -0.202601768367872,
     "E1", -1.41293279804466, -0.474160516239753, -1.21648444236629,
     1.38895740706304, "E2", 0.279202289433975, 1.10767605111305,
     1.11733132836905, 0.190421178171456, "E3", 0.490719175368805,
     0.212491088055956, -0.971071685066727, 1.30176670101732, "E4",
     1.33678671910812, 1.44859139352514, -0.378319081915454, 1.28857754299731,
     "E5", -0.249589925403099, 1.21543925631341, 1.72264357431816,
     0.649899993369341, "N1", -0.355348368370514, -1.76708191722673,
     1.28136848392522, 0.145921930350161, "N2", -1.41293279804466,
     -2.33983973089284, 1.4775301480942, -0.709502423935733, "N3",
     1.12526983317329, -0.723833699545756, 1.01528189896395, 0.268741495124747,
     "N4", 1.8655789339452, 0.545796652041065, 0.880922955684929,
     0.283896950737301, "N5", 0.279202289433975, 0.467014713133418,
     -0.0683796993492064, -0.986347243299555, "O1", -1.41293279804466,
     -0.57402093876664, -0.384293334812996, -1.35289595859812, "O2",
     -0.989899026175004, -0.50376214874538, -0.542678251122676, 1.09058200199233,
     "O3", 0.173443846466561, 0.322959064938535, 0.513661351676756,
     -0.328928177603117, "O4", 0.279202289433975, 1.68154894865201,
     -0.985694284139212, -0.0422882847528799, "O5", -0.672623697272759,
     0.0777813472228413))

  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_generalTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(0.396666666666667, 25, "181 / 300"))

  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_centralityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_centrality-plot")

  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_networkPlotContainer"]][["collection"]][["mainContainer_plotContainer_networkPlotContainer_Network"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_")

})

