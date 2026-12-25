context("Option, peptide and general modules")

test_that("MseekOptions does not save settings in testMode", {
  configfile <- system.file("config", "MseekOptions.json", package = "Metaboseek")
  before <- tools::md5sum(configfile)
  localMseekOptions(PPMwindow = 123)
  MseekOptions(plotCols = 7)
  expect_true(.MseekOptions$testMode)
  expect_equal(.MseekOptions$PPMwindow, 123)
  expect_equal(.MseekOptions$plotCols, 7)
  expect_equal(tools::md5sum(configfile), before)
})

test_that("EICOptionsModule changes settings", {
  localMseekOptions(testMode = TRUE)
  v <- exampleValues()
  testModule(EICOptionsModule, values = v, {
    expectOutputs("TICtoggle", "RTwindow", "RTtoggle", "PPMwindow", "plotCols")
    setInputs(TICtoggle = TRUE, RTwindow = 45, RTtoggle = TRUE, PPMwindow = 8, plotCols = 3)
    expect_true(GlobalOpts(v)$TICtoggle)
    expect_equal(GlobalOpts(v)$RTwindow, 45)
    expect_true(GlobalOpts(v)$RTtoggle)
    expect_equal(GlobalOpts(v)$PPMwindow, 8)
    expect_equal(GlobalOpts(v)$plotCols, 3)
    expect_equal(.MseekOptions$PPMwindow, 8)
  })
})

test_that("GlobalOptionsModule changes settings", {
  examples <- system.file("extdata", "examples", package = "Metaboseek")
  localMseekOptions(filePaths = c(examples = examples))
  v <- exampleValues()
  testModule(GlobalOptionsModule, values = v, {
    expectOutputs("EnabledCores", "pAdjustMethod", "perPage")
    setInputs(EnabledCores = 2, padjustmethod = "BH", perPage = 50)
    expect_equal(GlobalOpts(v)$enabledCores, 2)
    expect_equal(GlobalOpts(v)$p.adjust.method, "BH")
    expect_equal(GlobalOpts(v)$perPage, 50)
    
    setInputs(`msFolder-folder` = folderInput("ms1"))
    expect_equal(basename(GlobalOpts(v)$msdatabaseFolder), "ms1")
  })
})

test_that("MzqueryModule calculates molecular formulas", {
  v <- exampleValues()
  isolate({FTlist(v)[["table1"]]$df$mz[1] <- 181.0707})
  testModule(MzqueryModule, values = v, reactives = reactive(list(mz = list("feature table" = 181.0707))), 
             .inputs = list(selelements = c("C", "H", "O"), mzcharge = 1, mzppm = 5, minUnsat = -5, maxUnsat = 40,
                            minelements = "", maxelements = "", selparity = "either", maxcounts = TRUE,
                            valencefilter = TRUE, hcratio = TRUE, moreratios = TRUE, elementheuristic = TRUE,
                            source = "feature table", mzquery = 0, autoCalc = FALSE), {
    expectOutputs("mzUI")
    expect_match(outputHTML(out("mzInfo")), "181.0707")
    expect_equal(GlobalOpts(v)$mzquery.mzppm, 5)
    
    setInputs(mzButton = 1)
    expect_match(out("hot1"), "C6H1[23]O6")
    expect_match(outputHTML(out("mzInfo2")), "Showing results for m/z")
    
    # nothing to be found
    setInputs(source = "custom", mzquery = 1.5, mzButton = 2)
    expect_match(outputHTML(out("mzInfo2")), "No molecular formulas found")
    
    setInputs(mzButton2 = 1)
    expect_match(FeatureTable(v)$df$predicted_MFs[1], "C6H1[23]O6")
  })
})

#feature table with a peptide that has an MS2 spectrum in the example data
peptideValues <- function(){
  v <- exampleValues()
  isolate({
    FTlist(v)[["table1"]]$df$seq <- "LLICSAK"
    FTlist(v)[["table1"]]$df$charge <- 2
    MainTable(v)$liveView <- FeatureTable(v)$df
    GlobalOpts(v)$Peptides.fixedMods <- c(C = 57.02146)
    GlobalOpts(v)$Peptides.variableMods <- data.frame(active = TRUE, tag = "Ep", min = 0, max = 1, AAs = "",
                                                      formula = "", mass = 1.00628, stringsAsFactors = FALSE)
  })
  return(v)
}

test_that("PeptideCalcModule calculates peptide masses", {
  v <- peptideValues()
  testModule(PeptideCalcModule, values = v, {
    expectOutputs("calcbutton-modButton")
    setInputs(seqsel = "seq", chargesel = "charge", checkptms = FALSE)
    setInputs(abutton = 1)
    expect_equal(activeFT(v), "table3")
    # C33H62N8O9S + carbamidomethyl, [M+2H]2+
    expect_equal(FeatureTable(v)$df$mz[1], 402.7365, tolerance = 1e-5)
    
    activeFT(v) <- "table1"
    setInputs(checkptms = TRUE, abutton = 2)
    expect_equal(nrow(FeatureTable(v)$df), 12)
  })
})

test_that("PeptideModificationsModule sets modifications", {
  protectConfig("variableMods.tsv")
  v <- exampleValues()
  testModule(PeptideModificationsModule, values = v, {
    expectOutputs("fixedtab-maintable", "variabletab-maintable")
    expect_equal(GlobalOpts(v)$Peptides.fixedMods, c(C = 57.02146))
    
    tab <- data.frame(active = c(TRUE, FALSE), tag = c("A", "B"), min = 0, max = 1, AAs = "K",
                      formula = "", mass = c(10, 20), stringsAsFactors = FALSE)
    setInputs(`variabletab-maintable` = hotInput(tab))
    expect_equal(GlobalOpts(v)$Peptides.variableMods$tag, "A")
  })
})

test_that("PeptideSequencePlotWidget and PeptideAnnotationModule annotate fragments", {
  v <- peptideValues()
  frags <- MSnbase::calculateFragments("LLICSAK", z = 1, verbose = FALSE,
                                       modifications = c(C = 57.02146),
                                       neutralLoss = list(water = character(0), ammonia = character(0)))
  isolate({MSData(v)$MS2.selected <- list(spectrum = as.matrix(data.frame(mz = sort(frags$mz), intensity = 100)),
                                          specinfo = data.frame(filename = "a.mzXML", acquisitionNum = 1,
                                                                retentionTime = 1, precursorMZ = 402.7365,
                                                                stringsAsFactors = FALSE))})
  peptideInputs <- list(autocalc = FALSE, mzcheck = TRUE, ppmmatch = 5, `ms2sel-ppmSearch` = 5,
                        `ms2sel-rtSearch` = 15, `ms2sel-rtcheck` = TRUE)
  labels <- NULL
  
  testModule(PeptideAnnotationModule, values = v, .inputs = peptideInputs, {
    selection <- list(spectrum = as.matrix(data.frame(mz = sort(frags$mz), intensity = 100)),
                      specinfo = data.frame(filename = "a.mzXML", acquisitionNum = 1,
                                            retentionTime = 1, precursorMZ = 402.7365,
                                            stringsAsFactors = FALSE))
    MSData(v)$MS2.selected <- selection
    session$flushReact()
    setInputs(annotateButton = 1)
    labels <<- MSData(v)$MS2.selected$labels
    expect_gt(nrow(labels), 5)
    expect_true(all(c("b", "y") %in% substr(labels$type, 1, 1)))
    expectOutputs("pepseq-renderedPlot", "pepseq-plotSeq")
    expect_gt(file.size(out("pdfButton")), 1000)
  })
  
  testModule(PeptideSequencePlotWidget, 
             reactives = reactive(list(peaklabels = labels, sequence = "LLICSAK", parseLabels = FALSE,
                                       sortby = "intensitySpec", cx = 2)), {
    expect_match(outputHTML(out("renderedPlot")), "height:550px")
    expectOutputs("plotSeq")
  })
})

test_that("ModalWidget and SwitchButton work", {
  testModule(ModalWidget, reactives = reactive(list(fp = p("content"))),
             static = list(tooltip = "tip", title = "title", label = "mylabel", icon = NULL), {
    expect_match(outputHTML(out("modButton")), "mylabel")
    setInputs(modbutton = 1)
    expect_false(mod$done)
  })
  
  testModule(SwitchButton, {
    expect_equal(mod$state, "on")
    expect_match(outputHTML(out("swBu")), "it's on|it&#39;s on")
    setInputs(switchButton = 1)
    expect_equal(mod$state, "off")
    expect_match(outputHTML(out("swBu")), "it's off|it&#39;s off")
    setInputs(switchButton = 2)
    expect_equal(mod$state, "on")
  })
})

test_that("updaterModule shows update instructions", {
  set <- list(package = "Metaboseek", refs = "master", active = TRUE)
  testModule(updaterModule, tag = "mod", set = set, {
    expect_match(outputHTML(out("updateUI")), "most stable version")
  })
  set$active <- FALSE
  testModule(updaterModule, tag = "mod", set = set, {
    expect_equal(outputHTML(out("updateUI")), "")
  })
})

test_that("xcmsWidget changes and exports settings", {
  withr::local_dir(testFolder()) # settings are written to the working directory
  files <- names(exampleData()$MSD$data)[1:2]
  testModule(xcmsWidget, externalFilegroups = reactive(data.frame(File = files, Group = c("A", "B"))), {
    expect_equal(mod$active, "filegroups")
    expect_equal(mod$params$filegroups$File, files)
    expectOutputs("defaultSelector", "defaultDescription", "xcms_selectTab", "xcms_settingstab",
                  "noRtCorrCheck", "outputSelection", "rtCorrCheck", "summary")
    
    setInputs(selDefault = "Metaboseek_defaults", xcms_selectTab = "centWave")
    expect_equal(mod$active, "centWave")
    setInputs(intensityselect = FALSE, fillpeaksselect = TRUE, cameraselect = TRUE, runrtcorrcheck = FALSE)
    outputs <- mod$params$outputs
    expect_false(outputs["peaktable_grouped", "MOSAIC_intensities"])
    expect_true(outputs["peaktable_grouped", "xcms_peakfilling"])
    expect_true(outputs["peaktable_grouped_Rtcorr", "CAMERA_analysis"])
    expect_false(outputs["peaktable_grouped_Rtcorr", "Value"])
    
    zipfile <- out("xcms_settingsDL")
    expect_true(all(c("centWave.csv", "filegroups.csv", "postProcessingSettings.json") %in%
                      unzip(zipfile, list = TRUE)$Name))
    
    # load the same settings again
    setInputs(runrtcorrcheck = TRUE)
    setInputs(xcms_settingsLoad = list(datapath = zipfile, name = "settings.zip"))
    expect_false(mod$params$outputs["peaktable_grouped_Rtcorr", "Value"])
  })
})
