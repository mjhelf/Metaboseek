context("Spectrum modules")

ms2scans <- function(values, n = 2){
  msdata <- isolate(values$MSData$data)
  i <- which(basename(names(msdata)) == "AA01.mzXML")
  data.frame(file = "AA01.mzXML",
             scan = seq(n),
             rt = msdata[[i]]@msnRt[seq(n)],
             stringsAsFactors = FALSE)
}

test_that("SpecplotWidget scales, zooms and marks peaks", {
  feed <- reactiveVal(list(spectrum = testSpectrum(), markermz = 250.0005))
  lay <- reactiveVal(list(active = TRUE, selectCallback = TRUE, brushDirection = "xy"))
  key <- reactiveVal(NULL)

  testModule(SpecplotWidget, reactives = feed, layout = lay, keys = key, {
    expect_equal(mod$marker$mz, 250)
    expect_equal(mod$data$intensity, c(25, 50, 75, 25, 100))
    expect_equal(mod$plotArgs$xrange, c(99, 401))

    # zoom in: tallest peak in view (3000) becomes 100
    setInputs(Mspec_brush = list(xmin = 150, xmax = 350, ymin = 0, ymax = 60))
    setInputs(Mspec_dblclick = list(x = 200, y = 50))
    expect_equal(mod$zoom$xrange, c(150, 350))
    expect_equal(mod$zoom$yrange, c(0, 80))
    expect_equal(mod$marker$intensity, 100)

    # changing only the labels keeps marker and zoom
    feed(c(feed(), list(k = 3)))
    session$flushReact()
    expect_equal(mod$zoom$xrange, c(150, 350))
    expect_equal(mod$marker$mz, 250)
    expect_equal(mod$plotArgs$k, 3)

    # zoom out
    setInputs(Mspec_brush = NULL)
    setInputs(Mspec_dblclick = list(x = 201, y = 50))
    expect_null(mod$zoom$xrange)

    # external zoom
    lay(c(lay(), list(xlink = list(id = 1, xrange = c(90, 260)))))
    session$flushReact()
    expect_equal(mod$zoom$xrange, c(90, 260))
    expect_equal(mod$zoom$origin, "link")

    feed(NULL)
    session$flushReact()
    expect_null(mod$plotArgs)
    expect_null(mod$marker)
  })
})

test_that("SpecModule2 loads single and merged scans", {
  v <- exampleValues()
  scans <- ms2scans(v)
  feed <- reactiveVal(list(scantable = scans[1, ], type = "ms2"))

  testModule(SpecModule2, values = v, reactives = feed, {
    raw <- isolate(v$MSData$data)[[which(basename(names(isolate(v$MSData$data))) == "AA01.mzXML")]]
    expect_equal(unname(mod$plotArgs$spectrum), unname(xcms::getMsnScan(raw, 1)))
    expect_equal(nrow(mod$specinfo), 1)
    expect_match(mod$plotArgs$fileName, "Parent m/z")

    feed(list(scantable = scans, type = "ms2"))
    session$flushReact()
    expect_equal(nrow(mod$specinfo), 2)

    # MS1 scans must come from the MS1 data
    feed(list(scantable = scans[1, ], type = "ms1"))
    session$flushReact()
    expect_equal(unname(mod$plotArgs$spectrum), unname(xcms::getScan(raw, 1)))
    expect_equal(mod$specinfo$msLevel, 1)

    feed(NULL)
    session$flushReact()
    expect_null(mod$plotArgs)
  })
})

test_that("SpecModule2 works without an MSnExp object", {
  v <- exampleValues()
  isolate(v$MSData$MSnExp <- NULL)
  testModule(SpecModule2, values = v,
             reactives = reactive(list(scantable = ms2scans(v), type = "ms2")), {
    expect_equal(nrow(mod$specinfo), 2)
    expect_true(all(mod$specinfo$msLevel == 2))
  })
})

test_that("SpecModule2 matches labels, sets the m/z query and exports", {
  v <- exampleValues()
  scans <- ms2scans(v, 1)
  raw <- isolate(v$MSData$data)[[which(basename(names(isolate(v$MSData$data))) == "AA01.mzXML")]]
  spec <- xcms::getMsnScan(raw, 1)
  top <- which.max(spec[, 2])
  labs <- data.frame(x = c(spec[top, 1], 1), y = c(100, 50), label = c("A", "B"),
                     stringsAsFactors = FALSE)

  testModule(SpecModule2, values = v,
             reactives = reactive(list(scantable = scans, type = "ms2", labels = labs,
                                       markermz = spec[top, 1])), {
    expect_equal(mod$plotArgs$labels$label, "A")
    expect_equal(mod$plotArgs$labels$y, unname(spec[top, 2]))
    expect_equal(isolate(v$GlobalOpts$mzquery.SpectrumMz), unname(spec[top, 1]))

    tab <- read.delim(out("peaklistButton"))
    expect_equal(colnames(tab), c("mz", "intensity"))
    expect_equal(nrow(tab), nrow(spec))
    expect_gt(file.size(out("pdfButton")), 1000)
    expect_true(length(out("specp-Mspec")$src) == 1)
  })
})

test_that("SpecModule2 shows nothing when inactive", {
  testModule(SpecModule2, values = exampleValues(),
             reactives = reactive(list(spectrum = testSpectrum())),
             layout = reactive(list(active = NULL)), {
    expect_null(mod$plotArgs)
  })
})

test_that("MultiSpecmodule keeps, compares, links and removes spectra", {
  spec2 <- data.frame(mz = c(100, 250, 500), intensity = c(10, 20, 30))
  feed <- reactiveVal(list(spectrum = testSpectrum()))

  testModule(MultiSpecmodule, values = exampleValues(), reactives = feed, {
    expect_equal(which(mod$active), 1)
    expect_null(mod$highlights[[1]])

    # not kept: replaced
    feed(list(spectrum = spec2))
    session$flushReact()
    expect_equal(which(mod$active), 1)
    feed(list(spectrum = testSpectrum()))
    session$flushReact()

    setInputs(checkkeep1 = TRUE)
    feed(list(spectrum = spec2))
    session$flushReact()
    expect_equal(which(mod$active), 1:2)
    expect_equal(mod$highlights[[1]]$mz, c(100, 250))
    expect_equal(mod$highlights[[2]]$intensity, c(10, 20))
    expect_equal(mod$maxxrange, c(99, 501))

    # zooming one spectrum zooms the other
    setInputs(`Spec1-specp-Mspec_brush` = list(xmin = 90, xmax = 260, ymin = 0, ymax = 100))
    setInputs(`Spec1-specp-Mspec_dblclick` = list(x = 100, y = 50))
    session$flushReact()
    expect_equal(mod$xlink$xrange, c(90, 260))
    expect_equal(mod$feeds[[2]]$reactives$spectrum, spec2)
    expect_match(outputHTML(out("multiOut")), "removespec2")
    expect_gt(file.size(out("pdfButton")), 1000)

    # no highlights without comparison
    setInputs(checkCompare = FALSE)
    expect_null(mod$highlights[[1]])
    setInputs(checkCompare = TRUE)

    setInputs(removespec1 = 1)
    expect_equal(which(mod$active), 1)
    expect_equal(mod$feeds[[1]]$reactives$spectrum, spec2)
    expect_false(any(mod$keep))
  })
})

test_that("GroupedEICModule shows the MS1 spectrum at the EIC maximum", {
  v <- exampleValues()
  testModule(GroupedEICModule, values = v,
             .inputs = list(RtCorrActive = FALSE, ShowSpec = FALSE, miniPlots = FALSE), {
    expectOutputs("mainPlotEICs", "mainPlotEICsPre", "reltocheck", "subtitleSelect", "selectLayout-activeTable")
    # spectrum is only shown on request
    expect_null(mod$iSpec1$plotArgs)
    
    setInputs(ShowSpec = TRUE)
    mz <- FeatureTable(v)$df$mz[1]
    expect_equal(mod$iSpec1$specinfo$msLevel, 1)
    expect_lt(abs(mod$iSpec1$specinfo$retentionTime - FeatureTable(v)$df$rt[1]), GlobalOpts(v)$RTwindow)
    expect_equal(mod$iSpec1$plotArgs$xrange, c(mz - 10, mz + 10))
    expect_equal(mod$iSpec1$marker$mz, mz, tolerance = 1e-5)
    expectOutputs("Spec1-specAll", "Spec1-specp-Mspec")
    
    selectedRows(v) <- 2
    session$flushReact()
    out("mainPlotEICsPre")
    expect_equal(mean(mod$iSpec1$plotArgs$xrange), FeatureTable(v)$df$mz[2])
    
    setInputs(reltoCheck = TRUE, subtitleselect = c("comments", "mz"))
    expect_true(mod$reltoCheck)
    expect_gt(file.size(out("pdfButton")), 1000)
    
    MSData(v)$massShifts <- list(labs = c("a", "b"), shifts = c(0, 1.00335))
    session$flushReact()
    expectOutputs("adductPlot", "adductLegend")
  })
})

test_that("closestMS1scans finds MS1 scans for MS2 scans", {
  msdata <- exampleData()$MSD$data
  scans <- ms2scans(exampleValues())
  res <- Metaboseek:::closestMS1scans(rbind(scans, data.frame(file = "missing.mzXML", scan = 1, rt = 1)), msdata)
  raw <- msdata[[which(basename(names(msdata)) == "AA01.mzXML")]]
  expect_equal(nrow(res), 2)
  expect_equal(res$rt, raw@scantime[res$scan])
  expect_equal(abs(res$rt - scans$rt), sapply(scans$rt, function(x){min(abs(raw@scantime - x))}))
})

test_that("FeatureReportModule shows and exports EICs, MS1 and MS2 spectra", {
  v <- exampleValues()
  feed <- reactiveVal(NULL)
  scans <- ms2scans(v)
  testModule(FeatureReportModule, values = v, MS2feed = feed,
             .inputs = list(RtCorrActive = FALSE, ShowSpec = FALSE, miniPlots = FALSE), {
    expectOutputs("mainPlotEICs", "mainPlotEICsPre", "reltocheck", "subtitleSelect")
    expect_null(mod$iSpec1$plotArgs)
    
    # without MS2 data, MS1 spectrum is shown on request
    setInputs(ShowSpec = TRUE)
    expect_equal(nrow(mod$iSpec1$specinfo), 1)
    withoutMS2 <- file.size(out("pdfButton"))
    expect_gt(withoutMS2, 1000)
    setInputs(ShowSpec = FALSE)
    
    # with MS2 data, it is always shown and matches the MS2 scans
    feed(list(scantable = scans, type = "ms2", markermz = 200, k = 20))
    session$flushReact()
    mz <- FeatureTable(v)$df$mz[1]
    expect_true(all(mod$iSpec1$specinfo$msLevel == 1))
    expect_equal(mod$iSpec1$plotArgs$xrange, c(mz - 3, mz + 7))
    expectOutputs("Spec1-specAll", "ms2spec-specAll", "ms2spec-specp-Mspec")
    expect_gt(file.size(out("pdfButton")), 1000)
  })
})

test_that("siriusLabels makes labels for fragments above the threshold", {
  tree <- list(fragments = list(list(mz = 100, relativeIntensity = 0.5, molecularFormula = "CH4"),
                                list(mz = 200, relativeIntensity = 0.01, molecularFormula = "C2H6")))
  labs <- Metaboseek:::siriusLabels(tree)
  expect_equal(nrow(labs), 1)
  expect_equal(labs[[1]], 100)
  expect_match(paste(unlist(labs), collapse = " "), "CH4")
  expect_null(Metaboseek:::siriusLabels(NULL))
})

test_that("MS2BrowserModule finds, selects and shows MS2 scans", {
  v <- exampleValues()
  # feature with MS2 data
  isolate({
    raw <- MSrawData(v)[[which(basename(names(MSrawData(v))) == "AA01.mzXML")]]
    FTlist(v)[["table1"]]$df$mz[2] <- raw@msnPrecursorMz[1]
    FTlist(v)[["table1"]]$df$rt[2] <- raw@msnRt[1]
    MainTable(v)$liveView <- FeatureTable(v)$df
    GlobalOpts(v)$SiriusUseMS1 <- TRUE
  })
  
  testModule(MS2BrowserModule, values = v, .inputs = list(ppmSearch = 5, rtSearch = 60), {
    expectOutputs("searchcontrol", "network", "showSirius-getsiriusbutton", "getSirius-getsiriusbutton")
    
    selectedRows(v) <- 2
    session$flushReact()
    expect_gt(nrow(mod$spectab), 1)
    expect_true(all(abs(mod$spectab$parentMz - raw@msnPrecursorMz[1]) < 0.01))
    expect_gt(nchar(mod$ms1splash), 0)
    expectOutputs("scantab-maintable", "specview1-specAll", "specview1-specp-Mspec", "freport-ms2spec-specAll")
    
    # all scans are shown as merged spectrum in the comparison, or only the selected scan
    expect_equal(nrow(mod$iSpec2$feeds[[1]]$reactives$scantable), nrow(mod$spectab))
    setInputs(`scantab-maintable_select` = list(select = list(r = 1, r2 = 1, c = 1, c2 = 1)))
    expect_equal(mod$iSpec2$feeds[[1]]$reactives$scantable$scan, mod$spectab$scan[1])
    expect_equal(mod$iSpec2$feeds[[1]]$reactives$markermz, mod$spectab$parentMz[1])
  })
})
