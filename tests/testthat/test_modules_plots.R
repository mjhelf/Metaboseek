context("Plot modules")

test_that("PlotModule and DownloadPlotWidget show and export plots", {
  p <- ggplot2::ggplot(data.frame(a = 1:3, b = 1:3), ggplot2::aes(a, b)) + ggplot2::geom_point()
  testModule(PlotModule, reactives = reactive(list(plot = p, interactive = FALSE)), {
    expectOutputs("fplot", "dlbutton-getbutton-modButton")
  })
  testModule(PlotModule, reactives = reactive(list(plot = p, interactive = TRUE)), {
    expectOutputs("iplot")
  })
  
  testModule(DownloadPlotWidget, R.plot = reactive(p), {
    expectOutputs("getbutton-modButton")
    setInputs(fname = "myplot", fformat = "pdf", inchwidth = 5, inchheight = 5)
    expect_equal(basename(out("downloadPlot")), "myplot.pdf")
    expect_gt(file.size(out("downloadPlot")), 1000)
    expect_equal(nrow(read.delim(out("downloadData"))), 3)
  })
})

test_that("PlotBrowserModule plots the selected columns", {
  df <- data.frame(PCA__1 = 1:5, PCA__2 = 5:1, size = 1:5, name = letters[1:5], stringsAsFactors = FALSE)
  testModule(PlotBrowserModule, reactives = reactive(reactiveValues(PCAtable = df, active = TRUE)),
             static = list(patterns = list(axis = "PCA__", color = "", hover = "")), {
    expect_equal(mod$axisChoices, c("PCA__1", "PCA__2"))
    expect_equal(c(mod$x, mod$y), c("PCA__1", "PCA__2"))
    expectOutputs("interactiveCheck", "logCheck", "volcanoCheck", "xSelect", "ySelect", "Color", "Text", "Plot1-fplot")
    
    setInputs(xselect = "PCA__2", yselect = "PCA__1", color = "name", logcheck = FALSE)
    expect_s3_class(mod$plot, "ggplot")
    expect_equal(rlang::as_label(mod$plot$mapping$x), "PCA__2")
    
    setInputs(interactivecheck = TRUE, text = "size")
    expect_true(mod$interactive)
    expectOutputs("Plot1-iplot")
  })
})

test_that("PcaViewModule shows PCA results", {
  v <- exampleValues()
  isolate({FeatureTable(v) <- analyzeFT(FeatureTable(v), MSData = NULL,
                                        param = FTAnalysisParam(analyze = c("PCA features", "PCA samples"),
                                                                normalize = TRUE, useNormalized = TRUE,
                                                                replaceNAs = 0, zeroReplacement = 1,
                                                                workers = 1))})
  testModule(PcaViewModule, values = v, {
    expectOutputs("pcaviewfeatures-Plot1-fplot", "pcaviewsamples-Plot1-fplot")
    expect_match(outputHTML(out("pcaviewfeatures-xSelect")), "PCA__")
  })
})

test_that("QuickPlotsModule plots intensities", {
  testModule(QuickPlotsModule, values = exampleValues(),
             .inputs = list(usenorm = FALSE, multidata = FALSE, gtype = "by group", ptype = "barplot",
                            pdots = TRUE, mark = "none", errorbar = "none", rot = FALSE, log10 = FALSE), {
    expectOutputs("fplot-fplot", "info")
    single <- out("info")
    setInputs(multidata = TRUE, gtype = "by sample", ptype = "boxplot")
    expectOutputs("fplot-fplot", "info")
    expect_false(identical(single, out("info")))
  })
})

test_that("RatioPlotModule calculates intensity ratios", {
  v <- exampleValues()
  testModule(RatioPlotModule, values = v,
             .inputs = list(useNormalized = FALSE, preFilter = FALSE, autoUpdate = TRUE,
                            numeratorSelect = "Feature Table Selection",
                            denominatorSelect = "Feature Table Selection"), {
    # nothing happens until filters are defined
    expect_null(mod$plotdata)
    mod$Numerator$results <- TRUE
    setInputs(ratioButton = 1)
    expect_equal(mod$plotdata$Ratio, rep(1, nrow(mod$plotdata)))
    expect_setequal(na.omit(mod$plotdata$Group), names(FeatureTable(v)$anagroupnames))
    expectOutputs("ratioplot-iplot")
    
    # updates with the selection
    before <- mod$plotdata$Numerator
    selectedRows(v) <- 1:2
    session$flushReact()
    expect_true(all(mod$plotdata$Numerator > before))
  })
})

test_that("VennDiagramModule compares filtered groups", {
  v <- exampleValues()
  testModule(VennDiagramModule, values = v,
             .inputs = list(preFilter = FALSE, scaleVenn = TRUE, eulerCheck = TRUE), {
    mod$Venn1$results <- c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
    mod$Venn2$results <- c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE)
    mod$Venn1$active <- TRUE
    mod$Venn2$active <- TRUE
    mod$Venn3$active <- FALSE
    session$flushReact()
    expect_equal(mod$plotprops$x, list("Group A" = 1:3, "Group B" = 3:4))
    
    rowFilters(v) <- c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE)
    setInputs(preFilter = TRUE)
    expect_equal(mod$plotprops$x[["Group A"]], 2:3)
  })
})

test_that("VennWidgetModule draws a diagram", {
  withr::local_dir(testFolder()) # VennDiagram writes log files
  testModule(VennWidgetModule, reactives = reactive(list(x = list(A = 1:5, B = 3:8), filename = NULL)), {
    expectOutputs("vennout")
    expect_gt(file.size(out("pdfButton")), 1000)
  })
})

test_that("densplotWidget plots a distribution", {
  testModule(densplotWidget, reactives = reactive(list(densin = c(10, 100, 1000))), .inputs = list(log = FALSE), {
    expectOutputs("dplot")
    expect_match(out("info"), "1000")
    setInputs(log = TRUE)
    expect_false(grepl("1000", out("info")))
  })
})
