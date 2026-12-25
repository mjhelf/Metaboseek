context("Feature Table modules")

test_that("SelectActiveTableModule switches tables and applies pending edits", {
  v <- exampleValues()
  testModule(SelectActiveTableModule, values = v, {
    expectOutputs("activeTable")
    
    # comment that has not been transferred to the Feature Table yet
    MainTable(v)$liveView$comments[1] <- "edited"
    MainTable(v)$hasUpdates <- TRUE
    MainTable(v)$updatedFrom <- "table1"
    
    setInputs(activeTable = "table2")
    expect_equal(activeFT(v), "table2")
    expect_true(rowFilters(v))
    expect_equal(FeatureTable(v, tableID = "table1")$df$comments[1], "edited")
  })
})

test_that("MainTableModule sorts, pages and tracks the selection", {
  v <- exampleValues()
  testModule(MainTableModule, values = v, {
    expectOutputs("maintable", "sortC", "decreasingC", "sortByC", "pageN", "tableInfo", "tabCtrls")
    
    # module registers itself in values
    expect_identical(MainTable(v), mod)
    expect_equal(mod$order, 1:6)
    
    setInputs(sortBy = "rt", sortCheck = TRUE, decreasingCheck = TRUE)
    expect_equal(mod$order, order(FeatureTable(v)$df$rt, decreasing = TRUE))
    
    rowFilters(v) <- c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
    session$flushReact()
    expect_setequal(mod$order, 1:2)
    
    setInputs(maintable_select = list(select = list(r = 2, r2 = 2, c = 1, c2 = 3)))
    expect_equal(selectedRows(v), 2)
  })
})

test_that("TableModule and TableModule2 show tables", {
  df <- data.frame(a = 1:30, b = 30:1)
  tablayout <- list(perpage = 10, height = 300, readOnly = TRUE, contextMenu = FALSE,
                    fixedColumnsLeft = 0, format = list(col = "a", format = "0.00"),
                    invertReadOnly = NULL)
  
  testModule(TableModule, tag = "mod", set = reactive(list(df = df, update = NULL, layout = tablayout)), {
    expectOutputs("maintable", "tabUI")
    setInputs(maintable_select = list(select = list(r = 3, r2 = 4, c = 1, c2 = 1)))
    expect_equal(mod()$props$selected_rows, 3:4)
  })
  
  testModule(TableModule2, reactives = reactive(list(df = df, update = NULL, layout = tablayout)),
             values = reactiveValues(fallbackDf = df), {
    expectOutputs("maintable", "tabUI")
    setInputs(maintable_select = list(select = list(r = 3, r2 = 4, c = 1, c2 = 1)))
    expect_equal(mod$selected_rows, 3:4)
  })
})

test_that("simpleTableModule shows a table and tracks the selection", {
  testModule(simpleTableModule, df = reactive(data.frame(a = 1:3)),
             static = list(readOnly = TRUE, contextMenu = FALSE, height = 200), {
    expectOutputs("maintable")
    setInputs(maintable_select = list(select = list(r = 1, r2 = 2, c = 1, c2 = 1)))
    expect_equal(mod$selected_rows, 1:2)
  })
})

test_that("RenameTableModule renames the active table", {
  v <- exampleValues()
  testModule(RenameTableModule, values = v, {
    expectOutputs("renamingbutton-modButton")
    setInputs(nameinput = "newname", abutton = 1)
    expect_equal(FeatureTable(v)$tablename, "newname")
    expect_true("newname" %in% names(FTindex(v)))
  })
})

test_that("ColumnSelModule defines the columns to display", {
  v <- exampleValues()
  testModule(ColumnSelModule, values = v, {
    expectOutputs("mainSelGroup", "mainSelgProps", "mainSelsProps", "mainSelIntensities", "mainSelOthers")
    setInputs(rtMin = FALSE, mainSelGroup = "mut", mainSelIntensities = "AA03.mzXML__XIC", mainSelOthers = "mzmin")
    expect_true(all(c("mz", "rt", "comments", "AA03.mzXML__XIC", "mzmin") %in% featureTables(v)$selectedCols))
    setInputs(rtMin = TRUE)
    expect_true("rt_minutes" %in% FeatureTable(v)$core)
  })
})

test_that("FilterModule tracks filter settings", {
  v <- exampleValues()
  multi <- reactiveValues(colnames = colnames(isolate(FeatureTable(v)$df)), outdated = FALSE)
  
  testModule(FilterModule, values = reactiveValues(featureTables = isolate(featureTables(v)), MultiFilter = multi), {
    setInputs(colsel = "rt", activecheck = TRUE)
    expect_true(mod$numeric)
    expect_true(mod$active)
    expect_lt(mod$minSelInit, min(FeatureTable(v)$df$rt))
    expect_true(multi$outdated)
    expectOutputs("colSel", "minSel", "maxSel")
    
    setInputs(colsel = "comments", modesel = "contains", txtsel = "a")
    expect_false(mod$numeric)
    expect_equal(mod$txtSel, "a")
  })
})

test_that("MultiFilterModule filters the active table", {
  v <- exampleValues()
  testModule(MultiFilterModule, values = v, {
    expectOutputs("applyFilter", "FilterUIs")
    setInputs(`filter1-colsel` = "rt", `filter1-activecheck` = TRUE, `filter1-nacheck` = TRUE)
    setInputs(`filter1-minsel` = 300, `filter1-maxsel` = 350)
    setInputs(applyfilter = 1)
    
    rts <- FeatureTable(v)$df$rt
    expect_equal(rowFilters(v), rts >= 300 & rts <= 350)
    expect_length(Metaboseek:::getFilters(v), 1)
    
    setInputs(addFilter = 1)
    expect_equal(mod$numFils, 2)
  })
})

test_that("ChangeFTGroupingModule changes groups", {
  v <- exampleValues()
  testModule(ChangeFTGroupingModule, values = v, {
    expectOutputs("groupingTable-maintable", "preview-maintable")
    expect_equal(mod$GroupingTable$df, FeatureTable(v)$anagrouptable)
    
    newgroups <- FeatureTable(v)$anagrouptable
    newgroups$Group <- rep(c("A", "B"), length.out = nrow(newgroups))
    mod$GroupingTable$liveView <- newgroups
    setInputs(updateGroups = 1)
    expect_setequal(names(FeatureTable(v)$anagroupnames), c("A", "B"))
  })
})

test_that("SaveTableModule exports in all formats", {
  v <- exampleValues()
  formats <- list("csv" = "csv", "mskFT" = "mskFT", "list" = "instrumentList", "MA" = "MetaboAnalyst")
  folder <- testFolder()
  isolate({projectFolder(v) <- folder})
  
  testModule(SaveTableModule, values = v,
             reactives = reactive(list(df = FeatureTable(v)$df, filename = "test.csv")),
             static = list(tooltip = "Save", label = "Save", format = "csv", allowformats = formats), {
    expectOutputs("saveTableButton")
    
    setInputs(tabname = "test.csv", selFormat = "csv")
    expect_equal(nrow(read.csv(out("modalDownload"))), 6)
    
    setInputs(selFormat = "mskFT")
    expect_s3_class(loadMseekFT(out("modalDownload")), "MseekFT")
    
    setInputs(selFormat = "MetaboAnalyst")
    expect_gt(file.size(out("modalDownload")), 100)
    
    setInputs(selFormat = "instrumentList", incRTw = 5, incPolarity = "Positive",
              incType = "inclusion", incUseRTw = TRUE)
    expect_gt(file.size(out("modalDownload")), 100)
    
    setInputs(selFormat = "csv", alwaysMskFT = TRUE, modalProjectFolder = 1)
    expect_true(all(c("test.csv", "test.mskFT") %in% list.files(folder)))
    
    setInputs(tabname = "copy", modalSaveInSession = 1)
    expect_length(FTlist(v), 4)
  })
})

test_that("UploadTableModule and LoadTableModule import tables", {
  tabfile <- system.file("extdata", "examples", "example_projectfolder", "mini_example_features.csv", package = "Metaboseek")
  csv <- list(header = TRUE, sep = ",", quote = "\"", stringsAsFactors = FALSE)
  
  v <- exampleValues()
  testModule(UploadTableModule, values = v, static = list(title = NULL, filetypes = NULL, format = csv), {
    expectOutputs("tableLoad")
    setInputs(file1 = list(datapath = tabfile, name = "uploaded.csv"))
    expect_equal(activeFT(v), "table3")
    expect_equal(nrow(FeatureTable(v)$df), 6)
    expect_equal(FeatureTable(v)$tablename, "uploaded.csv")
  })
  
  # without Feature Tables in values, table is returned
  testModule(UploadTableModule, values = reactiveValues(featureTables = NULL),
             static = list(title = NULL, filetypes = NULL, format = csv), {
    setInputs(file1 = list(datapath = tabfile, name = "uploaded.csv"))
    expect_equal(nrow(mod$df), 6)
  })
  
  v <- exampleValues()
  folder <- testFolder()
  file.copy(tabfile, folder)
  isolate({projectFolder(v) <- folder})
  testModule(LoadTableModule, values = v,
             static = list(tooltip = "Load", label = "Load", format = csv, pattern = "\\.csv$"), {
    expectOutputs("loadTableButton")
    setInputs(loadtable = 1)
    expect_match(unlist(mod$fileSelection), "mini_example_features.csv")
    setInputs(modalSelect = file.path(folder, "mini_example_features.csv"), modalProjectFolder = 1)
    expect_equal(activeFT(v), "table3")
    expect_equal(nrow(FeatureTable(v)$df), 6)
  })
})

test_that("TableAnalysisModule runs an analysis", {
  v <- exampleValues()
  isolate({GlobalOpts(v)$enabledCores <- 1})
  testModule(TableAnalysisModule, values = v, {
    expectOutputs("normDataCheck", "ctrlSelect", "analysisSelect", "analysisSelect2", "normMethod", "normSource")
    setInputs(makenormdata = TRUE, usenormdata = TRUE, selAna = "Basic analysis", replaceNAs = TRUE)
    setInputs(analyzeButton = 1)
    expect_true(any(grepl("__norm$", colnames(FeatureTable(v)$df))))
    expect_true("maxfold" %in% colnames(FeatureTable(v)$df))
    
    setInputs(selctrl = "wt")
    expect_equal(FeatureTable(v)$ctrlGroups, "wt")
  })
})

test_that("GetIntensitiesModule adds intensity columns", {
  v <- exampleValues()
  testModule(GetIntensitiesModule, values = v, {
    expectOutputs("getintbutton-modButton")
    setInputs(intensRangeCheck = TRUE, areaCheck = FALSE, baselineCheck = TRUE,
              intensRTsec = 5, intensppm = 5, intensSuffix = "manual")
    setInputs(getIntensities = 1)
    expect_equal(sum(grepl("__manual$", colnames(FeatureTable(v)$df))), length(MSLayout(v)$filelist))
  })
})

test_that("FindMS2ScansModule adds MS2 scans", {
  v <- exampleValues()
  testModule(FindMS2ScansModule, values = v, static = list(tooltip = "find", label = "find"), {
    expectOutputs("findMS2button")
    setInputs(findMS2 = 1)
    setInputs(MS2ppm = 5, MS2rtw = 60, rtMatch = FALSE, startMS2search = 1)
    expect_true("MS2scans" %in% colnames(FeatureTable(v)$df))
    expect_true(any(grepl("AA01.mzXML", FeatureTable(v)$df$MS2scans)))
  })
})

test_that("FindPatternsModule finds patterns", {
  v <- exampleValues()
  isolate({
    FeatureTable(v) <- FTMS2scans(FeatureTable(v), MSrawData(v), ppm = 5, rtw = 60, uniqueMatch = FALSE)
  })
  testModule(FindPatternsModule, values = v, {
    expectOutputs("patterntab-maintable", "openModal-modButton")
    expect_true(is.data.frame(isolate(GlobalOpts(v)$patternTable)) || is.null(isolate(GlobalOpts(v)$patternTable)))
  })
})

test_that("MZcalcModule calculates m/z values", {
  v <- exampleValues()
  isolate({FTlist(v)[["table1"]]$df$mf <- "C6H12O6"})
  testModule(MZcalcModule, values = v, {
    expectOutputs("formulaColumn", "mzcalcbutton-modButton")
    setInputs(formulacolumn = "mf", chargesel = "1", abutton = 1)
    expect_equal(activeFT(v), "table3")
    expect_equal(FeatureTable(v)$df$mz[1], 181.0707, tolerance = 1e-5)
  })
})

test_that("PeakPickModule finds peaks", {
  v <- exampleValues()
  testModule(PeakPickModule, values = v, {
    expectOutputs("keepColumns", "peakpickbutton-modButton")
    setInputs(keepcolumns = "comments", getintensities = FALSE, noisewindow = 20, rttol = 3,
              intensppm = 5, minscan = 2, abutton = 1)
    expect_equal(activeFT(v), "table3")
    expect_gt(nrow(FeatureTable(v)$df), 0)
  })
})

test_that("LabelFinderModule creates a new table", {
  v <- exampleValues()
  testModule(LabelFinderModule, values = v, {
    expectOutputs("unlabSamples", "labSamples", "labelfindbutton-modButton")
    setInputs(tabid = "labels", labtable = "table1", ref_intensityCols = "AA03.mzXML",
              comp_intensityCols = "AA10.mzXML", labelmz = 0, pktolerance = 10, rtdiff = 3,
              ppm_compare = 5, ifoldS1 = 0, ifoldS2 = 1000, ppm_extract = 5, rtw_extract = 5)
    setInputs(abutton = 1)
    expect_equal(activeFT(v), "table3")
    expect_true("labels" %in% names(FTindex(v)))
  })
})

test_that("MseekHistoryWidget prints and saves the process history", {
  ft <- isolate(FeatureTable(exampleValues()))
  testModule(MseekHistoryWidget, FT = reactive(ft), .inputs = list(shortPrint = TRUE), {
    expect_match(out("historyPrint"), "[[1]]", fixed = TRUE)
    setInputs(selectOutput = "No errors", shortPrint = FALSE)
    expectOutputs("historyPrint", "getbutton-modButton")
    expect_gt(file.size(out("downloadHistory")), 0)
  })
})
