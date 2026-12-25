context("Containers")

#input values with defaults in the UI that are needed by modules inside of the containers
plotBoxInputs <- function(prefix = ""){
  inputs <- list("quickplots-usenorm" = FALSE, "quickplots-multidata" = FALSE, "quickplots-gtype" = "by group",
                 "quickplots-ptype" = "barplot", "quickplots-pdots" = TRUE, "quickplots-mark" = "none",
                 "quickplots-errorbar" = "none", "quickplots-rot" = FALSE, "quickplots-log10" = FALSE,
                 "venndiagrams-preFilter" = FALSE, "venndiagrams-scaleVenn" = TRUE,
                 "venndiagrams-eulerCheck" = TRUE, "ratioplots-autoUpdate" = FALSE)
  names(inputs) <- paste0(prefix, names(inputs))
  return(inputs)
}

test_that("FeatureTableContainer registers the main table", {
  v <- exampleValues()
  testModule(FeatureTableContainer, values = v, {
    expectOutputs("maintable-maintable")
    expect_equal(MainTable(v)$order, 1:6)
  })
})

test_that("FilterContainer filters the feature table", {
  v <- exampleValues()
  testModule(FilterContainer, values = v, {
    expectOutputs("colselector-mainSelGroup", "rowselector-applyFilter", "tabanalysis-analysisSelect",
                  "tabgrouping-groupingTable-maintable")
    setInputs(`rowselector-filter1-colsel` = "rt", `rowselector-filter1-activecheck` = TRUE,
              `rowselector-filter1-nacheck` = TRUE)
    setInputs(`rowselector-filter1-minsel` = 300, `rowselector-filter1-maxsel` = 350)
    setInputs(`rowselector-applyfilter` = 1)
    rts <- FeatureTable(v)$df$rt
    expect_equal(rowFilters(v), rts >= 300 & rts <= 350)
  })
})

test_that("OptionsContainer connects options and molecular formula prediction", {
  localMseekOptions(testMode = TRUE)
  protectConfig("MassShifts.csv")
  v <- exampleValues()
  testModule(OptionsContainer, values = v, {
    expectOutputs("eicopts-PPMwindow", "siriusopts-controlSirius", "massshifts-massShiftTab")
    expect_match(outputHTML(out("mzquery-mzUI")), "feature table")
    
    # m/z that was selected in a spectrum
    GlobalOpts(v)$mzquery.SpectrumMz <- 123.4567
    session$flushReact()
    expect_match(outputHTML(out("mzquery-mzUI")), "spectrum")
    setInputs(`mzquery-source` = "spectrum")
    expect_match(outputHTML(out("mzquery-mzInfo")), "123.4567")
    
    setInputs(`eicopts-PPMwindow` = 9)
    expect_equal(GlobalOpts(v)$PPMwindow, 9)
  })
})

test_that("MainPlotContainer connects EICs with the spectrum viewer", {
  withr::local_dir(testFolder())
  v <- exampleValues()
  testModule(MainPlotContainer, values = v, .inputs = plotBoxInputs(), {
    expect_true(all(c("GroupedEICs", "MS2Browser") %in% names(mod)))
    expectOutputs("MultiE-adder", "quickplots-fplot-fplot", "regroupms-selectLayout-activeTable")
  })
})

test_that("MainPageContainer runs all page elements with the same values", {
  localMseekOptions(testMode = TRUE)
  protectConfig("MassShifts.csv")
  withr::local_dir(testFolder())
  v <- exampleValues()
  testModule(MainPageContainer, values = v, .inputs = plotBoxInputs("mainplotbox-"), {
    expectOutputs("maintabbox-maintable-maintable", "filtersort-colselector-mainSelGroup",
                  "optionsbox-eicopts-PPMwindow", "mainplotbox-MultiE-adder")
    setInputs(`optionsbox-eicopts-PPMwindow` = 11)
    expect_equal(GlobalOpts(v)$PPMwindow, 11)
    setInputs(`maintabbox-maintable-maintable_select` = list(select = list(r = 2, r2 = 2, c = 1, c2 = 1)))
    expect_equal(selectedRows(v), 2)
  })
})

test_that("MseekContainer starts the entire app", {
  localMseekOptions(testMode = TRUE, loadExampleData = FALSE, loadExampleTable = FALSE, develMode = FALSE)
  protectConfig("MassShifts.csv")
  withr::local_dir(testFolder())
  testModule(MseekContainer, .inputs = plotBoxInputs("mainpagecontent-mainplotbox-"), {
    expectOutputs("startpage-startdataload-showfolder", "mainpagecontent-optionsbox-eicopts-PPMwindow",
                  "saveSession-openModal-modButton", "xcmsMod-defaultSelector")
    setInputs(globaloptshead = 1, loadAll = 1)
    expectOutputs("globaloptshe-perPage")
  })
})

test_that("all modules, widgets and containers have a test", {
  ns <- asNamespace("Metaboseek")
  modules <- Filter(function(n){
    f <- get(n, envir = ns)
    is.function(f) && identical(names(formals(f))[1:3], c("input", "output", "session"))
  }, getNamespaceExports("Metaboseek"))
  
  #documentation only
  modules <- setdiff(modules, c("MseekModules", "MseekWidgets", "MseekContainers"))
  expect_gt(length(modules), 60)
  
  testfiles <- list.files(pattern = "^test_modules_.*\\.R$")
  skip_if(length(testfiles) == 0)
  code <- paste(unlist(lapply(testfiles, readLines)), collapse = "\n")
  tested <- vapply(modules, function(m){grepl(paste0("testModule\\(\\s*", m, "\\b"), code)}, logical(1))
  expect_equal(paste(sort(modules[!tested]), collapse = ", "), "")
})
