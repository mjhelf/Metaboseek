context("Accessors")

test_that("getters return the same data as direct access", {
  v <- exampleValues()
  isolate({
    expect_identical(MSData(v), v$MSData)
    expect_identical(GlobalOpts(v), v$GlobalOpts)
    expect_identical(projectData(v), v$projectData)
    expect_identical(featureTables(v), v$featureTables)
    expect_identical(FTlist(v), v$featureTables$tables)
    expect_identical(FTindex(v), v$featureTables$index)
    expect_identical(rowFilters(v), v$featureTables$row_filters)
    expect_identical(MainTable(v), v$featureTables$Maintable)
    expect_identical(selectedRows(v), 1)
    expect_identical(names(MSrawData(v)), names(v$MSData$data))
    expect_identical(MSLayouts(v), v$MSData$layouts)
    expect_identical(activeMSLayout(v), "Group1")
    expect_identical(MSLayout(v), v$MSData$layouts$Group1)
    expect_null(projectFolder(v))
  })
})

test_that("getters return NULL if there is no data", {
  v <- reactiveValues()
  isolate({
    for(f in list(MSData, GlobalOpts, projectData, featureTables, FTlist, FTindex, rowFilters,
                  MainTable, selectedRows, MSrawData, MSLayouts, activeMSLayout,
                  projectFolder, Networks, SiriusResults, MultiFilter)){
      expect_null(f(v))
    }
  })
})

test_that("setters modify values by reference, including nested elements", {
  v <- exampleValues()
  isolate({
    # modify a copy of the variable, as it happens inside of observers
    local({
      GlobalOpts(v)$PPMwindow <- 12
      projectFolder(v) <- "folder"
      selectedRows(v) <- 3
      rowFilters(v) <- c(TRUE, FALSE)
      FTindex(v)["new"] <- "table3"
      FTlist(v)[["table3"]] <- FTlist(v)[["table2"]]
      MainTable(v)$sortBy <- "rt"
      MSLayouts(v)[["Group2"]] <- MSLayouts(v)[["Group1"]]
      activeMSLayout(v) <- "Group2"
      MSLayout(v)$tag <- "x"
      MSrawData(v) <- MSrawData(v)[1:2]
      MSData(v)$RTcorr <- "corr"
      projectData(v)$projectName <- "name"
      featureTables(v)$selectedCols <- "mz"
      Networks(v) <- reactiveValues(numNetworks = 0)
      Networks(v)$numNetworks <- 1
      SiriusResults(v) <- list(a = 1)
      MultiFilter(v) <- list(b = 1)
      FeatureTable(v)$tablename <- "renamed"
    })
    expect_equal(v$GlobalOpts$PPMwindow, 12)
    expect_equal(v$projectData$projectFolder, "folder")
    expect_equal(v$featureTables$Maintable$selected_rows, 3)
    expect_equal(v$featureTables$row_filters, c(TRUE, FALSE))
    expect_true("table3" %in% names(v$featureTables$tables))
    expect_equal(v$featureTables$Maintable$sortBy, "rt")
    expect_equal(v$MSData$active, "Group2")
    expect_equal(v$MSData$layouts$Group2$tag, "x")
    expect_null(v$MSData$layouts$Group1$tag)
    expect_length(v$MSData$data, 2)
    expect_equal(v$MSData$RTcorr, "corr")
    expect_equal(v$projectData$projectName, "name")
    expect_equal(v$featureTables$selectedCols, "mz")
    expect_equal(v$Networks$numNetworks, 1)
    expect_equal(v$SiriusModule$a, 1)
    expect_equal(v$MultiFilter$b, 1)
    expect_equal(v$featureTables$tables$table1$tablename, "renamed")
  })
})

test_that("getters are reactive, and only for the requested element", {
  v <- exampleValues()
  runs <- 0
  testServer(function(input, output, session){
    observe({
      GlobalOpts(v)$PPMwindow
      runs <<- runs + 1
    })
  }, {
    session$flushReact()
    expect_equal(runs, 1)
    GlobalOpts(v)$PPMwindow <- 77
    session$flushReact()
    expect_equal(runs, 2)
    GlobalOpts(v)$plotCx <- 77
    session$flushReact()
    expect_equal(runs, 2)
  })
})

test_that("modules do not access values directly", {
  ns <- asNamespace("Metaboseek")
  accessorNames <- c("FeatureTable.reactivevalues", "updateFT", "FTselection.reactivevalues")

  direct <- Filter(function(n){
    f <- get(n, envir = ns)
    if(!is.function(f) || n %in% accessorNames){return(FALSE)}
    code <- deparse(body(f))
    any(grepl("(^|[^[:alnum:]._$])values\\$(MSData|GlobalOpts|featureTables|projectData|Networks|SiriusModule|MultiFilter)", code))
  }, ls(ns, all.names = TRUE))

  expect_equal(direct, character(0))
})
