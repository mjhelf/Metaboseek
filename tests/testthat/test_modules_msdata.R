context("MS data and project modules")

examples <- system.file("extdata", "examples", package = "Metaboseek")

#project folder with paths to the installed example files
exampleProject <- function(folder){
  files <- list.files(file.path(examples, "ms1"), recursive = TRUE, full.names = TRUE)[1:2]
  write.csv(data.frame(File = files, Group = c("A", "B")), file.path(folder, "filegroups.csv"))
  file.copy(file.path(examples, "example_projectfolder", 
                      c("mini_example_features.csv", "RTcorr_data.Rds")), folder)
  return(files)
}

test_that("EICmodule makes EICs for the selected feature", {
  v <- exampleValues()
  isolate({GlobalOpts(v)$keyinput.keydown <- 16})
  testModule(EICmodule, values = v,
             .inputs = list(hotl = TRUE, EicTic = FALSE, interactiveRTcorr = FALSE), {
    expectOutputs("mzin", "tic", "rtcorr", "hotlink", "EICsel", "chrominfo")
    expect_equal(mod$controls$mz, FeatureTable(v)$df$mz[1])
    expect_equal(diff(mod$controls$xrange) * 60, 2 * GlobalOpts(v)$RTwindow, tolerance = 1e-6)
    
    setInputs(selMZ = mod$controls$mz, selEICs = c("AA03.mzXML", "AA10.mzXML"))
    expect_equal(nrow(mod$EICs[[1]]), 2)
    expect_setequal(basename(unique(mod$controls$nearpoints$file)), c("AA03.mzXML", "AA10.mzXML"))
    expectOutputs("plainplot")
    expect_gt(file.size(out("pdfButton")), 1000)
    
    # another feature is selected
    selectedRows(v) <- 2
    session$flushReact()
    expect_equal(mod$controls$mz, FeatureTable(v)$df$mz[2])
    
    # not linked to the Feature Table
    setInputs(hotl = FALSE)
    setInputs(selMZ = 200)
    expect_equal(mod$controls$mz, 200)
    
    setInputs(removeMe = 1)
    expect_false(mod$active)
  })
})

test_that("MultiEICmodule adds EIC views", {
  testModule(MultiEICmodule, values = exampleValues(), {
    expectOutputs("adder", "eicUIs")
    setInputs(addOne = 1)
    expect_equal(mod$numEICs, 2)
    expect_true(mod$EIC2$active)
    expect_match(outputHTML(out("eicUIs")), "mod-EIC2", fixed = TRUE)
    
    mod$EIC2$controls$marker <- list(file = "a", scan = 1)
    session$flushReact()
    expect_identical(mod$currentView, mod$EIC2)
  })
})

test_that("SelectMSGroupingModule changes the active layout", {
  v <- exampleValues()
  isolate({MSLayouts(v)[["Group2"]] <- MSLayouts(v)[["Group1"]]})
  
  testModule(SelectMSGroupingModule, values = v, {
    expect_match(outputHTML(out("activeTable")), "Group2")
    setInputs(activegrouping = "Group2")
    expect_equal(activeMSLayout(v), "Group2")
  })
  
  # only returns the selection
  testModule(SelectMSGroupingModule, values = v, static = list(editOnly = TRUE), {
    setInputs(activegrouping = "Group1")
    expect_equal(mod$active, "Group1")
    expect_equal(activeMSLayout(v), "Group2")
  })
  
  testModule(SelectMSGroupingModule, values = exampleValues(data = FALSE), {
    expect_match(outputHTML(out("activeTable")), "No MS data loaded")
  })
})

test_that("RegroupMSDataModule makes and updates grouping schemes", {
  v <- exampleValues()
  testModule(RegroupMSDataModule, values = v, {
    expectOutputs("selectLayout-activeTable", "saveGrouping-saveTableButton", "tableLoader-loadTableButton")
    setInputs(newgroupingname = "newscheme", modalNewGroup = 1)
    expect_true("newscheme" %in% names(MSLayouts(v)))
    expect_equal(unique(MSLayouts(v)$newscheme$rawgrouptable$Group), "G1")
    
    tab <- MSLayouts(v)$newscheme$rawgrouptable[, c("File", "Group", "Group2")]
    tab$Group[1:2] <- "changed"
    setInputs(`selectLayout-activegrouping` = "newscheme", `groupingTable-maintable` = hotInput(tab))
    setInputs(updateGroups = 1)
    expect_equal(activeMSLayout(v), "newscheme")
    expect_equal(unname(basename(MSLayout(v)$grouping$changed)), basename(tab$File[1:2]))
  })
})

test_that("MassShiftsModule sets mass shifts", {
  protectConfig("MassShifts.csv")
  v <- exampleValues()
  testModule(MassShiftsModule, values = v, {
    expectOutputs("massShiftTab")
    tab <- mod$df
    tab$use <- c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
    setInputs(massShiftTab = hotInput(tab), updateshifts = 1)
    expect_equal(MSData(v)$massShifts$shifts, tab$mz_shift[1:2])
    
    tab$use <- FALSE
    setInputs(massShiftTab = hotInput(tab), updateshifts = 2)
    expect_equal(MSData(v)$massShifts, list(labs = "", shifts = 0))
  })
})

test_that("RtCorrViewModule loads and plots RT correction data", {
  v <- exampleValues()
  rtfile <- file.path(examples, "example_projectfolder", "RTcorr_data.Rds")
  testModule(RtCorrViewModule, values = v, {
    setInputs(RtCorrLoad = list(datapath = rtfile, name = "RTcorr_data.Rds"))
    rtc <- MSData(v)$RTcorr
    expect_equal(rtc$rtdiff[[1]], rtc$noncorr[[1]] - rtc$corr[[1]])
    expectOutputs("rtcorr")
  })
})

test_that("SelectMS2Module finds MS2 scans", {
  v <- exampleValues()
  testModule(SelectMS2Module, values = v,
             .inputs = list(ppmSearch = 5, rtSearch = 15, rtcheck = TRUE), {
    expectOutputs("searchcontrol")
    setInputs(ppmSearch = 10)
    scans <- MSData(v)$MS2.selectTable
    expect_gt(nrow(scans), 0)
    expect_true(all(abs(scans$precursorMZ - FeatureTable(v)$df$mz[1]) < 0.01))
    expectOutputs("scantab-maintable")
    
    # table as sent back by the browser
    setInputs(`scantab-maintable` = hotInput(scans[, c("precursorMZ", "filename", "acquisitionNum")]))
    
    # all scans are merged by default, or only the selected scans
    expect_length(MSData(v)$MS2.selected$spectra, nrow(scans))
    expect_true(is.matrix(MSData(v)$MS2.selected$spectrum))
    setInputs(`scantab-maintable_select` = list(select = list(r = 1, r2 = 1, c = 1, c2 = 1)))
    expect_equal(nrow(MSData(v)$MS2.selected$specinfo), 1)
  })
})

test_that("FilePathModule returns selected files and folders", {
  roots <- reactive({c(examples = examples)})
  testModule(FilePathModule, filepaths = roots, displayFolder = TRUE, {
    expectOutputs("folderUI", "folderButton")
    expect_match(paste(out("msfoldertag"), collapse = ""), "No folder selected")
    setInputs(folder = folderInput("ms1"))
    expect_equal(basename(mod$dir), "ms1")
  })
  
  testModule(FilePathModule, filepaths = roots, selectFile = TRUE, displayFolder = TRUE, {
    expectOutputs("folderUI", "fileButton")
    setInputs(sfile = fileInputValue(c("ms1", "mut", "AA03.mzXML")))
    expect_true(file.exists(mod$files$datapath))
  })
})

test_that("LoadMSDataModule loads MS data files", {
  v <- exampleValues(data = FALSE)
  isolate({
    GlobalOpts(v)$filePaths <- c(examples = examples)
    GlobalOpts(v)$enabledCores <- 1
  })
  testModule(LoadMSDataModule, values = v, {
    setInputs(loadMSDButton = 1)
    setInputs(`loadfiles-sfile` = fileInputValue(c("ms1", "mut", "AA03.mzXML")))
    setInputs(modalConf = 1)
    expect_equal(basename(names(MSrawData(v))), "AA03.mzXML")
    expect_equal(activeMSLayout(v), "MS Files")
    expect_s4_class(MSData(v)$MSnExp, "OnDiskMSnExp")
    
    # add an entire folder
    setInputs(`loadfolder-folder` = folderInput("ms2"), modalConf = 2)
    expect_setequal(basename(names(MSrawData(v))), c("AA03.mzXML", "AA01.mzXML", "AA04.mzXML"))
    expect_equal(activeMSLayout(v), "MS Files 2")
  })
})

test_that("SelectProjectFolderModule loads a project folder", {
  localMseekOptions(recentProjects = .MseekOptions$recentProjects)
  folder <- testFolder()
  files <- exampleProject(folder)
  
  v <- exampleValues(data = FALSE, tables = FALSE)
  isolate({GlobalOpts(v)$enabledCores <- 1})
  
  testModule(SelectProjectFolderModule, values = v, {
    expectOutputs("selrecent")
    setInputs(selRecent = folder)
    setInputs(loadRecent = 1)
    expect_equal(projectFolder(v), folder)
    expect_false(is.null(MSData(v)$RTcorr$rtdiff))
    
    setInputs(checkModal = TRUE, modalSelect = file.path(folder, "mini_example_features.csv"))
    setInputs(projectLoadOk = 1)
    expect_equal(nrow(FeatureTable(v)$df), 6)
    expect_equal(basename(names(MSrawData(v))), basename(files))
    expect_equal(activeMSLayout(v), basename(folder))
    expect_equal(names(MSLayout(v)$grouping), c("A", "B"))
    expect_equal(GlobalOpts(v)$recentProjects[1], folder)
  })
})

test_that("LoadDataModule and WelcomePageModule show the loading options", {
  v <- exampleValues(data = FALSE, tables = FALSE)
  testModule(LoadDataModule, values = v, {
    expect_match(outputHTML(out("showfolder")), "No Project Folder currently selected")
    projectFolder(v) <- "some_folder"
    session$flushReact()
    expect_match(outputHTML(out("showfolder")), "some_folder")
    expectOutputs("table-loadTableButton", "projectfolder-selrecent", "loadsession-openModal-modButton")
  })
  
  v <- exampleValues(data = FALSE, tables = FALSE)
  testModule(WelcomePageModule, values = v, {
    expect_false(mod$explore)
    setInputs(xcms_link = 1)
    expect_equal(mod$xcms_link, 1)
    
    # data that is loaded with the nested module arrives in the same values
    FTlist(v)[["table1"]] <- exampleData()$tab1
    FTindex(v) <- updateFTIndex(FTlist(v))
    session$flushReact()
    expect_true(mod$explore)
  })
})

test_that("SaveSessionModule and LoadSessionModule restore a session", {
  folder <- testFolder()
  v <- exampleValues()
  isolate({
    projectFolder(v) <- folder
    GlobalOpts(v)$PPMwindow <- 17
  })
  
  testModule(SaveSessionModule, values = v, {
    expectOutputs("openModal-modButton")
    setInputs(tabname = "mysession", saveMSData = TRUE)
    setInputs(saveLocally = 1)
    expect_true(file.exists(file.path(folder, "savedSessions", "mysession.msks")))
    setInputs(tabname = "other")
    expect_false(grepl("already exists", outputHTML(out("fileWarning"))))
    setInputs(tabname = "mysession")
    expect_match(outputHTML(out("fileWarning")), "Filename already exists")
  })
  
  v2 <- exampleValues(data = FALSE, tables = FALSE)
  isolate({GlobalOpts(v2)$filePaths <- c(saved = folder)})
  testModule(LoadSessionModule, values = v2, {
    expectOutputs("openModal-modButton")
    setInputs(`selectFile-sfile` = fileInputValue(c("savedSessions", "mysession.msks"), root = "saved"))
    setInputs(loadsession = 1)
    expect_equal(GlobalOpts(v2)$PPMwindow, 17)
    expect_equal(activeFT(v2), "table1")
    expect_length(MSrawData(v2), 9)
  })
})
