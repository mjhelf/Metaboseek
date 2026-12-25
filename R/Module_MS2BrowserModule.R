#' MS2BrowserModule
#' 
#' Module for browsing and comparing MS2 data
#' 
#' @inherit MseekModules
#' @param keys \code{reactive({})} that reports the current key press
#' 
#' @describeIn MS2BrowserModule Server logic
#' 
#' @export 
MS2BrowserModule <- function(input,output, session, 
                             values,
                             keys = reactive({"NO"})){
  
  ns <- NS(session$ns(NULL))

  ###TODO This module needs to be rearranged, submodules to bundle most of sirius and network functionality
  
  
  ###core functionality
  selectScan <- callModule(TableModule,'scantab', tag = ns('scantab'), set = reactive({list(df =  internalValues$spectab,
                                                                                            update = NULL,
                                                                                            layout = list(
                                                                                                perpage = NULL,
                                                                                                height = 350,
                                                                                                readOnly = T,
                                                                                                contextMenu = F,
                                                                                                fixedColumnsLeft = 0,
                                                                                                format = list(col = c("parentMz"),
                                                                                                              format = "0.00000"),
                                                                                                invertReadOnly = NULL
                                                                                            ))})
  )
  observeEvent(c(input$ppmSearch,input$rtSearch,selectedRows(values)),{ 
      if(length(selectedRows(values)) > 0 ){
          internalValues$spectab <- Parentsearch(MSrawData(values),
                                                 mz = MainTable(values)$liveView[selectedRows(values)[1],"mz"],
                                                 rt = MainTable(values)$liveView[selectedRows(values)[1],"rt"],
                                                 ppm = input$ppmSearch,
                                                 rtw = input$rtSearch)
          
      }
  }, ignoreInit = T)
  
  output$searchcontrol <- renderUI({
    fluidRow(
      column(3,
             div(title = "m/z tolerance for MS2 scan search (ppm)",
                 numericInput(ns('ppmSearch'), "ppm", value = 5))),
      column(3,
             div(title = "RT tolerance for MS2 scan search (seconds)",
                 
                 numericInput(ns('rtSearch'), "seconds", value = 60))
      ),
      column(3,
             ShowSiriusModuleUI(ns("showSirius"))
      ),
      column(3,
             GetSiriusWidgetUI(ns("getSirius"))
      )
    )
  })
  
  ###currently selected scans in the format required for SpecModule2, 
  ###to be used multiple times, for SIRIUS as well as plotting
  specEngine <- reactive({
      
      spectab <- internalValues$spectab
      
      if(is.null(spectab$file)){return(NULL)}
      
      sel <- selectScan()$props$selected_rows
      
      if(length(sel) == 0){
          #use all scans if none are selected
          markermz <- mean(spectab$parentMz)
      }else{
          spectab <- spectab[sel,]
          markermz <- spectab$parentMz[1]
      }
      
      if(nrow(spectab) == 0){return(NULL)}
      
      list(scantable = data.frame(file = as.character(spectab$file),
                                  scan = spectab$scan,
                                  rt = spectab$rt,
                                  stringsAsFactors = F),
           type = "ms2",
           markermz = markermz,
           k = 20,
           labels = siriusLabels(Sirius$activeMF[["trees_json"]]))
  })
  
  iSpec2 <- callModule(MultiSpecmodule,"Spec2",
                       values = reactiveValues(MSData = MSData(values),
                                               GlobalOpts = GlobalOpts(values)),
                       reactives = specEngine,
                       static = list(title = "MS2 spectra")
  )
  
  
  SpecView1 <- callModule(SpecModule2, "specview1",
                          reactives = specEngine,
                          values = values)
  
  
  
  FReport <- callModule(FeatureReportModule, "freport",values = reactiveValues(MSData = MSData(values),
                                                                               featureTables = featureTables(values),
                                                                               GlobalOpts = GlobalOpts(values)),
                        MS2feed = specEngine,
                        tree = reactive({if(length(Sirius$activeMF)>0){Sirius$activeMF[["trees_dot"]]}else{NULL}}),
                        fragments = reactive({if(length(Sirius$activeMF)>0){Sirius$activeMF[["trees_json"]]}else{NULL}}))
  
  
  ####NETWORK RELATED
  Networks <- callModule(LoadNetworkModule, "loadnetworks", values = reactiveValues(featureTables = featureTables(values),
                                                                                    MSData = MSData(values),
                                                                                    projectData = projectData(values)),
                         reactives = reactive({list(active = NetMod$active)}),
                         layoutFunction = reactive({GlobalOpts(values)$graph.layouts.selected}))
  
  NetMod <- callModule(NetworkModule, "shownetworks", values = reactiveValues(Networks = Networks,
                                                                              featureTables = featureTables(values),
                                                                              MSData = MSData(values),
                                                                              GlobalOpts = GlobalOpts(values)),
                       reactives = reactive({list(active = T)}),
                       static = list(noSelection = T),
                       keys = reactive({keys()}))
  
  
  SimplifyMod <- callModule(SimplifyNetworkModule, 'simplify', values = reactiveValues(Networks = Networks,
                                                                                       GlobalOpts = GlobalOpts(values)),
                            reactives = reactive({list(activeNetwork = NetMod$active)}))
  
  
  SaveNetworks <- callModule(SaveNetworkModule, "savenetworks",
                             reactives = reactive({list(graphname = NetMod$active,
                                                        filename = paste0("networks/",NetMod$active,".graphml"))}),
                             values = reactiveValues(Networks = Networks),
                             static = list(tooltip = "Save Network as a graphml file",
                                           label = "Save Network",
                                           format = c("graphml"))
  )
  
  output$pdfButton <- downloadHandler(filename= function(){
      
      return(paste0(NetMod$active,".pdf"))}, 
      content = function(file){
          
          pdf(file,
              14,14
          )
          
          if(!is.null(NetMod$recordedPlot)){
              replayPlot(NetMod$recordedPlot)
          }
          
          dev.off()
          
      },
      contentType = "application/pdf")
  
  
  output$network <- renderUI({
      tagList(
          box(width = 12, status= "primary",
              fluidPage(
                  fluidRow(
                      column(4,
                             LoadNetworkModuleUI(ns('loadnetworks'))),
                      column(5,
                             fluidRow(
                                 htmlOutput(ns("selectNetwork"))
                             )
                      ),
                      column(2,
                             fluidRow(
                                 SimplifyNetworkModuleUI(ns("simplify"))                   )
                      ),
                      column(1,
                             if(!is.null(NetMod$recordedPlot)){
                                 div(title = "Save current Network view as pdf",
                                     downloadButton(ns('pdfButton'), ""))
                                 
                             }else{p()}
                      )
                  ),
                  fluidRow(
                      NetworkModuleUI(ns('shownetworks')))
              )
          )
      )
  })
  
  
  
  
  output$selectNetwork <- renderUI({
      if(length(names(Networks)[names(Networks) != "numNetworks"]) >0 ){
          selectizeInput(ns('activeNetwork'), 'Active Network', 
                         selected = NetMod$active, 
                         choices = names(Networks)[names(Networks) != "numNetworks"],
                         multiple = FALSE)
      }
  })
  
  observeEvent(input$activeNetwork,{
      
      NetMod$active <- input$activeNetwork
      
  })
  
  observeEvent(NetMod$marker$vertex,{ 
      if(!is.null(NetMod$marker$vertex) & !is.null(MSrawData(values))){
          internalValues$spectab <- makeScanlist2(vertex_attr(NetMod$activelayout$graph,"MS2scans", NetMod$marker$vertex), MSData = MSrawData(values))[[1]]  
      }
  })
  
  #control highlights in network here
  observeEvent(selectedRows(values),{
      tryCatch({
          if(!is.null(NetMod$hoverActive) 
             && NetMod$hoverActive 
             && !is.null(selectedRows(values))
             && !is.null(NetMod$activelayout$graph)){
              
              if(!is.null(FeatureTable(values)$df$fixed__id)){
                  
                  
                  if(is.numeric(vertex_attr(NetMod$activelayout$graph,"fixed__id"))){
                      sel <- which(vertex_attr(NetMod$activelayout$graph,"fixed__id") == FeatureTable(values)$df[row.names(MainTable(values)$liveView[selectedRows(values)[1],]), "fixed__id"])
                      
                  }else{
                      
                      # note: \\b looks for word boundaries which can be whitespace or beginning/end of strings. Useful!
                      
                      sel <- grep(paste0("\\b",FeatureTable(values)$df[row.names(MainTable(values)$liveView[selectedRows(values)[1],]), "fixed__id"],"\\b"), vertex_attr(NetMod$activelayout$graph,"fixed__id"))
                      
                  }
                  
                  
              }else{
                  
                  vmzs <- vertex_attr(NetMod$activelayout$graph,"mz")
                  vrts <- vertex_attr(NetMod$activelayout$graph,"rt")
                  
                  
                  sel <- which(vmzs <= MainTable(values)$liveView[selectedRows(values)[1],"mz"]+1e-6*MainTable(values)$liveView[selectedRows(values)[1],"mz"]*GlobalOpts(values)$PPMwindow
                               & vmzs >= MainTable(values)$liveView[selectedRows(values)[1],"mz"]-1e-6*MainTable(values)$liveView[selectedRows(values)[1],"mz"]*GlobalOpts(values)$PPMwindow
                               & vrts <= MainTable(values)$liveView[selectedRows(values)[1],"rt"] + GlobalOpts(values)$RTwindow
                               & vrts >= MainTable(values)$liveView[selectedRows(values)[1],"rt"]- GlobalOpts(values)$RTwindow                                 )
                  
                  #  print("selected by mz+rt")
                  
              }
              
              NetMod$highlights <- sel
              
              
          }
      },
      error = function(e){print(e)})
      
  })
  
######SIRIUS RELATED
    
  Sirius <- callModule(SiriusModule,"sirius",
                       values = reactiveValues(
                         GlobalOpts = GlobalOpts(values)))
  
  splashsource <- reactive({
    res <- list()
    if(!is.null(internalValues$spectab)){
      if(length(selectScan()$props$selected_rows) == 0 && !is.null(internalValues$spectab$file)){
        #print(internalValues$spectab)
        res$stab <- internalValues$spectab
        
      }else{
        res$stab <- internalValues$spectab[selectScan()$props$selected_rows,]
      }
      
      res$AllSpecLists <- lapply(list(res$stab), getAllScans, MSrawData(values), removeNoise = 0)
      
      names(res$AllSpecLists[[1]]) <- paste0("collision",
                                        getScanInfo(basename(res$stab$file),
                                                    res$stab$scan,
                                                    data = MSData(values)$MSnExp,
                                                    type = "ms2")$collisionEnergy)
      
     # MergedSpecs <- lapply(AllSpecLists, quickMergeMS, ppm = 0, mzdiff = 0.005, removeNoise = 0)
      
      res$splashtag <- digest(res$AllSpecLists[[1]], algo = "xxhash64")
      
      #print(paste("spechash:",res$splashtag))
      #res$splashtag <- sapply(res$MergedSpecs, getSplash)
      
    }
    else{
      res$splashtag <- NULL
    }
    return(res)
  })
  
  
  observeEvent(specEngine(),{
      #get ONE corresponding MS1 scan 
      
      ms1targets <- if(!is.null(specEngine()) && !is.null(MSrawData(values))){
          closestMS1scans(specEngine()$scantable, MSrawData(values))
      }else{NULL}
      
      if(GlobalOpts(values)$SiriusUseMS1 && !is.null(ms1targets) && nrow(ms1targets) > 0){
          
          internalValues$ms1 <- getScan(MSrawData(values)[[which(basename(names(MSrawData(values))) == ms1targets$file[1])[1]]],
                         ms1targets$scan[1],
                         mzrange = range(c(mean(splashsource()$stab$parentMz)-3,mean(splashsource()$stab$parentMz)+7)))
          
          internalValues$ms1splash <- digest(internalValues$ms1,algo = "xxhash64")
          
      }else{
          internalValues$ms1splash <- ""
          internalValues$ms1 <- NULL
          
      }
      
      }, ignoreNULL = FALSE)
  
  
  callModule(GetSiriusWidget, "getSirius",
             reactives = reactive({
               
               
               
               
               if(!is.null(splashsource()$stab) 
                  && !is.null(GlobalOpts(values)$siriusFolder)){
                 
                 list(                       sirpath = list.files(GlobalOpts(values)$siriusFolder,
                                                                  pattern = if(Sys.info()['sysname'] == "Windows"){
                                                                    "^sirius\\.exe"}else{"^sirius$"},
                                                                  full.names = T,
                                                                  recursive = T)[1],
                                             ms2 = splashsource()$AllSpecLists,
                                             ms1 = list(internalValues$ms1),
                                             parentmz = mean(splashsource()$stab$parentMz),
                                             outfolder = file.path(GlobalOpts(values)$siriusFolder,"Metaboseek"),
                                             ion = GlobalOpts(values)$SiriusSelIon,
                                             comments = "",
                                             rt = mean(splashsource()$stab$rt),
                                             charge= if(length(grep("-$",GlobalOpts(values)$SiriusSelIon))){-1}else{1},
                                             fingerid = GlobalOpts(values)$SiriusCheckFinger,
                                             scanindices = saveScanlist(splashsource()$stab),
                                             moreOpts = " ",
                                             config = list(IsotopeSettings.filter = TRUE,
                                                           FormulaSearchDB = GlobalOpts(values)$SiriusDBselected,
                                                           Timeout.secondsPerTree = 0, 
                                                           FormulaSettings.enforced = GlobalOpts(values)$SiriusElements, 
                                                           Timeout.secondsPerInstance = 0, 
                                                           AdductSettings.detectable = if(length(grep("-$",GlobalOpts(values)$SiriusSelIon))){"[[M-H]-,[M+Cl]-,[M+Br]-,[M-H2O-H]-]"}else{"[[M+K]+,[M+H3N+H]+,[M+Na]+,[M-H4O2+H]+,[M-H2O+H]+,[M+H]+]"} , 
                                                           UseHeuristic.mzToUseHeuristicOnly = 650, 
                                                           AlgorithmProfile = GlobalOpts(values)$SiriusSelInstrument, #qtof 
                                                           IsotopeMs2Settings = "IGNORE", 
                                                           MS2MassDeviation.allowedMassDeviation = '5.0ppm', 
                                                           NumberOfCandidatesPerIon = 10, 
                                                           UseHeuristic.mzToUseHeuristic = 300, 
                                                           FormulaSettings.detectable = ",", 
                                                           NumberOfCandidates = 20, 
                                                           StructureSearchDB = GlobalOpts(values)$SiriusDBselected,
                                                           AdductSettings.fallback = if(length(grep("-$",GlobalOpts(values)$SiriusSelIon))){ "[[M-H]-,[M+Cl]-,[M+Br]-]"}else{"[[M+K]+,[M+Na]+,[M+H]+]"}, 
                                                           RecomputeResults = TRUE),
                                             force = T)

                 
                 # list(#outfolder =  file.path(GlobalOpts(values)$siriusFolder,"Metaboseek"),
                 #      # ms2 = splashsource()$AllSpecLists,
                 #      # ms1 = list(internalValues$ms1),
                 #      #instrument = GlobalOpts(values)$SiriusSelInstrument,
                 #      #parentmz = mean(splashsource()$stab$parentMz),
                 #      # rt = mean(splashsource()$stab$rt),
                 #      # comments = "",
                 #      # ion = GlobalOpts(values)$SiriusSelIon,
                 #      charge= if(length(grep("-$",GlobalOpts(values)$SiriusSelIon))){-1}else{1},
                 #      fingerid = GlobalOpts(values)$SiriusCheckFinger,
                 #      scanindices = saveScanlist(splashsource()$stab),
                 #      
                 #      # sirpath = list.files(GlobalOpts(values)$siriusFolder,
                 #      #                      pattern = if(Sys.info()['sysname'] == "Windows"){
                 #      #                        "^sirius\\.exe"}else{"^sirius$"},
                 #      #                      full.names = T,
                 #      #                      recursive = T)[1],
                 #      
                 #      moreOpts = paste0("-c 50 ",
                 #                        if(!is.null(GlobalOpts(values)$SiriusCheckFinger) 
                 #                            && GlobalOpts(values)$SiriusCheckFinger){paste0("--fingerid-db ", GlobalOpts(values)$SiriusDBselected," -e ")}else{"-e "},
                 #                        GlobalOpts(values)$SiriusElements))
               }else{
                 
                 NULL
               }
               
             }))
  
  callModule(ShowSiriusModule, "showSirius",
             values = reactiveValues(SiriusModule = Sirius,
                                     GlobalOpts = GlobalOpts(values)),
             reactives = reactive({
               list(splash = splashsource()$splashtag,
                    ms1splash = internalValues$ms1splash,
                    mz = mean(splashsource()$stab$parentMz))
               
             })
  )
  
  

 ####TODO: remove return and simplify internalValues
  internalValues <- reactiveValues(iSpec2 = iSpec2,
                                   selectScan = selectScan,
                                   NetMod = NetMod,
                                   Networks = Networks,
                                   spectab = NULL,
                                   SimplifyMod = SimplifyMod)
  
  return(internalValues)
  
}

#' @describeIn MS2BrowserModule UI elements
#' @export 
MS2BrowserModuleUI <-  function(id){
  ns <- NS(id)
  fluidPage(
    fluidRow(
      tabBox(title = "MS2 Browser",
             id = ns("MS2Tabs"), width = 12, side = "left", selected = "Feature Report",
             # tabsetPanel(id = ns("MS2Tabs"),
             tabPanel("_"),
             tabPanel("Feature Report",
                      fluidPage(
                        fluidRow(
                          FeatureReportModuleUI(ns("freport")) 
                        ))
             ),
             tabPanel("Compare MS2",
                      fluidPage(
                        fluidRow(
                          column(7,
                                 htmlOutput(ns("network"))),
                          column(5,
                                 box(width = 12, status= "primary",
                                     MultiSpecmoduleUI(ns('Spec2'))))
                        )
                        
                        
                        )
             )
             
      )),
   
    fluidRow(
        SiriusModuleUI(ns("sirius"))
    ),
    
    fluidRow(
      box(width = 12, status= "primary",
          
          fluidPage(
            
            
            fluidRow(
              column(6,
                htmlOutput(ns("searchcontrol")),
              TableModuleUI(ns('scantab'))),
              column(6,
                     SpecModule2UI(ns("specview1"))                
)
            )
          )
          
          
      )
    )
  )
}


#' siriusLabels
#' 
#' Generate peak labels with molecular formulas from a SIRIUS fragmentation tree
#' 
#' @param tree SIRIUS fragmentation tree (as list, parsed from json file)
#' @param minint minimum relative intensity (0 to 1) of a fragment to be labeled
#' 
#' @return a data.frame to be used as \code{labels} in \code{\link{SpecModule2}()}, or NULL
#' @noRd
siriusLabels <- function(tree, minint = 0.02){
    
    if(!length(tree$fragments)){return(NULL)}
    
    int <- sapply(tree$fragments,function(x){x$relativeIntensity})
    mz <- sapply(tree$fragments,function(x){x$mz})
    mf <- sapply(tree$fragments,function(x){x$molecularFormula})
    
    sel <- int >= minint
    
    if(!any(sel)){return(NULL)}
    
    data.frame(x = mz[sel],
               y = int[sel]*100,
               label = paste0(format(round(mz[sel],5), nsmall = 5, scientific = F), " (", mf[sel], ")"),
               stringsAsFactors = F)
}
