#' FeatureReportModule
#' 
#' Module for visualization of MS1 and MS2 spectra along with EICs, plus option 
#' to plot them together with SIRIUS results in a pdf
#' 
#' @inherit MseekModules
#' 
#' 
#' @param MS2feed \code{reactive({})} list with the current MS2 scans, in the format required for 
#' \code{reactives} in \code{\link{SpecModule2}()}, and with an additional \code{rt} column in 
#' \code{scantable} (retention time in seconds)
#' @param tree feed SIRIUS fragmentation tree in from MS2BrowserModule
#' @param fragments feed SIRIUS fragmentation annotation for the MS2 scan
#' 
#' @return 
#' Returns its internalValues
#' 
#' @describeIn FeatureReportModule server logic
#' 
#' @export 
FeatureReportModule <- function(input,output, session,
                                   values,
                                MS2feed = reactive({NULL}),
                                tree = reactive({}),
                                fragments = NULL){
  
  ns <- NS(session$ns(NULL))
  
  EICcache <- reactiveValues()
  internalValues <- reactiveValues(iSpec1 = NULL,
                                   yaxmax = NULL,
                                   reltoCheck = F,
                                   subtitleColumns = "comments")
  
  
  output$pdfButton <- downloadHandler(filename= function(){
    titleout <- "featureReport"
    
    return(paste0(titleout,".pdf"))}, 
    content = function(file){
      
      # if(!is.null(fragments)){
      #   print(fragments()$fragments)}
      
      grp <- if(!is.null(GlobalOpts(values)$groupBy)
                && GlobalOpts(values)$groupBy %in% c("grouping", "grouping2")){GlobalOpts(values)$groupBy}else{"grouping"}
      
      featureReport(pdf_settings = list(file = file, width = NULL, height = NULL),
                    layout_settings = min(GlobalOpts(values)$plotCols,length(MSLayout(values)[[grp]])),
                    EICplots = plotEngine(),
                    #do not show the marker in the report
                    MS1 = iSpec1$plotArgs[names(iSpec1$plotArgs) != "highlights"],
                    MS2 = MS2spec$plotArgs[names(MS2spec$plotArgs) != "highlights"],
                    tree = list(tree = tree(),
                                resolution = 5000),
                    fragments = if(!is.null(fragments)){
                      fragments()
                      }else{NULL},
                    
                    selectMS2 = if(is.null(MS2feed()$scantable)){NULL}
                                else{names(MSrawData(values))[basename(names(MSrawData(values))) %in% basename(MS2feed()$scantable$file)]}
                      )
      
    },
    
    
    
    contentType = "application/pdf")
  
  output$pdfTree <- downloadHandler(filename= function(){
    titleout <- "TreeOnly"
    
    return(paste0(titleout,".pdf"))}, 
    content = function(file){
      plotTree(tree = tree(),
                                resolution = 5000,
                                filename = file)
      
    },
    
    
    
    contentType = "application/pdf")
  
  
 plotEngine <- reactive({

    if(!is.null(MSrawData(values)) && !is.null(MSLayout(values)$grouping)){
      rtmid <- if(is.null(selectedRows(values))){NULL}else{MainTable(values)$liveView[selectedRows(values)[1],"rt"]}
      mzmid <- if(is.null(selectedRows(values))){NULL}else{MainTable(values)$liveView[selectedRows(values)[1],"mz"]}
      RTall <- GlobalOpts(values)$RTtoggle
      adducts <- if(is.null(MSData(values)$massShifts$shifts)){0}else{MSData(values)$massShifts$shifts}
      RTcorrect <- if(is.null(input$RtCorrActive) || !input$RtCorrActive){NULL}else{MSData(values)$RTcorr}
      
      # mzx <- data.frame(mzmin = mzmid - mzmid*GlobalOpts(values)$PPMwindow*1e-6,
      #                  mzmax = mzmid + mzmid*GlobalOpts(values)$PPMwindow*1e-6)
      
      if(any(RTall, is.null(rtmid))){ # any can handle NULL, seems more flexible than ||
        rtmid <- NULL
        rtx <- NULL
      }else{
        rtx <- data.frame(rtmin = rtmid - GlobalOpts(values)$RTwindow,
                          rtmax = rtmid + GlobalOpts(values)$RTwindow)
      }
      
      #generate mz boundary df
      if(any(GlobalOpts(values)$TICtoggle, is.null(mzmid)) ){
        mzmid <- if(!is.null(rtmid)){rep(100,length(rtmid))}else{100}
        mzx <- data.frame(mzmin = mzmid-1,
                          mzmax = mzmid+1)
        
      }else{
        mzx <- data.frame(mzmin = mzmid - mzmid*GlobalOpts(values)$PPMwindow*1e-6,
                          mzmax = mzmid + mzmid*GlobalOpts(values)$PPMwindow*1e-6)
      }
      
      
      EICcache[[activeMSLayout(values)]] <- multiEICplus(rawdata= MSrawData(values)[basename(names(MSrawData(values))) %in% basename(MSLayout(values)$filelist)  ],
                                                               mz = mzx,
                                                               rt = if(is.null(RTcorrect)){rtx}else{NULL},
                                                               rnames = row.names(mzmid), #major item names
                                                               byFile = F, #if true, table will be sorted by rawfile, otherwise by feature
                                                               adducts,
                                                               RTcorr = RTcorrect
      )
      
      #make subtitles
      
      subtitles <- NULL
      
      if(length(internalValues$subtitleColumns) > 0  && internalValues$subtitleColumns[1] != ""){
        
        subtitles <- paste0(internalValues$subtitleColumns[1], ": ",
                       MainTable(values)$liveView[selectedRows(values)[1],internalValues$subtitleColumns[1]])
        
        if(length(internalValues$subtitleColumns) > 1){
        for( i in 2:length(internalValues$subtitleColumns)){
          
          subtitles <- paste0(subtitles, " ", internalValues$subtitleColumns[i], ": ",
                              MainTable(values)$liveView[selectedRows(values)[1],internalValues$subtitleColumns[i]])
          
        }
        }
        

      }
      
      if(!is.null(GlobalOpts(values)$colorBy) 
         && GlobalOpts(values)$colorBy %in% c("grouping", "grouping2")
         &&!is.null(GlobalOpts(values)$groupBy)
         && GlobalOpts(values)$groupBy %in% c("grouping", "grouping2")){
        
      cr <-  makeColorscheme(maingroup = MSLayout(values)[[GlobalOpts(values)$groupBy]],
                                    colorgroup =MSLayout(values)[[GlobalOpts(values)$colorBy]],
                                    colrange = GlobalOpts(values)$colorscheme,
                                    transparency = GlobalOpts(values)$plotTransparency)
        
      }else{
        cr <- GlobalOpts(values)$colorscheme
      }

      grp <- if(!is.null(GlobalOpts(values)$groupBy)
                && GlobalOpts(values)$groupBy %in% c("grouping", "grouping2")){GlobalOpts(values)$groupBy}else{"grouping"}
      list(rtmid = rtmid,
           mzmid = mzmid,
           glist = MSLayout(values)[[grp]],
           cols = min(GlobalOpts(values)$plotCols,length(MSLayout(values)[[grp]])),
           colrange = cr,
           transparency = GlobalOpts(values)$plotTransparency,
           RTall = GlobalOpts(values)$RTtoggle,
           TICall = GlobalOpts(values)$TICtoggle || is.null(selectedRows(values)),
           rtw = GlobalOpts(values)$RTwindow,
           ppm = GlobalOpts(values)$PPMwindow,
           rdata = MSrawData(values)[basename(names(MSrawData(values))) %in% basename(MSLayout(values)$filelist)  ],
           pdfFile = NULL,
           leadingTIC = F,
           lw = GlobalOpts(values)$plotLw,
           adducts = if(is.null(MSData(values)$massShifts$shifts)){0}else{MSData(values)$massShifts$shifts},
           cx = GlobalOpts(values)$plotCx,
           midline = GlobalOpts(values)$MLtoggle,
           yzoom = GlobalOpts(values)$plotYzoom,
           RTcorrect = if(is.null(input$RtCorrActive) || !input$RtCorrActive){NULL}else{MSData(values)$RTcorr},
           importEIC = EICcache[[activeMSLayout(values)]],
           globalYmax = internalValues$reltoCheck,
           subtitles = subtitles,
           relPlot = GlobalOpts(values)$relPlotToggle,
           raise = GlobalOpts(values)$raiseToggle,
           RescaleExclude = "MS2"
      )
      
    }else{
      
      NULL
      }
    
  })
  
  output$mainPlotEICsPre <- renderPlot({
    if(!is.null(plotEngine())){
    
      
      do.call(EICgeneral, plotEngine())
      
    }
    
  }, bg = "white", execOnResize = T)
 
  
  mainPlotHeight <- reactive({if(!is.null(activeMSLayout(values)) && activeMSLayout(values) != ""){
    sizeFactor <- if(!is.null(input$miniPlots) && input$miniPlots){0.4}else{1}

    paste0(sizeFactor*(ceiling(length(MSLayout(values)$grouping)/min(GlobalOpts(values)$plotCols,
                                                                                                  length(MSLayout(values)$grouping)))*400+100),"px")
  }
    else{"auto"}
  })
  
  output$mainPlotEICs <- renderUI({
    if(!is.null(MSrawData(values))){
      plotOutput(ns("mainPlotEICsPre"),
                 height = mainPlotHeight()
      )
    }
  })
  
  
  
  
  observe({if(!is.null(activeMSLayout(values)) && !is.null(EICcache[[activeMSLayout(values)]])) {
    
    maxI <- which.max(EICcache[[activeMSLayout(values)]][[1]][,"intmax"])
    maxsc <- which.max(EICcache[[activeMSLayout(values)]][[1]][maxI,"intensity"][[1]])
    
    
    EICcache$iSpec1_feed <- list(File = row.names(EICcache[[activeMSLayout(values)]][[1]])[maxI],
                scan = EICcache[[activeMSLayout(values)]][[1]][maxI,"scan"][[1]][maxsc],
                rt = EICcache[[activeMSLayout(values)]][[1]][maxI,"rt"][[1]][maxsc]
                )
    
  }else{
    EICcache$iSpec1_feed <- NULL
  }
  })
  
  
  MS2spec <- callModule(SpecModule2, "ms2spec",
                        values = reactiveValues(MSData = MSData(values),
                                                GlobalOpts = GlobalOpts(values)),
                        reactives = reactive({MS2feed()}),
                        layout = reactive({list(height = 350,
                                                brushDirection = "xy",
                                                showHover = TRUE)})
  )
  
  #is there an MS2 spectrum? If so, show the corresponding MS1 spectrum
  hasMS2 <- reactive({
    !is.null(MS2spec$plotArgs) && !is.null(MS2feed()$scantable) && nrow(MS2feed()$scantable) > 0
  })
  
  iSpec1 <- callModule(SpecModule2, "Spec1",
                       values = reactiveValues(MSData = MSData(values),
                                               GlobalOpts = GlobalOpts(values)),
                       reactives = reactive({
                         
                         mz <- if(is.null(selectedRows(values))){NULL}else{
                           MainTable(values)$liveView[selectedRows(values)[1],"mz"]}
                         
                         if(hasMS2()){
                           
                           scantable <- closestMS1scans(MS2feed()$scantable, MSrawData(values))
                           
                           if(nrow(scantable) == 0){return(NULL)}
                           
                           list(scantable = scantable,
                                type = "ms1",
                                k = 10,
                                xrange = if(is.null(mz)){NULL}else{c(mz-3, mz+7)},
                                markermz = mz)
                           
                         }else if(!is.null(EICcache$iSpec1_feed)){
                           
                           list(scantable = data.frame(file = EICcache$iSpec1_feed$File[[1]],
                                                       scan = EICcache$iSpec1_feed$scan[[1]],
                                                       stringsAsFactors = F),
                                type = "ms1",
                                k = 20,
                                xrange = if(is.null(mz)){NULL}else{c(mz-10, mz+10)},
                                markermz = mz)
                         }else{
                           NULL
                         }
                       }), 
                       layout = reactive({list(active = hasMS2() || isTRUE(input$ShowSpec),
                                               height = 350,
                                               ppm = GlobalOpts(values)$PPMwindow,
                                               brushDirection = "xy",
                                               showHover = TRUE)})
  )
  
  observeEvent(iSpec1,{internalValues$iSpec1 <- iSpec1},
               once = TRUE,
               ignoreNULL = FALSE)
  
  SelectMSGrouping <- callModule(SelectMSGroupingModule, "selectLayout",
                                 values = reactiveValues(MSData = MSData(values)),
                                 static = list(editOnly = F)
  )
  
 
  
  output$reltocheck <- renderUI({
    div(title = "Plot EICs for all groups to the same scale (the highest intensity value in all EICs for a feature).",
           checkboxInput(ns("reltoCheck"), "Rescale", value = internalValues$reltoCheck)
    )
    
  })
  
  output$subtitleSelect <- renderUI({
    div(title = "Select columns to use for the plot subtitle. All columns currently selected for the main table can be used.",
           selectizeInput(ns("subtitleselect"), "Subtitle content", 
                          selected = internalValues$subtitleColumns, 
                          choices = colnames(MainTable(values)$liveView),
                          multiple = TRUE,
                          options = list(maxOptions = 10000))
)
  })



  observeEvent(input$subtitleselect,{
    internalValues$subtitleColumns <- input$subtitleselect
  })
  
  observeEvent(input$reltoCheck,{
    internalValues$reltoCheck <- input$reltoCheck
  })
  
  return(internalValues)
  
}


#' @describeIn FeatureReportModule UI elements
#' @export 
FeatureReportModuleUI <- function(id){
  
  ns <- NS(id)
  
  fluidPage(
    fluidRow(
      #tags$head(
      # tags$style(type="text/css", "label{ display: table-cell; text-align: center; vertical-align: middle; } .form-group { display: table-row;}")
      #),
      
      
      column(1,
             checkboxInput(ns("RtCorrActive"), "RT correction", value = F)
      ),
      
      column(1,
             checkboxInput(ns("ShowSpec"), "Show spectrum", value = F)
      ),
      
      column(1,
             div(title = "Make EIC plots smaller to gain vertical space",  checkboxInput(ns("miniPlots"), "small EICs", value = F))
      ),
      
      column(1,
             htmlOutput(ns("reltocheck"))
             ),
       column(2,
              htmlOutput(ns("subtitleSelect"))
       ),
      column(1,
             downloadButton(ns("pdfButton"), "Save Plot")
      ),
      column(1,
             downloadButton(ns("pdfTree"), "Save Tree")
      ),
      
      column(4,
             SelectMSGroupingModuleUI(ns("selectLayout"))
      )
    ),
    
    
    fluidRow(
      #imageOutput("mainPlotPlaceholder"),
      htmlOutput(ns("mainPlotEICs"))),
    
    fluidRow(
      column(6,
      SpecModule2UI(ns("Spec1"))
    ),
    column(6,
           SpecModule2UI(ns("ms2spec"))
    ))#,
  #  fluidRow(
 #     DiagrammeR::grVizOutput(ns("siriusTreePlot"), width = "100%", height = "500px")
 # )
  )  
}


#' closestMS1scans
#' 
#' Find the MS1 scans that were recorded closest to a set of MS2 scans
#' 
#' @param scantable data.frame with columns \code{file} and \code{rt} (in seconds)
#' @param msdata named list of xcmsRaw objects
#' 
#' @return a data.frame with columns \code{file}, \code{scan} (index of the MS1 scan) and
#'  \code{rt}. Files that are not in \code{msdata} are ignored.
#' @noRd
closestMS1scans <- function(scantable, msdata){
  
  filesel <- match(basename(as.character(scantable$file)), basename(names(msdata)))
  
  scantable <- scantable[!is.na(filesel),]
  filesel <- filesel[!is.na(filesel)]
  
  scans <- mapply(function(i, rt){which.min(abs(msdata[[i]]@scantime - rt))},
                  filesel, scantable$rt)
  
  data.frame(file = basename(as.character(scantable$file)),
             scan = as.integer(unlist(scans)),
             rt = as.numeric(unlist(mapply(function(i, scan){msdata[[i]]@scantime[scan]},
                                           filesel, scans))),
             stringsAsFactors = F)
}
