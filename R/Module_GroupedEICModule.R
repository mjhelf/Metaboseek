#' GroupedEICModule
#' 
#' Shiny Module to plot grouped EICs, using \code{\link{EICgeneral}()}
#' 
#' @inherit MseekModules
#' 
#' @return returns its internalValues
#' 
#' @describeIn GroupedEICModule server logic
#' 
#' @export 
GroupedEICModule <- function(input,output, session,
                                   values = reactiveValues(MSData = NULL,
                                                           featureTables = NULL,
                                                           GlobalOpts = NULL,
                                                           projectData = NULL)
){
  
  ns <- NS(session$ns(NULL))
  
  EICcache <- reactiveValues()
  
  
  
  output$pdfButton <- downloadHandler(filename= function(){
    titleout <- filenamemaker(projectData(values)$projectName,featureTables(values))
    
    return(paste0(titleout,".pdf"))}, 
    content = function(file){
      
        updateFT(values)
        
     subtitles <- NULL

     if(length(internalValues$subtitleColumns) > 0  && internalValues$subtitleColumns[1] != ""){

       subtitles <- paste0(internalValues$subtitleColumns[1], ": ",
                           FeatureTable(values)$df[na.omit(MainTable(values)$order[1:1000]),internalValues$subtitleColumns[1]])

       if(length(internalValues$subtitleColumns) > 1){
         for( i in 2:length(internalValues$subtitleColumns)){

           subtitles <- paste0(subtitles, " ", internalValues$subtitleColumns[i], ": ",
                               FeatureTable(values)$df[na.omit(MainTable(values)$order[1:1000]),internalValues$subtitleColumns[i]])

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
      
      EICgeneral(rtmid = FeatureTable(values)$df[na.omit(MainTable(values)$order[1:1000]),"rt"],
                 mzmid = FeatureTable(values)$df[na.omit(MainTable(values)$order[1:1000]),"mz"],
                 glist = MSLayout(values)[[grp]],
                 cols = min(GlobalOpts(values)$plotCols,length(MSLayout(values)[[grp]])),
                 colrange = cr,
                 transparency = GlobalOpts(values)$plotTransparency,
                 RTall = GlobalOpts(values)$RTtoggle,
                 rtw = GlobalOpts(values)$RTwindow,
                 ppm = GlobalOpts(values)$PPMwindow,
                 rdata = MSrawData(values)[basename(names(MSrawData(values))) %in% basename(MSLayout(values)$filelist)  ],
                 pdfFile = file,
                 leadingTIC = T,
                 TICall = GlobalOpts(values)$TICtoggle,
                 lw = GlobalOpts(values)$plotLw,
                 adducts = if(is.null(MSData(values)$massShifts$shifts)){0}else{MSData(values)$massShifts$shifts},
                 cx = GlobalOpts(values)$plotCx,
                 midline = GlobalOpts(values)$MLtoggle,
                 yzoom = GlobalOpts(values)$plotYzoom,
                 RTcorrect = if(is.null(input$RtCorrActive) || !input$RtCorrActive){NULL}else{MSData(values)$RTcorr},
                 globalYmax = internalValues$reltoCheck,
                 subtitles = subtitles,
                 relPlot = GlobalOpts(values)$relPlotToggle,
                 raise = GlobalOpts(values)$raiseToggle
      )
    },
    
    
    
    contentType = "application/pdf")
  
  
  output$mainPlotEICsPre <- renderPlot({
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
      
      EICgeneral(rtmid,
                 mzmid,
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
                 subtitles,
                 relPlot = GlobalOpts(values)$relPlotToggle,
                 raise = GlobalOpts(values)$raiseToggle
      )
      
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
                 height = mainPlotHeight()#,
                 #click = "spec2_click",
                 #hover = "mainPlot_hover",
                 #dblclick = "mainPlot_dblclick",
                 #brush = brushOpts(
                 #   id = "mainPlot_brush",
                 #  direction = "x",
                 # resetOnNew = TRUE)
      )
    }
  })
  
  
   output$adductPlot <- renderUI({
    if(length(MSData(values)$massShifts$shifts) > 0 && (length(MSData(values)$massShifts$shifts) > 1 || MSData(values)$massShifts$shifts != 0)){
      plotOutput(ns("adductLegend"), height = "30px")
    }
  })
   
 
  
  output$adductLegend <- renderPlot({
    if(length(MSData(values)$massShifts$shifts) > 0 && (length(MSData(values)$massShifts$shifts) > 1 || MSData(values)$massShifts$shifts != 0)){
      
      legendplot("center",
                 legend = MSData(values)$massShifts$labs,
                 lty = 1:length(MSData(values)$massShifts$labs),
                 lwd = GlobalOpts(values)$plotLw*1.2,
                 col = "black", bty = "n", 
                 cex = GlobalOpts(values)$plotCx, horiz = T)
    }
    
  }, height = 30)
  
  
  
  observe({
    toggleState(id = "pdfButton", condition = !is.null(activeMSLayout(values)))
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
  
  iSpec1 <- callModule(SpecModule2, "Spec1",
                       values = reactiveValues(MSData = MSData(values),
                                               GlobalOpts = GlobalOpts(values)),
                       reactives = reactive({
                         
                         if(is.null(EICcache$iSpec1_feed)){return(NULL)}
                         
                         mz <- if(is.null(selectedRows(values))){NULL}else{
                           MainTable(values)$liveView[selectedRows(values)[1],"mz"]}
                         
                         list(scantable = data.frame(file = EICcache$iSpec1_feed$File[[1]],
                                                     scan = EICcache$iSpec1_feed$scan[[1]],
                                                     stringsAsFactors = F),
                              type = "ms1",
                              k = 20,
                              xrange = if(is.null(mz)){NULL}else{c(mz-10, mz+10)},
                              markermz = mz)
                       }), 
                       layout = reactive({list(active = input$ShowSpec,
                                               height = 550,
                                               ppm = GlobalOpts(values)$PPMwindow,
                                               brushDirection = "xy",
                                               showHover = TRUE)})
  )
  
  SelectMSGrouping <- callModule(SelectMSGroupingModule, "selectLayout",
                                 values = reactiveValues(MSData = MSData(values)),
                                 static = list(editOnly = F)
  )
  
  internalValues <- reactiveValues(iSpec1 = iSpec1,
                                   yaxmax = NULL,
                                   reltoCheck = F,
                                   subtitleColumns = "comments")
  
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


#' @describeIn GroupedEICModule UI elements
#' @export 
GroupedEICModuleUI <- function(id){
  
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
      column(2,
             downloadButton(ns("pdfButton"), "Save Plot")
      ),
      
      column(4,
             SelectMSGroupingModuleUI(ns("selectLayout"))
      )
    ),
    
    
    fluidRow(
      #imageOutput("mainPlotPlaceholder"),
      htmlOutput(ns("mainPlotEICs"))),
    #plotOutput("mainPlotEICsPre")
    fluidRow(
      htmlOutput(ns("adductPlot"))
    ),
    
    fluidRow(
      SpecModule2UI(ns("Spec1"))
    )
  )  
}