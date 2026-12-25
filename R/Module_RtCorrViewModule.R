#' RtCorrViewModule
#' 
#' Module to plot retention time correction results
#' 
#' @inherit MseekModules
#' 
#' @return Returns nothing
#' 
#' @describeIn RtCorrViewModule Server logic
#' 
#' @export 
RtCorrViewModule <- function(input,output, session, values){
  
  ns <- NS(session$ns(NULL))
  
  observeEvent(input$RtCorrLoad$datapath,{
  
      tryCatch({    
      if(grepl("\\.[Rr][Dd][Ss]$", input$RtCorrLoad$datapath)){
      MSData(values)$RTcorr <- readRDS(input$RtCorrLoad$datapath)
      }else{
    MSData(values)$RTcorr <- attach(input$RtCorrLoad$datapath)$rtx
      }
    for(i in 1:length(MSData(values)$RTcorr$noncorr)){
      
      MSData(values)$RTcorr[["rtdiff"]][[i]] <- MSData(values)$RTcorr$noncorr[[i]]-MSData(values)$RTcorr$corr[[i]]
      
    }
    },
  error = function(e){
      
      showNotification(paste("ERROR: Loading of RT correction information failed:", e), type = "error", duration = NULL)
      
      
      })
  })
 
  
  output$rtcorr <- renderPlot({
    if(!is.null(MSData(values)$RTcorr)){
      RTplot(MSData(values)$RTcorr,
             colscheme = GlobalOpts(values)$colorscheme,
             liwi =  2* GlobalOpts(values)$plotLw,
             cx = GlobalOpts(values)$plotCx)
    }
    
  })
  
  
}

#' @describeIn RtCorrViewModule UI elements
#' @export
RtCorrViewModuleUI <- function(id){
  ns <- NS(id)
  
  fluidPage(
  fluidRow(
    
    column(4,
           fileInput(ns('RtCorrLoad'), "Load Retention time correction data",
                     accept= NULL
           )
    ),
    
    column(8,
           plotOutput(ns("rtcorr"))
    ))
  )
}