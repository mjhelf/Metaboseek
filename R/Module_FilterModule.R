#' FilterModule
#' 
#' Module to apply filters to a featureTable (UI). Has to be inside a 
#' MultiFilterModule, and will modify the parent modules internalValues, accessed as values$MultiFilter!
#' 
#' @inherit MseekModules
#' @param initValues set initial values for input fields
#' 
#' @return a reactivevalues object with its internalValues
#' 
#' @describeIn FilterModule server logic
#' 
#' @export 
FilterModule <- function(input,output, session,
                                    values = reactiveValues(featureTables = NULL,
                                                            MultiFilter = NULL),
                         static = list(lab = "Filter"),
                         initValues = list(active = F,
                                           filter = TRUE,
                                           colSelected = NULL,
                                           summary = NULL,
                                           numeric = T,
                                           minSel = NULL,
                                           maxSel = NULL,
                                           modeSel = NULL,
                                           txtSel = NULL,
                                           minSelInit = NULL,
                                           maxSelInit = NULL,
                                           modeSelInit = NULL,
                                           txtSelInit = NULL,
                                           loadingFilters = F,
                                           excludeNAs = TRUE)
){
  
  ns <- NS(session$ns(NULL))
  
  internalValues <- ListToReactiveValues(initValues)
  
  #    reactive({paste0(df(),"!!!")})
  fu <- reactive({   df()})
  
  output$activeCheck <- renderUI({checkboxInput(ns('activecheck'), 'activate', value = internalValues$active)})
  
  observeEvent(input$activecheck,{
    
    internalValues$active <- input$activecheck
    MultiFilter(values)$outdated <- T
    
    
  })
  
  output$NACheck <- renderUI({checkboxInput(ns('nacheck'), 'exclude NAs', value = internalValues$excludeNAs)})
  
  observeEvent(input$nacheck,{
    
    internalValues$excludeNAs <- input$nacheck
    MultiFilter(values)$outdated <- T
    
    
  })
  
  #inp <- reactive({input$colSel})
  
  # output$insider <- renderPrint({print(summary(df()[,input$colSel])
  # )})
  
  output$colSel <- renderUI({
    
    tooltip <- if(internalValues$numeric){
      tryCatch({
      paste0("Numeric column, range:",
             round(min(as.numeric(FeatureTable(values)$df[,internalValues$colSelected]), na.rm = TRUE),3),
             " - ", 
             round(max(as.numeric(FeatureTable(values)$df[,internalValues$colSelected]), na.rm = TRUE),3),
             ", mean: ",
             round(mean(as.numeric(FeatureTable(values)$df[,internalValues$colSelected]), na.rm = TRUE),3),
             ", median: ",
             round(median(as.numeric(FeatureTable(values)$df[,internalValues$colSelected]), na.rm = TRUE),3),
             ", NAs: ",
             sum(is.na(as.numeric(FeatureTable(values)$df[,internalValues$colSelected])))
      )},
      warning = function(w){paste("Error in calculation")},
      error = function(e){paste("Error in calculation")})
      }else{"This column does not contain numeric values."}
    
    div(title = tooltip,
    selectizeInput(ns('colsel'), static$lab,
                                            choices = MultiFilter(values)$colnames,
                                            selected = if(is.null(internalValues$colSelected) || !internalValues$colSelected %in% MultiFilter(values)$colnames){NULL}else{internalValues$colSelected},
                                            multiple = F,
                   options = list(maxOptions = 10000))
    )
    }) 
  
  observeEvent(input$colsel,{
    
    internalValues$colSelected <- input$colsel
    MultiFilter(values)$outdated <- T
    
  })
  
 
  observeEvent(internalValues$colSelected,{
    if(!internalValues$loadingFilters){
    #returns TRUE if the selected column is numeric
    #internalValues$numeric <- !is.na(as.numeric(FeatureTable(values)$df[1,internalValues$colSelected]))
    internalValues$numeric <- is.numeric(FeatureTable(values)$df[1,internalValues$colSelected])
    
    if(length(internalValues$numeric) > 0 && internalValues$numeric){
    premin <- min(as.numeric(FeatureTable(values)$df[,internalValues$colSelected]), na.rm = TRUE)
    internalValues$minSelInit <- ifelse(premin < 0, premin*1.01, premin*0.99)
    
    premax <- max(as.numeric(FeatureTable(values)$df[,internalValues$colSelected]), na.rm = TRUE)
    internalValues$maxSelInit <- ifelse(premax < 0, premax*0.99, premax*1.01)
    }
    }else{
      internalValues$loadingFilters <- F
    }
  })
  
  
  #  if(!is.null(cond()){
  output$minSel <- renderUI({if(internalValues$numeric){column(3,numericInput(ns('minsel'), 'min.', 
                                                                           value = internalValues$minSelInit,
                                                                           min = NA,
                                                                           max = NA)
                                                               )
    }})
  
  observeEvent(input$minsel,{
    internalValues$minSel <- input$minsel
    MultiFilter(values)$outdated <- T
    
  })
  
  output$maxSel <- renderUI({if(internalValues$numeric){column(3,numericInput(ns('maxsel'), 'max.',
                                                                           value = internalValues$maxSelInit,
                                                                           min = NA,
                                                                           max = NA)
                                                               )
    }})
  
  observeEvent(input$maxsel,{
    internalValues$maxSel <- input$maxsel
    MultiFilter(values)$outdated <- T
    
  })
  
  output$modeSel <- renderUI({if(!internalValues$numeric){column(3,selectizeInput(ns('modesel'), 'condition',
                                                                               choices = c("contains", "does not contain", "is", "is not"),
                                                                               selected = internalValues$modeSelInit,
                                                                               multiple = F)
                                                                 )
    }})
  
  observeEvent(input$modesel,{
    internalValues$modeSel <- input$modesel
    MultiFilter(values)$outdated <- T
    
  })
  
  output$txtSel <- renderUI({if(!internalValues$numeric){column(3,
                                                                textInput(ns('txtsel'), 'string',
                                                                         value = internalValues$txtSelInit)
                                                                )
    }})
  
  observeEvent(input$txtsel,{   
    internalValues$txtSel <- input$txtsel

    MultiFilter(values)$outdated <- T
    
  })
  
  

    
  return(internalValues)
  
  
  
}

#' @describeIn FilterModule UI elements
#' @export
FilterModuleUI <- function(id){
  ns <- NS(id)
  if(!is.null(htmlOutput(ns('colSel')))){
    tagList(
      fluidRow(
        column(1,
               htmlOutput(ns('activeCheck'))
               #                   checkboxInput(ns('toggler'), 'activate')
        ),
        column(1,
               htmlOutput(ns('NACheck'))
               ),
        column(4,    
               htmlOutput(ns('colSel'))),
               htmlOutput(ns('minSel')),
               htmlOutput(ns('maxSel')),
               htmlOutput(ns('modeSel')),
                htmlOutput(ns('txtSel'))
      
    )
    )
  }
}
