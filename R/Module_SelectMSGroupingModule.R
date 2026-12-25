#' SelectMSGroupingModule
#' 
#' Module to set up MS data file grouping for plotting
#' 
#' @inherit MseekModules
#' 
#' @return Returns its internalValues
#' 
#' @describeIn SelectMSGroupingModule Server logic
#' 
#' @export 
SelectMSGroupingModule <- function(input,output, session, values,
                           static = list(editOnly = F)
){
  
  ns <- NS(session$ns(NULL))
  
  internalValues <- reactiveValues(MSGrouptable = NULL,
                                   active = NULL)
  
  output$activeTable <- renderUI({
    if(is.null(MSLayouts(values))){
      p("No MS data loaded")
    }else{
    selectizeInput(ns('activegrouping'), 'Active MS Grouping', 
                   selected = if(static$editOnly){internalValues$active}else{activeMSLayout(values)}, 
                   choices = names(MSLayouts(values)),
                   multiple = FALSE)
    }
  })  
  
  observeEvent(input$activegrouping, { 
    if(static$editOnly){
    internalValues$active <- input$activegrouping
    }else{
    activeMSLayout(values) <- input$activegrouping
}
  })
  
  return(internalValues)
}

#' @describeIn SelectMSGroupingModule UI elements
#' @export 
SelectMSGroupingModuleUI <- function(id){
  
  ns <- NS(id)
 
  htmlOutput(ns("activeTable")) 
  
}