#' SelectActiveTableModule
#' 
#' Module to select the active Feature Table
#' 
#' @inherit MseekModules
#' 
#' @return Returns nothing
#' 
#' @describeIn SelectActiveTableModule Server logic
#' 
#' @export 
SelectActiveTableModule <- function(input,output, session,
                           values = reactiveValues(featureTables = NULL,
                                                   MainTable = NULL)
){
  
  ns <- NS(session$ns(NULL))
  
  
  output$activeTable <- renderUI({
    selectizeInput(ns('activeTable'), 'Active Table', 
                   selected = activeFT(values), 
                   choices = FTindex(values),
                   multiple = FALSE)
  })  
  
  observeEvent(input$activeTable, { 
    
    #  if(activeFT(values) != input$activeTable){

    updateFT(values)
    featureTables(values)$tableSwitch <- TRUE
    activeFT(values) <- input$activeTable
    rowFilters(values) <- TRUE
    #  }
  }, priority = 1000)
  
}

#' @describeIn SelectActiveTableModule UI elements
#' @export 
SelectActiveTableModuleUI <- function(id){
  
  ns <- NS(id)
 
  htmlOutput(ns("activeTable")) 
  
}