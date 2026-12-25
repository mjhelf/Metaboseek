#' MZcalcModule
#' 
#' Module for calculating mzs from molecular formulas in the FeatureTable
#' 
#' @inherit MseekModules
#' 
#' @return Returns its internalValues
#' 
#' @describeIn MZcalcModule Server logic
#' 
#' @export 
MZcalcModule <- function(input,output, session, values){
  ns <- NS(session$ns(NULL))
  
  internalValues <- reactiveValues(done = FALSE)
  
  output$formulaColumn <- renderUI({
    
    selectizeInput(ns("formulacolumn"), "Molecular formula column:", 
                   selected = "formula",
                   choices = colnames(FeatureTable(values)$df),
                   multiple = F,
                   options = list(maxOptions = 10000))
    
    
  })
  
  
  dialog <- callModule(ModalWidget, "mzcalcbutton",
                       reactives = reactive({  
                         list(fp = fluidPage(
                           fluidRow(
                             p("A new Feature Table will be generated, based on the molecular formulas in the currently active Feature Table. Formulas provided should be those of uncharged molecules.")
                           ),
                           fluidRow(
                             column(4,
                                    htmlOutput(ns("formulaColumn"))
                             ),
                             column(3,
                                    selectizeInput(ns("chargesel"), "Charge states:", 
                                                   selected = 1,
                                                   choices = c(-3, -2, -1, 1, 2, 3),
                                                   multiple = T)
                             ),
                             
                             column(1,
                                    actionButton(ns("abutton"), "Calculate")
                             )
                           )
                           
                         ) )     }),
                       static = list(tooltip = "Calculate Calculate m/z values for the molecula formulas in this table",
                                     title = "Calculate m/z values", 
                                     label = "Calculate m/z",
                                     icon = icon("calculator", lib = "font-awesome")))
  
  
  
  
  observeEvent(input$abutton,{
    tryCatch({
      withProgress(message = 'Please wait!', detail = "Finding peaks", value = 0.5, {
        
          updateFT(values)
          
        tabid <- paste0("table",length(FTindex(values)))
        names(tabid) <- paste0("mzcalc_", paste(input$chargesel, collapse = "_"), FeatureTable(values)$tablename)
        
        newdf <-  calcMZs(FeatureTable(values)$df,
                          charges = as.integer(input$chargesel), carrier = "H",
                          monoisotopic = T, mf_column = input$formulacolumn)

        
        if(is.null(newdf) || nrow(newdf) == 0){
          
          removeModal()
          showModal(
            modalDialog(
              p("No m/z values could be calculated for this feature table in the loaded feature table. Make sure you selected a column with molecula formulas.")
              ,
              title = "m/z calculation failed!",
              easyClose = T,
              fade = F,
              size = "s",
              footer = modalButton("Ok") 
            ))
          
        }else{
          
         
          #simpler:
          FTlist(values)[[tabid]] <- constructFeatureTable(df = newdf,
                                                                        tablename = names(tabid),
                                                                        anagrouptable = NULL,
                                                                        editable = F)
          #FTlist(values)[[tabid]]$df <- newdf
          
          FTindex(values) <- c( FTindex(values), tabid)
          featureTables(values)$tableSwitch <- T
          activeFT(values) <- unname(tabid)
          rowFilters(values) <- TRUE
          
          
          removeModal()
          showNotification(paste("m/z calculation completed."), duration = 0, type = "message")
          
        }}
      )},
      error = function(e){
        
        showNotification(paste("An error occured: ", e), duration = 0, type = "error")
        
        
      })
    
  })
  
  
  return(internalValues)
}

#' @describeIn MZcalcModule UI elements
#' @export
MZcalcModuleUI <- function(id)
{
  ns <- NS(id)
  
  ModalWidgetUI(ns("mzcalcbutton"))
  
}