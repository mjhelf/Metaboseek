#' MzqueryModule
#' 
#' Use the \code{MassTools} and \code{Rdisop} packages to predict molecular formulas
#' 
#' @inherit MseekModules
#' 
#' @describeIn MzqueryModule Server logic
#' 
#' @return Returns its internalValues
#' 
#' @importFrom MassTools calcMF
#' @importFrom BiocParallel bpparam
#' @importFrom Rdisop initializeElements
#' 
#' @export 
MzqueryModule <- function(input,output, session, values,
                          reactives = reactive({list(mz = NULL)})){
###Enter mz textInput
  ns <- NS(session$ns(NULL))
  
  
  internalValues <- reactiveValues(mz = NULL,
                               sources = NULL,
                               set = NULL #copy of set() to check if set() has changed
  )

observe({
  if(!identical(internalValues$set, reactives())){
  internalValues$mz <- reactives()$mz

  #if(!identical(names(internalValues$sources), internalValues$sources)){
  internalValues$sources <- names(reactives()$mz)
  #}
  
  internalValues$set <- reactives()
  #print(internalValues$mz)
}
    })

output$mzUI <- renderUI({
  #print("ui")
  fluidPage(
    fluidRow(
      h3("Molecular formula prediction"),
      column(5,
             fluidRow(
               column(3,
                      selectizeInput(ns("selelements"), "Elements",
                                     choices = names(getOption("MassTools.elements")),
                                     multiple = T,
                                     selected =   GlobalOpts(values)$mzquery.elements,
                                     options = list(maxOptions = 10000)#c("C","H","N","O","P","S")
                                     )),
               column(2,
                      numericInput(ns("mzcharge"), "Charge", value = GlobalOpts(values)$mzquery.mzcharge, step=1) 
               ),
               column(2,
                      numericInput(ns("mzppm"), "ppm", value = GlobalOpts(values)$mzquery.mzppm, step=0.1)),
               column(2,
                      numericInput(ns("minUnsat"), "min. DBE", value = GlobalOpts(values)$mzquery.minUnsat, step=1)),
               column(2,
                      numericInput(ns("maxUnsat"), "max. DBE", value = GlobalOpts(values)$mzquery.maxUnsat, step=1))
               ),
             
             fluidRow(
               column(3,
                      textInput(ns("minelements"), label = "Minimum elements:", value = GlobalOpts(values)$mzquery.minElements)
                      ),
               column(3,
                      textInput(ns("maxelements"), label = "Maximum elements:", value = GlobalOpts(values)$mzquery.maxElements)),
                      
               column(3,
                      selectizeInput(ns("selparity"), "Parity", choices = list("either" = "either",
                                                                               "odd" = "o",
                                                                               "even" = "e"),
                                     selected = GlobalOpts(values)$mzquery.parity)),
               column(3,
                      checkboxInput(ns("maxcounts"), label = "Element filter", value = GlobalOpts(values)$mzquery.maxcounts))
               ),
             
             fluidRow(
               column(3,
                      checkboxInput(ns("valencefilter"), label = "Valence filters", value = GlobalOpts(values)$mzquery.valencefilter)),
             column(3,
                    checkboxInput(ns("hcratio"), label = "H/C ratio", value = GlobalOpts(values)$mzquery.hcratio)),
      column(3,
             checkboxInput(ns("moreratios"), label = "NOPS/C ratio", value = GlobalOpts(values)$mzquery.moreratios)),
    column(3,
           checkboxInput(ns("elementheuristic"), label = "Element filter 2", value = GlobalOpts(values)$mzquery.elementheuristic))

               
             ),
    fluidRow(
      column(3,
             selectizeInput(ns("source"), label = "source", choices = c(internalValues$sources, "custom"), selected = GlobalOpts(values)$mzquery.source)),
      column(3,
             numericInput(ns("mzquery"), label = "custom m/z:", value = GlobalOpts(values)$mzquery.customMZ)),
      column(3,
             checkboxInput(ns("autoCalc"), label = "Calculate automatically", value = GlobalOpts(values)$mzquery.autoCalc),
             htmlOutput(ns("mzInfo"))),
      column(2,
             actionButton(ns("mzButton"), "calculate")),
      column(2,
             actionButton(ns("mzButton2"), "calculate all"))
               
      )),
      
      column(7,
             rHandsontableOutput(ns('hot1')),
             htmlOutput(ns("mzInfo2"))
      )
    ))
}) 

#make the mz query settings available everywhere:
observeEvent(c(input$selelements, input$mzppm, input$mzcharge,
               input$minUnsat, input$maxUnsat,
               input$minelements, input$maxelements,
               input$selparity, input$maxcounts,
               input$valencefilter, input$hcratio,
               input$moreratios, input$elementheuristic
               ),{
  
                   
  if(length(input$selelements) >0 && (is.null(GlobalOpts(values)$mzquery.elements) 
                                      || !all(input$selelements %in% GlobalOpts(values)$mzquery.elements)
                                      || !all(GlobalOpts(values)$mzquery.elements %in% input$selelements)
                                      )){
  GlobalOpts(values)$mzquery.elements <- input$selelements
  
                   }
  
  GlobalOpts(values)$mzquery.mzppm <- input$mzppm
  GlobalOpts(values)$mzquery.mzcharge <- input$mzcharge
  
  GlobalOpts(values)$mzquery.minUnsat <- input$minUnsat
  GlobalOpts(values)$mzquery.maxUnsat <- input$maxUnsat
  
  GlobalOpts(values)$mzquery.minElements <- input$minelements
  GlobalOpts(values)$mzquery.maxElements <- input$maxelements
  
  
  GlobalOpts(values)$mzquery.parity <- input$selparity
  GlobalOpts(values)$mzquery.maxcounts <- input$maxcounts
  
  GlobalOpts(values)$mzquery.valencefilter <- input$valencefilter
  GlobalOpts(values)$mzquery.hcratio <- input$hcratio
  
  GlobalOpts(values)$mzquery.moreratios <- input$moreratios
  GlobalOpts(values)$mzquery.elementheuristic <- input$elementheuristic

  GlobalOpts(values)$mzquery.source <- input$source
  GlobalOpts(values)$mzquery.customMZ <- input$mzquery
  GlobalOpts(values)$mzquery.autoCalc <- input$autoCalc
  
  
    
})

observeEvent(GlobalOpts(values)$mzquery.elements,{
            # if(length(GlobalOpts(values)$mzquery.elements) >0 
             #   && (is.null(GlobalOpts(values)$mzquery.elements))){
    GlobalOpts(values)$mzquery.InitializedElements <- initializeElements(GlobalOpts(values)$mzquery.elements)
             #}
})


output$mzInfo <- renderUI({
  #print(internalValues$mz[[input$source]])
   p(paste0("Calculate sum formulas for m/z ", 
          if(length(input$source) > 0 && input$source != "custom"){round(as.numeric(internalValues$mz[[input$source]]),5)}else{round(as.numeric(input$mzquery),5)}
         ))
})

output$mzInfo2 <- renderUI({
  #print(internalValues$mz[[input$source]])
  if(!is.null(mzauto()) && !is.null(mzauto()$table)){
  p("Showing results for m/z ",
           strong(round(as.numeric(mzauto()$mz),5)),
           "from ", mzauto()$source)
           
  }else{
    p("No molecular formulas found for current query!")
    
  }
})

mzauto <- reactive({
  if(length(input$selelements) != 0 && length(input$source) > 0 && input$source != "custom" && input$autoCalc){
    mzi <- as.numeric(internalValues$mz[[input$source]])
    
   
    
    return(list(table = calcMF(mzi, 
                               summarize = F,  
                               z = input$mzcharge,
                               ppm = input$mzppm,
                               elements = GlobalOpts(values)$mzquery.InitializedElements,
                               BPPARAM = NULL,#bpparam(),
                               Filters = list(DBErange = c(input$minUnsat,input$maxUnsat),
                                              minElements = input$minelements,
                                              maxElements = input$maxelements,
                                              parity = if(input$selparity == "either"){NULL}else{input$selparity},
                                              maxCounts = input$maxcounts,
                                              SENIOR3 = if(input$valencefilter){0}else{NULL},
                                              HCratio = input$hcratio,
                                              moreRatios = input$moreratios,
                                              elementHeuristic = input$elementheuristic)),
                # massquery(mzi,
                #                 elem = input$mzspace,
                #                 ppm= input$mzppm,
                #                 charge = input$mzcharge,
                #                 IntegerSaturation = input$integUnsat,
                #                 minUnsat = input$minUnsat,
                #                 maxUnsat = input$maxUnsat),
                mz = mzi,
                source = input$source))
  }
  else{
    return(mztab())
  }
  
})

#get sum formula table from ChemCalc
mztab <- eventReactive(input$mzButton,{
  #print(input$source)
  if(length(input$selelements) != 0 && length(input$source) > 0){
    mzi <- if(input$source != "custom"){as.numeric(internalValues$mz[[input$source]])}else{as.numeric(input$mzquery)}
  
   
    
    return(list(table = calcMF(mzi, 
                               summarize = F,  
                               z = input$mzcharge,
                               elements = GlobalOpts(values)$mzquery.InitializedElements,
                               ppm = input$mzppm,
                               BPPARAM = NULL,#bpparam(),
                               Filters = list(DBErange = c(input$minUnsat,input$maxUnsat),
                                              minElements = input$minelements,
                                              maxElements = input$maxelements,
                                              parity = if(input$selparity == "either"){NULL}else{input$selparity},
                                              maxCounts = input$maxcounts,
                                              SENIOR3 = if(input$valencefilter){0}else{NULL},
                                              HCratio = input$hcratio,
                                              moreRatios = input$moreratios,
                                              elementHeuristic = input$elementheuristic)),
                  
                  # massquery(mzi,
                  #                 elem = input$mzspace,
                  #                 ppm= input$mzppm,
                  #                 charge = input$mzcharge,
                  #                 IntegerSaturation = input$integUnsat,
                  #                 minUnsat = input$minUnsat,
                  #                 maxUnsat = input$maxUnsat),
                mz = mzi,
                source = input$source))
  }
    })

observeEvent(input$mzButton2,{
  #print(input$source)
 # if(length(input$source) > 0){
   
  tryCatch({
    withProgress(message = 'Please wait!', detail = "calculating molecular formulas", value = 0.5, {
    
      if(length(input$selelements) == 6
         && all(input$selelements %in% c("C","H","N","O","P","S"))){
        ele <-  NULL
      }else{
        ele <- initializeElements(input$selelements)
      }
    
        updateFT(values)
        
      res <- data.frame(predicted_MFs =if(!is.null(FeatureTable(values)$df$predicted_MFs)){
        FeatureTable(values)$df$predicted_MFs}
        else{
          character(nrow(FeatureTable(values)$df))
          },
                        stringsAsFactors = F)
    
    res$predicted_MFs[rowFilters(values)] <- calcMF(FeatureTable(values)$df$mz[rowFilters(values)], 
                               summarize = T,  
                               z = input$mzcharge,
                               ppm = input$mzppm,
                               BPPARAM = bpparam(),
                               elements = ele,
                               Filters = list(DBErange = c(input$minUnsat,input$maxUnsat),
                                              minElements = input$minelements,
                                              maxElements = input$maxelements,
                                              parity = if(input$selparity == "either"){NULL}else{input$selparity},
                                              maxCounts = input$maxcounts,
                                              SENIOR3 = if(input$valencefilter){0}else{NULL},
                                              HCratio = input$hcratio,
                                              moreRatios = input$moreratios,
                                              elementHeuristic = input$elementheuristic))
    
    FeatureTable(values) <- updateFeatureTable(FeatureTable(values),res)
    

    })
    showNotification(paste("Molecula formula calculation completed."), duration = 10, type = "message")
  },
  error = function(e){
    showNotification(paste("An error occured:", e), duration = NULL, type = "error")
    
  })
  
  
  
 # }
})


#render sum formula table
output$hot1 <- renderRHandsontable({
  if(!is.null(mzauto()) && !is.null(mzauto()$table)){
  #options(digits=8)
  rhandsontable(mzauto()$table,#[,which(colnames(mzauto()$table) != "info")],#format(mztab(),digits=10),
                #ftable1()[which(rownames(ftable1()) %in% input$selcol1),],
                readOnly = TRUE,
                contextMenu = FALSE,
                selectCallback = TRUE,
                height = 200,
              
                digits=8) %>%
    hot_cols(columnSorting = TRUE,format="0.000000")%>%
    hot_col("mz",format="0.000000")%>%
    hot_col("unsat",format="0.0")%>%
    hot_col("ppm",format="0.000")
  }
})

return(internalValues)

}

#' @describeIn MzqueryModule UI elements
#' @export 
MzqueryModuleUI <- function(id){
 ns <- NS(id)
 
  
htmlOutput(ns('mzUI'))

}



