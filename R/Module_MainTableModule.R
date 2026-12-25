#' MainTableModule
#' 
#' Main Feature Table viewer Module
#' 
#' @inherit MseekModules
#' 
#' @return returns its internalValues and modifies \code{\link{values}}
#' @describeIn MainTableModule server logic
#' 
#' @examples
#' \dontrun{
#' library(shiny)
#' 
#' ui <- MseekMinimalUI(MainTableModuleUI("examplemodule"),
#'                      diagnostics = F, dashboard = F)
#' 
#' server <- function(input, output) {
#'     MseekMinimalServer(diagnostics = F, data = F, tables = T)
#'     
#'     callModule(MainTableModule, "examplemodule", values = reactiveValues(featureTables = values$featureTables,
#'                                                                                           GlobalOpts = values$GlobalOpts,
#'                                                                                           projectData = values$projectData))
#' }
#' # Create Shiny app ----
#' shinyApp(ui, server)
#' }
#' @details 
#' \describe{
#' \item{static}{
#' \itemize{
#' \item \code{heigth} height of the Table view in pixels
#' \item \code{readOnly} if TRUE, no changes to table can be made from GUI
#' \item \code{contextMenu} if TRUE, allow right click 
#' \item \code{fixedColumnsLeft} number of columns to always show at the left 
#' even when scrolling horizontally
#' \item \code{invertReadOnly} character of column names for which to invert 
#' the readOnly rule (e.g. only allow editing on comments column)
#' \item \code{controls} show UI elements for filtering
#' \item \code{format} a named list with elements \code{col} and \code{format}
#' }
#' 
#' }
#' }
#' @export 
MainTableModule <- function(input, output, session,
                            values = reactiveValues(featureTables = NULL,
                                                    GlobalOpts = NULL,
                                                    projectData = NULL),
                            static = list(height = 300,
                                          readOnly = TRUE,
                                          contextMenu = TRUE,
                                          fixedColumnsLeft = 1,
                                          invertReadOnly = NULL,
                                          controls = TRUE,
                                          format = list(col = NULL,
                                                        format = NULL))
){
  
  #### Initialization ####
  
  ns <- NS(session$ns(NULL))
  
  internalValues <- reactiveValues(order = integer(0),
                                   inpage = integer(0),
                                   
                                   sortCheck = F,
                                   decreasing = T,
                                   sortBy = NULL,
                                   page = 1,
                                   set = NULL,
                                   liveView = NULL,
                                   hasUpdates = F,
                                   updatedFrom = NULL,
                                   resortTrigger = FALSE,
                                   renderedTable = NULL
  )
  
  observeEvent(values,{
  MainTable(values) <- internalValues
  }, once = TRUE)
  
  
  observeEvent(input$maintable$changes$changes,{
      internalValues$hasUpdates <- !is.null(input$maintable$changes$changes)
     # if(internalValues$hasUpdates){
          internalValues$updatedFrom <- internalValues$renderedTable
         # }
      }, priority = 2000, ignoreNULL = F)
  
  callModule(SelectActiveTableModule, "tablechange", values = reactiveValues(featureTables = featureTables(values),
                                                                             MainTable = internalValues))
  
  callModule(SaveTableModule, "savetable",
             reactives = reactive({list(df = NULL,
                                        filename = file.path("Saved Tables", 
                                                             paste0(
                                                                    gsub("\\.csv$","",FeatureTable(values)$tablename),
                                                                    #filter settings may be pasted here in the future
                                                                    ".csv"))
             )}),
             values = reactiveValues(projectData = projectData(values),
                                     featureTables = featureTables(values)),
             static = list(tooltip = "Save the Feature Table",
                           label = "Save Table",
                           format = c("csv"),
                           allowformats = list("Comma separated (.csv)" = "csv",
                                               "Metaboseek Feature Table (.mskFT)" = "mskFT",
                                               "Inclusion/Exclusion list" = "instrumentList",
                                               "MetaboAnalyst Peak Intensity Table" = "MetaboAnalyst"))
  )
  
  callModule(MseekHistoryWidget, "tablehistory", FT = reactive({FeatureTable(values)}))
  
  callModule(RenameTableModule, "tablerename", values)
  
  observeEvent(c(internalValues$page,
                 internalValues$decreasing,
                 internalValues$sortBy,
                 internalValues$sortCheck,
                 #featureTables(values)$tableSwitch,
                 rowFilters(values)),{
                   

                   #update the df with any possible changes before changing anything else
                   if(!is.null(input$maintable)
                      && !identical(FeatureTable(values)$df[internalValues$inpage,], internalValues$liveView)
                      && !is.null(internalValues$liveView)
                      && !is.null(input$maintable$changes$changes)
                      && !featureTables(values)$tableSwitch
                   ){
                       updateFT(values)
                     #FeatureTable(values)$df[row.names( internalValues$liveView),colnames( internalValues$liveView)] <-  internalValues$liveView
                   }
                     
                     internalValues$resortTrigger <- !internalValues$resortTrigger
                 })
  
  observeEvent(c(internalValues$resortTrigger,
                 featureTables(values)$tableSwitch),{
                 
                     # if(is.null(featureTables(values)$tableSwitch)
                     #    || !featureTables(values)$tableSwitch){
                     #    isolate({rowFilters(values) <- TRUE})
                     # }
                     
                   if(is.null(internalValues$sortBy) 
                      || !internalValues$sortBy %in% colnames(FeatureTable(values)$df)){
                     internalValues$sortBy <- colnames(FeatureTable(values)$df)[1]
                   }
                   
                   if(internalValues$sortCheck && length(internalValues$sortBy) > 0){
                     #this seems like it might be slow
                     whi <- if(length(rowFilters(values)) ==1 
                               && rowFilters(values)){seq(nrow(FeatureTable(values)$df))
                         }else{which(rowFilters(values))}
                     ord <- order(FeatureTable(values)$df[rowFilters(values),internalValues$sortBy],
                                  decreasing = internalValues$decreasing)
                     internalValues$order <- whi[ord]
                   }
                   #case that includes NULL (at initialization) and TRUE if no filter is active               
                   else if(length(rowFilters(values)) <2){
                     internalValues$order <- seq(nrow(FeatureTable(values)$df))
                   }else{
                     internalValues$order <- which(rowFilters(values))
                   }
                   internalValues$inpage <- if(is.null(GlobalOpts(values)$perPage)){
                     internalValues$order}
                   else if(internalValues$page >= ceiling(length(internalValues$order)/GlobalOpts(values)$perPage)){
                     internalValues$page <- ceiling(length(internalValues$order)/GlobalOpts(values)$perPage)
                     internalValues$order[c((internalValues$page*GlobalOpts(values)$perPage-(GlobalOpts(values)$perPage-1)):(length(internalValues$order)))]}
                   else{
                     if(internalValues$page < 1){internalValues$page <- 1}
                     internalValues$order[c((internalValues$page*GlobalOpts(values)$perPage-(GlobalOpts(values)$perPage-1)):(internalValues$page*GlobalOpts(values)$perPage))]}
                   
                   featureTables(values)$tableSwitch <- FALSE
                   
                   
                 })
  
  
  output$maintable <- renderRHandsontable({
    if(!is.null(FeatureTable(values))
        && length(internalValues$inpage > 0 )){
      
      selcols <- if(!is.null(featureTables(values)$selectedCols)){
          featureTables(values)$selectedCols[featureTables(values)$selectedCols %in% colnames(FeatureTable(values)$df)]
      }else{colnames(FeatureTable(values)$df)}
      
      #make sure non-atomic columns [such as specList] dont get into the handsontable (cause crashes):
      if(length(selcols)){
      selcols <- selcols[sapply(FeatureTable(values)$df[,selcols,drop = FALSE],is.atomic)]
      }
      
              internalValues$renderedTable <- activeFT(values)

      rhandsontable(FeatureTable(values)$df[internalValues$inpage, selcols],
                    readOnly = !FeatureTable(values)$editable,
                    contextMenu = FeatureTable(values)$editable,
                    selectCallback = TRUE,
                    height = if(length(internalValues$inpage) < 22){
                        NULL}else{500},
                    outsideClickDeselects = FALSE,
                    digits=8,
                    highlightCol = TRUE, 
                    highlightRow = TRUE,
                    autoWrapCol = FALSE,
                    autoWrapRow = FALSE) %>%
        hot_col("comments", readOnly = FALSE)%>%
        hot_cols(columnSorting = FALSE,format="0.000")%>%
        hot_col(col = grep("^mz", selcols, value = T), format="0.000000")%>%
        hot_cols(fixedColumnsLeft = 3)
      
      
      
      
    }
  })
  
  #make hot_to_r accessible from outside module
  observeEvent(input$maintable,{
    
    if(!is.null(input$maintable) && !identical(internalValues$liveView, hot_to_r(input$maintable))){
      internalValues$liveView <- hot_to_r(input$maintable)
    }
    
    if(is.null(input$maintable)){
      internalValues$liveView <- NULL
    }
    
  })
  
  observeEvent(input$maintable_select$select,{
    if(!is.null(input$maintable_select$select)){
      internalValues$selected_cols <- as.integer(input$maintable_select$select$c):as.integer(input$maintable_select$select$c2)
      internalValues$selected_rows <- as.integer(input$maintable_select$select$r):as.integer(input$maintable_select$select$r2)
    }
    
  })
  
  output$sortC <- renderUI({
    checkboxInput(ns('sortCheck'), 'sort', value = internalValues$sortCheck)
  })
  
  observeEvent(input$sortCheck,{
    internalValues$sortCheck <- input$sortCheck
  })
  
  output$decreasingC <- renderUI({
    checkboxInput(ns('decreasingCheck'), 'decreasing', value = internalValues$decreasing)
  })
  
  observeEvent(input$decreasingCheck,{
    internalValues$decreasing <- input$decreasingCheck
  })
  
  output$sortByC <- renderUI({
    
    selectizeInput(ns('sortBy'), "Sort by column",
                   choices = colnames(FeatureTable(values)$df),
                   selected = internalValues$sortBy,
                   options = list(maxOptions = 10000))
    
  })
  
  observeEvent(input$sortBy,{
    internalValues$sortBy <- input$sortBy
  })
  
  output$pageN <- renderUI({
    if(!FeatureTable(values)$editable){
      numericInput(ns('page'),
                   "page",
                   value = internalValues$page, min = 1)
    }
  })
  
  observeEvent(input$page,{
    if(!is.null(input$page) && !is.na(input$page)){
    internalValues$page <- input$page
    }
    
  })
  
  output$perPageI <- renderUI({
    if(!FeatureTable(values)$editable){
      textOutput(ns('tableInfo'))
    }
  })
  
  output$tableInfo <- renderText({
    if(!FeatureTable(values)$editable){
      paste0(length(internalValues$order),
             " items (",
             ceiling(length(internalValues$order)/GlobalOpts(values)$perPage),"page(s))"
      )
    }
    
  })
  
  output$tabCtrls <- renderUI({
    
    fluidRow(
      column(1,
             htmlOutput(ns('sortC')),
             htmlOutput(ns('decreasingC'))
      ),
      column(2,
             htmlOutput(ns('sortByC'))
      ),
      column(1,
             htmlOutput(ns('pageN'))
      ),
      column(2,
             htmlOutput(ns('perPageI'))
      ),
      column(1,
             SaveTableModuleUI(ns("savetable"))
      ),
      column(1,
             MseekHistoryWidgetUI(ns("tablehistory"))),
      column(3,
             SelectActiveTableModuleUI(ns("tablechange"))),
      column(1,
             RenameTableModuleUI(ns("tablerename")))
      
    )
    
  })
  
  output$tabUI <- renderUI({
    fluidRow(
      rHandsontableOutput(ns("maintable"))
    )
  })
  
  
  
  
  return(internalValues) 
}

#' @describeIn MainTableModule UI elements
#' @export
MainTableModuleUI <- function(id){
  
  
  ns <- NS(id)
  fluidPage(
   # shinyjs::useShinyjs(),
    htmlOutput(ns("tabUI")),
    htmlOutput(ns('tabCtrls'))
    
  )
  
  
}