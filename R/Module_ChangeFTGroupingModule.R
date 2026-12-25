#' ChangeFTGroupingModule
#' 
#' 
#' Module to select and group intensity columns in Feature tables.
#' 
#' @inherit MseekModules
#' 
#' @import shiny
#' @importFrom shinyjs toggle
#' 
#' @describeIn ChangeFTGroupingModule server logic for ChangeFTGroupingModule
#' @export 
ChangeFTGroupingModule <- function(input,output, session,
                                   values){
  
  ns <- NS(session$ns(NULL))
  
  
  GroupingTable <-  callModule(simpleTableModule, "groupingTable",
                               df = reactive({NULL}),
                               static = list(readOnly = F,
                                             contextMenu = T,
                                             height = 270)
  )
  
  Preview <-  callModule(simpleTableModule, "preview",
                         df = reactive({FeatureTable(values)$df[1:(min(10,nrow(FeatureTable(values)$df))),]}),
                         static = list(readOnly = T,
                                       contextMenu = F,
                                       height = 270)
  )
  
  callModule(SaveTableModule, "saveGrouping",
             reactives = reactive({list(df = GroupingTable$liveView,
                                        filename = file.path("Table_grouping", paste0(strftime(Sys.time(),"%Y%m%d_%H%M%S"),"_",gsub("\\.csv$",".tGrouping",FeatureTable(values)$tablename))))}),
             values = reactiveValues(projectData = projectData(values)),
             static = list(tooltip = "Save Grouping Table",
                           label = "Save",
                           format = c("tsv"))
  )
  
  TableLoader <- callModule(LoadTableModule, "tableLoader",
                            values = reactiveValues(projectData = projectData(values),
                                                    featureTables = NULL),
                            static = list(tooltip = "Load",
                                          label = "Load",
                                          format = list(header = T,
                                                        sep = "\t",
                                                        quote = '"',
                                                        stringsAsFactors = F),
                                          pattern = "\\.tGrouping$")
  )
  
  
  observeEvent(activeFT(values),{
    GroupingTable$df <- FeatureTable(values)$anagrouptable
    GroupingTable$update <- !GroupingTable$update
     })
  
  observeEvent(TableLoader$df,{
   
    if(!is.null(TableLoader$df)){
      GroupingTable$df <- TableLoader$df
      GroupingTable$update <- !GroupingTable$update
    }
  })
  
  # when pressing Select Columns button (intcols)
  ###Override default column range with selected columns when pressing Button intcols, and load new anagrouptable template
  observeEvent(input$intcols,{
    internalValues$colrange <- Preview$selected_cols
    
    Groupnames <- if(!is.null(FeatureTable(values)$anagrouptable$Group) 
                     && length(Preview$selected_cols) == nrow(FeatureTable(values)$anagrouptable)){
      FeatureTable(values)$anagrouptable$Group}
    else{rep("G1",(length(Preview$selected_cols)))}
    
    
    FeatureTable(values) <- updateFTgrouping(FeatureTable(values),
                                                                                   data.frame(Column=colnames(FeatureTable(values)$df)[Preview$selected_cols],
                                                                                              Group = Groupnames,
                                                                                              stringsAsFactors = F))
    
    GroupingTable$df <- FeatureTable(values)$anagrouptable
    GroupingTable$update <- !GroupingTable$update
    
  })
  
  # when pressing Select Columns button (intcols)
  ###Override default column range with selected columns when pressing Button intcols, and load new anagrouptable template
  observeEvent(input$updateGroups,{
    if(!is.null(GroupingTable$liveView)){
      
      cnames <- colnames(FeatureTable(values)$df)
      
      if(!any(c((!GroupingTable$liveView$Column %in% cnames), duplicated(GroupingTable$liveView$Column) ))){
        
        
        if(!identical(FeatureTable(values)$anagrouptable, GroupingTable$liveView)){
          
          if(length(FeatureTable(values)$anagrouptable$Group) > 0){
            groupCols <- paste0(unique(c(GroupingTable$liveView$Group,
                                         FeatureTable(values)$anagrouptable$Group)),
                                "__")}
          else{
            groupCols <- NULL
          }
          groupSpecificCols <- c("topgroup", "maxfold", "maxfoldover2", "best_minFold", "best_minFoldMean")
          
          internalValues$GroupConflicts <- unlist(sapply(c(groupCols,
                                                           groupSpecificCols),
                                                         grep,
                                                         cnames ))
          
          names(internalValues$GroupConflicts) <- cnames[internalValues$GroupConflicts]
          
          
          # columns with __XIC do not represent a conflict
          noConflict <- grep("__XIC", cnames[internalValues$GroupConflicts])
          if(length(noConflict) >0){
            internalValues$GroupConflicts <- internalValues$GroupConflicts[-noConflict]
          }
          
          
          if(length(internalValues$GroupConflicts) > 0 ){
            showModal(
              modalDialog(
                p(strong("There are already results from a grouped analysis in the table.")),
                p("It is recommended to remove the following columns from the column to avoid incorrect Group analysis information:"),
                hr(),
                selectizeInput(ns("selectDelete"), "Columns to be deleted:",
                               choices = as.list(internalValues$GroupConflicts),
                               selected = internalValues$GroupConflicts,
                               multiple = T,
                               options = list(maxOptions = 10000)),
                hr(),
                p("Do you want to delete these columns from the table?"),
                checkboxInput(ns('deleteCheck'), 'Delete these columns', value = T),
                title = "Warning",
                easyClose = F,
                footer = actionButton(ns("modalOk"), "Ok")
              ))
            
          }
        }
        
        FeatureTable(values) <- updateFTgrouping(FeatureTable(values),
                                                                                       GroupingTable$liveView)
      }
      else{
        showModal(
          modalDialog(
            p(strong("There is a problem with the Column names you supplied.")),
            hr(),
            if(any(!GroupingTable$liveView$Column %in% cnames)){
              p("These Columns do not exist in the Feature Table:",
                strong(paste(unique(GroupingTable$liveView$Column[!GroupingTable$liveView$Column %in% cnames]), collapse = ", ")))
            }else{p("")},
            if(any(duplicated(GroupingTable$liveView$Column))){
              p("These Columns are listed multiple times in the Grouping Table:",
                strong(paste(unique(GroupingTable$liveView$Column[duplicated(GroupingTable$liveView$Column)]), collapse = ", ")))
            }else{p("")},
            
            title = "Error",
            easyClose = T,
            footer = modalButton("Cancel")
          ))
        
        
        
      }
    }
  })
  
  observeEvent(input$removeGroups,{
    
    cnames <- colnames(FeatureTable(values)$df)
    
    groupSpecificCols <- c("topgroup", "maxfold", "maxfoldover2", "best_minFold", "best_minFoldMean")
    
    if(length(FeatureTable(values)$anagrouptable$Group) > 0){
      groupCols <- paste0(unique(c(
        FeatureTable(values)$anagrouptable$Group)),
        "__")}
    else{
      groupCols <- NULL
    }
    
    internalValues$GroupConflicts <- unlist(sapply(c(groupCols,
                                                     groupSpecificCols),
                                                   grep,
                                                   cnames ))
    
    names(internalValues$GroupConflicts) <- cnames[internalValues$GroupConflicts]
    
    
    # columns with __XIC do not represent a conflict
    noConflict <- grep("__XIC", cnames[internalValues$GroupConflicts])
    if(length(noConflict) >0){
      internalValues$GroupConflicts <- internalValues$GroupConflicts[-noConflict]
    }
    
    
    if(length(internalValues$GroupConflicts) > 0 ){
      showModal(
        modalDialog(
          p(strong("There are already results from a grouped analysis in the table.")),
          p("It is recommended to remove the following columns from the column to avoid incorrect Group analysis information:"),
          hr(),
          selectizeInput(ns("selectDelete"), "Columns to be deleted:",
                         choices = as.list(internalValues$GroupConflicts),
                         selected = internalValues$GroupConflicts,
                         multiple = T,
                         options = list(maxOptions = 10000)),
          hr(),
          p("Do you want to delete these columns from the table?"),
          checkboxInput(ns('deleteCheck'), 'Delete these columns', value = T),
          title = "Warning",
          easyClose = F,
          footer = actionButton(ns("modalOk"), "Ok")
        ))
      
    }
    
    
    FeatureTable(values) <- updateFTgrouping(FeatureTable(values),
                                                                                   NULL)
    GroupingTable$df <- NULL
    GroupingTable$update <- !GroupingTable$update
    
    showNotification(paste("Removed all Grouping information - select Columns to generate new grouping information"), duration = 15, type = "warning")
    
    
  })
  
  observeEvent(input$modalOk,{
    if(input$deleteCheck){
      FeatureTable(values)$df <- FeatureTable(values)$df[,-as.integer(input$selectDelete)]
    }
    removeModal()
  })
  
  internalValues <- reactiveValues(inputTable = NULL,
                                   colrange = NULL, #columns in tablestuff$tablecut containing intensity values of interest
                                   anagroupraw = NULL, #columnnames in tablestuff$tablecut containing intensity values of interest with their respective analysis group (dataframe)
                                   tablename = NULL,
                                   #Preview = Preview,
                                   GroupingTable = GroupingTable
                                   
  )
  
#  return(internalValues)
}

#' @describeIn ChangeFTGroupingModule UI elements for ChangeFTGroupingModule
#' @export 
ChangeFTGroupingModuleUI <- function(id){
  ns <- NS(id)
  fluidPage(
    fluidRow(
      shinydashboard::box(title = "Group intensity columns",
                          width = 3,
                          height = "415px",
                          fluidPage(
                            
                            fluidRow(
                              
                              column(6,
                                     div(class = "centerContainer",
                                         SaveTableModuleUI(ns("saveGrouping")))),
                              column(6,
                                     div(class = "centerContainer",
                                         LoadTableModuleUI(ns("tableLoader"))))
                            ),
                            fluidRow(
                              div(class = "centerContainer",
                                  simpleTableModuleUI(ns('groupingTable'))))
                          ),
                          footer =  div(class = "bottomHolder", fluidPage(
                            fluidRow(
                              column(6,
                                     div(title = "Remove all Grouping information",
                                         actionButton(ns("removeGroups"),"Remove Grouping"))),
                              column(6,
                                     div(title = "Use this grouping information for the active Feature Table",
                                         actionButton(ns("updateGroups"),"Update Grouping")))
                            )
                          )
                          )
      )
      ,
      shinydashboard::box(title = "Feature table preview",
                          width = 9,
                          height = "415px",
                          
                          fluidPage(
                            fluidRow(div(style = "height:34px;")),
                            
                            fluidRow(              
                              simpleTableModuleUI(ns('preview'))
                              
                            )),
                          
                          footer = div(class = "bottomHolder", fluidPage(
                            fluidRow(
                              div(title = "The selected columns should contain all intensity columns of interest!",
                                  actionButton(ns("intcols"),"Select Columns")
                              )
                            )
                          )
                          )
      )
    )
    
  )
}