#' ColumnSelModule
#' 
#' server module for selection of columns to show in main Table
#' 
#' @inherit MseekModules
#' 
#' @import shiny
#' 
#' @describeIn ColumnSelModule server logic for ColumnSelModule
#' @export 
ColumnSelModule <- function(input, output, session,
                            values){
    ns <- NS(session$ns(NULL))
    
    
    internalValues <- reactiveValues(selectedGroup = NULL,
                                     gPropsSelected = NULL,
                                     sPropsSelected = NULL,
                                     intensitiesSelected = NULL,
                                     othersSelected = NULL,
                                     rtMin = F
    )
    
    observeEvent(c(#activeFT(values),
        colnames(FeatureTable(values)$df)
    ),{
        
        if( !identical(internalValues$colnames, colnames(FeatureTable(values)$df))){
            
            
            if(!is.null(FeatureTable(values)$gNames) 
               && (is.null(internalValues$selectedGroup)
                   || !internalValues$selectedGroup %in% FeatureTable(values)$gNames)){
                internalValues$selectedGroup <- FeatureTable(values)$gNames[1]
            }
            
            
            internalValues$colnames <- colnames(FeatureTable(values)$df)
            
            featureTables(values) <- featureTables(values)
            if(!is.null(internalValues$selectedGroup)){
                
                internalValues$gPropsSelected <- FeatureTable(values)$gProps[[internalValues$selectedGroup]]
                
                internalValues$sPropsSelected <- FeatureTable(values)$sProps[[internalValues$selectedGroup]]
                internalValues$intensitiesSelected <- FeatureTable(values)$anagroupnames[[internalValues$selectedGroup]]
            }
        }
        
        
        
        internalValues$othersSelected <- unique(c(internalValues$colnames[internalValues$colnames %in% internalValues$othersSelected],
                                                  FeatureTable(values)$summaryStats))
        
    })
    
    ###Column Selection
    
    output$mainSelGroup <- renderUI({
        tagList(fluidRow(
            checkboxInput(ns("rtMin"), "Show RT in minutes", value = internalValues$rtMin)),
            fluidRow(
                selectizeInput(ns('mainSelGroup'), 'Group of interest',
                               choices = FeatureTable(values)$gNames,
                               selected = internalValues$selectedGroup,
                               multiple = F,
                               width = '100%',
                               options = list(maxOptions = 10000))
            ))
    })
    
    output$mainSelgProps <- renderUI({selectizeInput(ns('mainSelgProps'), 'Group properties', 
                                                     choices = FeatureTable(values)$gProps,
                                                     selected = internalValues$gPropsSelected,
                                                     multiple = T,
                                                     width = '100%',
                                                     options = list(maxOptions = 10000))
    })
    
    observeEvent(c(input$mainSelgProps),
                 {internalValues$gPropsSelected <- input$mainSelgProps })
    
    observeEvent(c(input$rtMin),
                 {
                     if(input$rtMin){
                         FeatureTable(values)$core <- c("mz","rt_minutes","comments","rt")
                     }else{
                         FeatureTable(values)$core <- c("mz","rt","comments")
                     }
                     internalValues$rtMin <- input$rtMin
                 })
    
    
    output$mainSelsProps <- renderUI({
        #print(FeatureTable(values)$sProps)
        selectizeInput(ns('mainSelsProps'), 'Sample properties', 
                                                     choices = FeatureTable(values)$sProps,
                                                     selected = internalValues$sPropsSelected,
                                                     multiple = T,
                                                     width = '100%',
                       options = list(maxOptions = 10000))})
    
    observeEvent(c(input$mainSelsProps),
                 {internalValues$sPropsSelected <- input$mainSelsProps })
    
    output$mainSelIntensities <- renderUI({
        
        
        # intShowAs <- lapply(FeatureTable(values)$anagroupnames, as.list)
        # singlegroups <- which(lengths(intShowAs) == 1)
        # for (i in singlegroups){
        #     names(intShowAs[[i]]) <- intShowAs[[i]]
        # }
        # 
        # 
        # intNormShowAs <- lapply(FeatureTable(values)$anagroupnames_norm, as.list)
        # singlegroups <- which(sapply(intNormShowAs,length) == 1)
        # for (i in singlegroups){
        #     names(intNormShowAs[[i]]) <- intNormShowAs[[i]]
        # }
        
        
        # print(list(Intensities = intShowAs,
        #            "Normalized Intensities" = intNormShowAs))
        
        selectizeInput(ns('mainSelIntensities'), 'Sample intensities', 
                       choices = c(FeatureTable(values)$anagroupnames, FeatureTable(values)$anagroupnames_norm),
                           # list(Intensities = intShowAs,
                           #            "Normalized Intensities" = intNormShowAs),
                       selected = internalValues$intensitiesSelected,
                       multiple = T,
                       width = '100%',
                       options = list(maxOptions = 10000))})
    
    observeEvent(c(input$mainSelIntensities),
                 {internalValues$intensitiesSelected <- input$mainSelIntensities })
    
    
    output$mainSelOthers <- renderUI({
        baseStats <- FeatureTable(values)$summaryStats
        names(baseStats) <- FeatureTable(values)$summaryStats
        Others <- FeatureTable(values)$others
        names(Others) <- FeatureTable(values)$others
        
        
        selectizeInput(ns('mainSelOthers'), 'other columns', 
                       choices = list("Basic Stats" = baseStats,
                                      "Others" = Others),
                       selected =  internalValues$othersSelected, 
                       multiple = T,
                       width = '100%',
                       options = list(maxOptions = 10000)
        )})
    
    
    observeEvent(c(internalValues$gPropsSelected,
                   internalValues$sPropsSelected,
                   internalValues$intensitiesSelected,
                   internalValues$othersSelected,
                   internalValues$rtMin),{
                       
                       updateFT(values)
                       
                       featureTables(values)$selectedCols <- unique(unname(c(FeatureTable(values)$core,
                                                                            FeatureTable(values)$comments,
                                                                            internalValues$gPropsSelected,
                                                                            internalValues$sPropsSelected,
                                                                            internalValues$intensitiesSelected,
                                                                            internalValues$othersSelected
                       )))
                   })
    
    observeEvent(c(input$mainSelGroup),
                 {
                     if(!is.null(input$mainSelGroup)){
                         internalValues$selectedGroup <- input$mainSelGroup
                     }
                     internalValues$gPropsSelected <- FeatureTable(values)$gProps[[internalValues$selectedGroup]]
                     internalValues$sPropsSelected <- FeatureTable(values)$sProps[[internalValues$selectedGroup]]
                     internalValues$intensitiesSelected <- FeatureTable(values)$anagroupnames[[internalValues$selectedGroup]]})
    
    observeEvent(c(input$mainSelOthers),
                 {internalValues$othersSelected <- input$mainSelOthers })
    
    return(internalValues)
    
}


#' @describeIn ColumnSelModule UI elements for ColumnSelModule
#' @export 
ColumnSelModuleUI <-  function(id){
    ns <- NS(id)
    
    fluidPage(
        htmlOutput(ns('selnormdata')),
        htmlOutput(ns('mainSelGroup')),
        htmlOutput(ns('mainSelgProps')),
        htmlOutput(ns('mainSelsProps')),
        htmlOutput(ns('mainSelIntensities')),
        htmlOutput(ns('mainSelOthers'))
    )
    
}