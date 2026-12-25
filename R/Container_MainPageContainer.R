#' MainPageContainer
#' 
#' Container for modules in the Metaboseek main page
#' 
#' 
#' @inherit MseekContainers
#' @describeIn MainPageContainer server logic module, to be called with \link[shiny]{callModule}()
#' 
#' @export 
MainPageContainer <- function(input,output, session,
                              values = reactiveValues(projectData = NULL,
                                                      featureTables = NULL,
                                                      MSData = NULL,
                                                      GlobalOpts = NULL)){
    
    ns <- NS(session$ns(NULL))
    
    
    callModule(MainPlotContainer, "mainplotbox",
                              values = reactiveValues(projectData = projectData(values),
                                                      featureTables = featureTables(values),
                                                      MSData = MSData(values),
                                                      GlobalOpts = GlobalOpts(values)))
    
    callModule(OptionsContainer, "optionsbox",
               values = reactiveValues(projectData = projectData(values),
                                       featureTables = featureTables(values),
                                       MSData = MSData(values),
                                       GlobalOpts = GlobalOpts(values)))
    
    callModule(FeatureTableContainer, "maintabbox",
               values = reactiveValues(featureTables = featureTables(values),
                                       MSData = MSData(values),
                                       GlobalOpts = GlobalOpts(values),
                                       projectData = projectData(values)))
    
    
    callModule(FilterContainer, "filtersort", values)
    
    
}


#' @describeIn MainPageContainer returns the \code{shiny} UI elements for the Metaboseek main page
#' 
#' @export
MainPageContainerUI <- function(id){
  ns <- NS(id)
  
  fluidPage(
    fluidRow(
      OptionsContainerUI(ns("optionsbox"))
    ),
    fluidRow(
      MainPlotContainerUI(ns("mainplotbox"))
    ),
    fluidRow(
      FeatureTableContainerUI(ns("maintabbox"))),
    fluidRow(
      FilterContainerUI(ns("filtersort"))
    )
  )
  
}