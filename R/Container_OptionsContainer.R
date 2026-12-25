#' OptionsContainer
#' 
#' Container for modules in the Metaboseek Options box
#' 
#' @return The server module for this container returns nothing
#' 
#' @inherit MseekContainers
#' @describeIn OptionsContainer server logic module, to be called with \link[shiny]{callModule}()
#' 
#' @export 
OptionsContainer <- function(input,output, session,
                            values = reactiveValues(projectData = NULL,
                                                    featureTables = NULL,
                                                    MSData = NULL,
                                                    GlobalOpts = NULL,
                                                    MainTable = NULL)
){
  ns <- NS(session$ns(NULL))
  
  
  
  
  callModule(MzqueryModule,"mzquery",
             values = reactiveValues(featureTables = featureTables(values),
                                     GlobalOpts = GlobalOpts(values),
                                     MainTable = MainTable(values)),
             reactives = reactive({list(mz = list("feature table" = if(is.null(selectedRows(values))){NULL}else{MainTable(values)$liveView[selectedRows(values)[1],"mz"]},
                                                  "spectrum" = GlobalOpts(values)$mzquery.SpectrumMz))})
  )
  
  MassShifts <- callModule(MassShiftsModule, "massshifts",
                                 values = reactiveValues(MSData = MSData(values))
  )
  
  callModule(RtCorrViewModule, "rtcorrviewer",
                             values = reactiveValues(MSData = MSData(values),
                                                     GlobalOpts = GlobalOpts(values))
  )
  
  
  callModule(EICOptionsModule, "eicopts", values = reactiveValues(GlobalOpts = GlobalOpts(values)))
  
  callModule(SiriusOptionsModule, "siriusopts", values = reactiveValues(GlobalOpts = GlobalOpts(values)))
  
}

#' @describeIn OptionsContainer returns the \code{shiny} UI elements for the Metaboseek options box, including the surrounding box
#' 
#' @export
OptionsContainerUI <- function(id){
  ns <- NS(id)
 
  tabBox(title = "Options",
         id = "PlotOpts", width = 12, side = "right", selected = "_",
         
         tabPanel("_"),
         # 
         # tabPanel("Load Data",
         #          LoadDataModuleUI(ns("maindataload"))
         # ),
         tabPanel("EIC options",
                  EICOptionsModuleUI(ns("eicopts"))
         ),
         
         tabPanel("Mass shifts",
                  MassShiftsModuleUI(ns("massshifts"))
         ),
         
         tabPanel("RT correction",
                  RtCorrViewModuleUI(ns("rtcorrviewer"))
                  ),
         
         tabPanel("Molecular formula prediction",
                  MzqueryModuleUI(ns("mzquery"))
         ),
         tabPanel("Sirius options",
                  SiriusOptionsModuleUI(ns("siriusopts"))
         )
         
         )
  
  
  
}