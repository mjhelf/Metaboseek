#' MainPlotContainer
#' 
#' Module that contains most plotting devices in Metaboseek
#' 
#' @inherit MseekContainers
#' @describeIn MainPlotContainer server logic module, to be called with \link[shiny]{callModule}()
#' 
#' @export 
MainPlotContainer <- function(input,output, session,
                              values = reactiveValues(projectData = NULL,
                                                      featureTables = NULL,
                                                      MSData = NULL,
                                                      GlobalOpts = NULL)
                              ){
  
  ns <- NS(session$ns(NULL))
  
  
      callModule(RegroupMSDataModule, "regroupms",
                          values = reactiveValues(MSData = MSData(values),
                                                  projectData = projectData(values)))
  
  GroupedEICs <- callModule(GroupedEICModule, "groupedeics",
                            values = reactiveValues(projectData = projectData(values),
                                                    featureTables = featureTables(values),
                                                    MSData = MSData(values),
                                                    GlobalOpts = GlobalOpts(values))
  )
  
  
  #### Ratio Plot #####
  callModule(RatioPlotModule, "ratioplots", values)
  
  #### Quickplots #####
  callModule(QuickPlotsModule, "quickplots", values)
  
  
  #### MS2Browsewr #####
  MS2Browser <- callModule(MS2BrowserModule, 'MS2B', 
                           values = reactiveValues(featureTables = featureTables(values),
                                                   MSData = MSData(values),
                                                   GlobalOpts = GlobalOpts(values),
                                                   projectData = projectData(values)),
                           keys = reactive({GlobalOpts(values)$keyinput.keydown}))
  #### interactiveView #####
  MultiEICout <- callModule(MultiEICmodule,"MultiE", values)
  
  callModule(MultiSpecmodule,"Spec2", 
             values = reactiveValues(MSData = MSData(values),
                                     GlobalOpts = GlobalOpts(values)),
             reactives = reactive({
               
               controls <- MultiEICout$currentView$controls
               
               if(length(controls$marker$file) < 1 || is.na(controls$marker$file)){
                 return(NULL)
               }
               
               list(scantable = data.frame(file = controls$marker$file,
                                           scan = controls$marker$scan,
                                           stringsAsFactors = F),
                    type = "ms1",
                    k = 20,
                    xrange = if(length(controls$mz) < 1 || is.na(controls$mz)){NULL}
                    else{c(controls$mz-10, controls$mz+10)},
                    markermz = controls$mz)
             }),
             layout = reactive({list(ppm = GlobalOpts(values)$PPMwindow)}),
             static = list(title = "MS spectra")
  )
  
  callModule(PcaViewModule, "pcaviewfeatures",
                                values = reactiveValues(featureTables = featureTables(values))
  )
  
      callModule(VennDiagramModule, "venndiagrams", values = reactiveValues(featureTables = featureTables(values),
                                                                           GlobalOpts = GlobalOpts(values)))
  
  internalValues <- reactiveValues(GroupedEICs = GroupedEICs,
                                   MS2Browser = MS2Browser)

  return(internalValues)
  
}

#' @describeIn MainPlotContainer returns the \code{shiny} UI elements for the Main plot box ("Data viewer"), including the box
#' 
#' @export
MainPlotContainerUI <- function(id){
  ns <- NS(id)
  
  tabBox(title = "Data viewer",
         id = "EICplots", width = 12, side = "right", selected = "Grouped EICs",
         
         tabPanel("_"),
         tabPanel("Regroup MS data",
                  RegroupMSDataModuleUI(ns("regroupms"))
         ),
         tabPanel("Grouped EICs",
                  GroupedEICModuleUI(ns("groupedeics"))
         ),
         tabPanel("Ratio Plot",
                  RatioPlotModuleUI(ns("ratioplots"))
         ),
         tabPanel("Quickplots",
                  QuickPlotsModuleUI(ns("quickplots"))
         ),
         tabPanel("MS Browser",
                  fluidPage(
                    MultiEICmoduleUI(ns("MultiE")),
                    MultiSpecmoduleUI(ns("Spec2"))
                  )
         ),
         tabPanel("Venn Diagrams",
                  VennDiagramModuleUI(ns("venndiagrams"))
         ),
         tabPanel("PCA Viewer",
                  PcaViewModuleUI(ns("pcaviewfeatures"))
         ),
         tabPanel("MS2 Browser",
                 
                  MS2BrowserModuleUI(ns('MS2B'))
         )
         
  )
  
  
}