#' LoadMSDataModule
#' 
#' 
#' Module for loading MS data into Metaboseek
#' 
#' @inherit MseekModules
#' 
#' @return Nothing, but modifies \code{\link{values}}
#' 
#' @describeIn LoadMSDataModule server logic
#' 
#' @export 
LoadMSDataModule <- function(input,output, session,
                                      values = reactiveValues(projectData = NULL,
                                                              featureTables = NULL,
                                                              MSData = NULL,
                                                              GlobalOpts = NULL)
){
  
  ns <- NS(session$ns(NULL))
  
  
  internalValues <- reactiveValues(msLoadTrigger = F)
  
  FileLoader <- callModule(FilePathModule, "loadfiles",
                           filepaths = reactive({GlobalOpts(values)$filePaths}),
                           label = "Load files", description= "Select MS data files (only compatible files are visible)",
                           displayFolder = T,
                           selectFile = T,
                           pattern = GlobalOpts(values)$filePattern)
  
  FolderLoader <- callModule(FilePathModule, "loadfolder",
                           filepaths = reactive({GlobalOpts(values)$filePaths}),
                           label = "Load an entire folder", description= "Select a folder with MS data files",
                           displayFolder = T,
                           selectFile = F,
                           pattern = "")
  
  observeEvent(input$loadMSDButton,{
    
    showModal(modalDialog(
      fluidPage(
        fluidRow(
          h4("Supported File Formats: .mzXML, .mzML, .cdf, .nc, .mzData"),
          strong("Note: Only centroided data supported.")
        ),
        fluidRow(
          column(6,
                 FilePathModuleUI(ns("loadfiles"))),
          column(6,
                 FilePathModuleUI(ns("loadfolder")))
      )
      ),
      title = "Load MS data",
      easyClose = T,
      fade = F,
      size = "m",
      footer = fluidPage(
        
        fluidRow(
          column(6,
                 actionButton(ns("modalConf"), "Confirm selection")),
          column(6,
                 modalButton("Cancel"))
        )
        
      )
    ))
    
    
  })
  
  observeEvent(input$modalConf,{
    
    withProgress(message = 'Please wait!', detail = "Loading MS data", value = 0.8, {
      folderfiles <- if(length(FolderLoader$dir) > 0){list.files(FolderLoader$dir, pattern=.MseekOptions$filePattern, recursive = TRUE, full.names=T)}else{NULL}
      #print(folderfiles)
      newfiles <- unique(c(FileLoader$files$datapath, folderfiles))
     # print(newfiles)
      newfiles <- newfiles[which(!newfiles %in% MSData(values)$filelist)]
      MSrawData(values) <- c(MSrawData(values),loadRawM(newfiles, workers = GlobalOpts(values)$enabledCores))
      MSData(values)$filelist <- unique(c(MSData(values)$filelist, newfiles))
      
      if(length(MSData(values)$filelist)>0){
          
          if(is.null(MSData(values)$MSnExp) || (!is.null(MSData(values)$MSnExp) 
                                        && any(!MSData(values)$filelist %in% as.character(MSData(values)$MSnExp@phenoData@data$sampleNames)))){
            
            #will be overwritten every time there is a change in the filelist
            MSData(values)$MSnExp <- MSnbase::readMSData(MSData(values)$filelist, pdata = NULL, verbose = F,
                                                 centroided. = T,
                                                 smoothed. = NA, mode = "onDisk")
            
           
          }
        }
        

      if(is.null(MSLayouts(values))){
        temp_rawgrouptable <- data.frame(File = MSData(values)$filelist, 
                                         Group = rep("Group 1", length(MSData(values)$filelist)),
                                         Group2 = rep("Group 1", length(MSData(values)$filelist)),
                                         stringsAsFactors = F)
        MSLayouts(values)[["MS Files"]] <- constructRawLayout(temp_rawgrouptable, stem = "", msnExp = MSData(values)$MSnExp)
        MSData(values)$index = unique(c("MS Files",MSData(values)$index))
        activeMSLayout(values) = "MS Files"
      }else{
        msfNum <- length(grep("MS Files",names(MSLayouts(values))))
        temp_rawgrouptable <- data.frame(File = MSData(values)$filelist,
                                         Group = rep("Group 1", length(MSData(values)$filelist)),
                                         Group2 = rep("Group 1", length(MSData(values)$filelist)),
                                         stringsAsFactors = F)
        MSLayouts(values)[[paste0("MS Files ",msfNum+1)]] <- constructRawLayout(temp_rawgrouptable, stem = "", msnExp = MSData(values)$MSnExp)
        MSData(values)$index = unique(c(paste0("MS Files ",msfNum+1),MSData(values)$index))
        activeMSLayout(values) = paste0("MS Files ",msfNum+1)
        
      }
      
     removeModal()
    })
    
  })
  
  
}


#' @describeIn LoadMSDataModule UI elements
#' @export 
LoadMSDataModuleUI <- function(id){
  
  ns <- NS(id)
  
  actionButton(ns("loadMSDButton"), "Load MS data", icon = icon("folder-open", lib = "font-awesome"),
               width = "100%", style = 'height: 50px;')
  
}