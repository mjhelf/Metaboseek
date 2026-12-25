#' SpecModule2
#' 
#' Module for interactive mass spectrum view
#' 
#' @inherit MseekModules
#' 
#' @describeIn SpecModule2 Server module, to be called with \link[shiny]{callModule}()
#' 
#' @param reactives \code{reactive({})} list that specifies which spectrum to 
#' show, see \code{details}. If NULL, nothing will be shown.
#' @param layout \code{reactive({})} list with layout options, see \code{details}
#' 
#' @details 
#' \subsection{reactives}{
#' Can either be a list with entries \code{scantable} and \code{type}, 
#' specifying which scans to load from \code{MSData}, OR
#' a list with entries \code{spectrum} and \code{specinfo}. 
#' 
#' \describe{
#' \item{scantable}{data.frame with columns \code{file} and \code{scan}. If there 
#' are multiple scans, the merged spectrum will be shown.}
#' \item{type}{what the scan numbers represent: "ms1" or "ms2" (default) for
#'  the index of an MS1 or MS2 scan, or "acquisition" for acquisition numbers}
#' \item{spectrum}{matrix or data.frame with columns \code{mz} and \code{intensity}}
#' \item{specinfo}{data.frame as returned by \code{\link{getScanInfo}()}}
#' \item{xrange}{initial m/z range, by default the entire spectrum}
#' \item{markermz}{place the marker on the peak closest to this m/z value
#'  (see \code{ppm} in \code{layout})}
#' \item{labels}{peak labels, see \code{\link{specplot2}()}. When used with a 
#' \code{scantable}, only labels with an m/z value matching a peak in the spectrum are shown, 
#' at the height of that peak.}
#' }
#' All other elements will be passed on to \code{\link{specplot2}()}
#' }
#' \subsection{layout}{
#' Any of the layout options for \code{\link{SpecplotWidget}()}. By default,
#'  \code{active} is TRUE and \code{height} is 450.
#' }
#' 
#' @return a \code{reactivevalues} object with the elements returned 
#' by \code{\link{SpecplotWidget}()}, and \code{specinfo} for the current spectrum 
#' 
#' @examples 
#' \dontrun{
#' library(shiny)
#'
#' ui <- SpecModule2UI("examplemodule")
#' 
#' server <- function(input, output) {
#'     MseekMinimalServer(diagnostics = F, data = F, tables = F)
#'     
#'     ExampleModule <- callModule(SpecModule2, "examplemodule", values,
#'                                 reactives = reactive({
#'                                     list(spectrum = data.frame(mz = c(100,200,250,300,400),
#'                                                                intensity = c(1000,2000,3000,1000,3000)))
#'                                     
#'                                 }))
#' }
#' 
#' # Create Shiny app ----
#' shinyApp(ui, server)
#' }
#' 
#' @importFrom xcms getMsnScan
#' @importFrom xcms getScan
#' @importFrom MassTools mergeMS calcMF
#' @export 
SpecModule2 <- function(input,output, session,
                        values,
                        reactives = reactive({
                            list(scantable = NULL,
                                 type = "ms2",
                                 spectrum = NULL,
                                 specinfo = NULL,
                                 xrange = NULL,
                                 markermz = NULL)
                            
                        }),
                        layout = reactive({list()})
){
    
    ns <- NS(session$ns(NULL))
    internalValues <- reactiveValues(plotInitArgs = NULL,
                                     specinfo = NULL,
                                     
                                     #these will be synchronized with the SpecplotWidget
                                     plotArgs = NULL,
                                     zoom = NULL,
                                     marker = NULL, #selected peak with $mz and $intensity
                                     hover = NULL, #peak hovered over with $mz and $intensity
                                     data = NULL)
    
    lastFeed <- NULL
    
    fullLayout <- reactive({
        modifyList(list(active = T,
                        height = 450,
                        ppm = 5,
                        selectCallback = T,
                        tooltip = scanSummary(internalValues$specinfo)),
                   layout())
    })
    
    observe({
        #spectra will only be loaded when they are visible
        req(isOutputVisible(session, ns("specAll")))
        
        feed <- if(isTRUE(fullLayout()$active)){reactives()}else{NULL}
        msdata <- MSrawData(values)
        
        isolate({
            
            feed_new <- list(feed, names(msdata))
            
            if(!identical(feed_new, lastFeed)){
                
                lastFeed <<- feed_new
                
                spec <- loadSpectrum(feed, msdata, MSData(values)$MSnExp)
                
                internalValues$specinfo <- spec$specinfo
                internalValues$plotInitArgs <- spec$plotArgs
            }
        })
    }, priority = 30)
    
    
    # output$predicitonSelectors <- renderUI({
    #   
    #   tagList(
    #     checkboxInput(ns("predictselection"),"predict MF for selection", value = F)
    #   )
    # })
    # 
    # 
    output$specinfo <- renderUI({
        if(!is.null(internalValues$plotInitArgs)
           && (!is.null(Mspec$marker)
               ||!is.null(Mspec$hover)
           )){
            
            if(length(Mspec$marker$mz) != 0
               && elementButton$state == "on"){
                
                
                
                
                mfmark <-  calcMF(as.numeric(Mspec$marker$mz[1]), 
                                  summarize = T,  
                                  top = 3,
                                  z = GlobalOpts(values)$mzquery.mzcharge,
                                  ppm =  GlobalOpts(values)$mzquery.mzppm,
                                  elements = GlobalOpts(values)$mzquery.InitializedElements,
                                  BPPARAM = NULL,#bpparam(),
                                  Filters = list(DBErange = c(GlobalOpts(values)$mzquery.minUnsat,GlobalOpts(values)$mzquery.maxUnsat),
                                                 minElements = GlobalOpts(values)$mzquery.minElements,
                                                 maxElements = GlobalOpts(values)$mzquery.maxElements,
                                                 parity = if(GlobalOpts(values)$mzquery.parity == "either"){NULL}else{GlobalOpts(values)$mzquery.parity},
                                                 maxCounts = GlobalOpts(values)$mzquery.maxcounts,
                                                 SENIOR3 = if(GlobalOpts(values)$mzquery.valencefilter){0}else{NULL},
                                                 HCratio = GlobalOpts(values)$mzquery.hcratio,
                                                 moreRatios = GlobalOpts(values)$mzquery.moreratios,
                                                 elementHeuristic = GlobalOpts(values)$mzquery.elementheuristic))
            }else{
                mfmark <- ""
            }
            
            if(length(Mspec$hover$mz) !=0 
               && length(Mspec$marker$mz) != 0
               && elementButton$state == "on"){
                mfdist <- calcMF(abs(as.numeric(Mspec$hover$mz[1]) - as.numeric(Mspec$marker$mz[1])), 
                                 summarize = T,  
                                 top = 3,
                                 z = 0,
                                 moreRatios = FALSE,
                                 HCratio = FALSE,
                                 elementHeuristic = FALSE,
                                 SeniorRule = FALSE,
                                 ppm =  GlobalOpts(values)$mzquery.mzppm,
                                 elements = GlobalOpts(values)$mzquery.InitializedElements,
                                 BPPARAM = NULL,#bpparam(),
                                 Filters = list(DBErange = c(GlobalOpts(values)$mzquery.minUnsat,GlobalOpts(values)$mzquery.maxUnsat),
                                                minElements = "C0",
                                                maxElements = "C999",
                                                parity = NULL,
                                                maxCounts = GlobalOpts(values)$mzquery.maxcounts,
                                                SENIOR3 = if(GlobalOpts(values)$mzquery.valencefilter){0}else{NULL},
                                                HCratio = GlobalOpts(values)$mzquery.hcratio,
                                                moreRatios = GlobalOpts(values)$mzquery.moreratios,
                                                elementHeuristic = GlobalOpts(values)$mzquery.elementheuristic))
            }else{
             mfdist <- ""   
            }
            
            
            fluidRow(
                p(paste0("Marker on: ", round(as.numeric(Mspec$marker$mz[1]), 5),"[",mfmark,"]",
                         ", Cursor on: ", round(as.numeric(Mspec$hover$mz[1]),5),
                         if(length(Mspec$hover$mz) !=0 && length(Mspec$marker$mz) != 0){
                             paste0(" (",
                                    if(as.numeric(Mspec$hover$mz[1]) > as.numeric(Mspec$marker$mz[1])){"+"}else{""},
                                    round(as.numeric(Mspec$hover$mz[1]) - as.numeric(Mspec$marker$mz[1]),5), ")[", mfdist, "]")}else{""}))
                
            )
            
        }
        
        
    })
    
    output$buttons <- renderUI({
        
        div(class = "column",
            div(title = "Save as pdf",
            mDownloadButton(ns('pdfButton'), "", icon = icon("file-pdf"))),
            #div(title = "Save as text file",
            mDownloadButton(ns('peaklistButton'), "", icon = icon("list-alt"),
                            title = "Save as text file"),
            #),
        SwitchButtonUI(ns("tbutton"))
        )
    })
    
    
    output$specAll <- renderUI({
        if(!is.null(internalValues$plotInitArgs)){
            
            div(class = "flex-container",
                style = "display: flex; flex-direction: row",
                div(#class = "column",
                    #style = "width:55px;float:left",
                             htmlOutput(ns("buttons"))),
                div(#class = "column",
                    style = "width:100%",
                    SpecplotWidgetUI(ns("specp")),
                             htmlOutput(ns("specinfo")))
                            )
            
        }
    })
    
    elementButton <- callModule(SwitchButton,"tbutton",
                                states = list(off = list(label = "",
                                                         icon = icon("react"),
                                                         title = "Click to turn Elemental composition calculation ON"),
                                              on = list(label = "",
                                                        title = "Click to turn Elemental composition calculation OFF",
                                                        icon = icon("react"),
                                                        style = "background-color: #1BBF1E;")),
                                type = "actionButton")
    
    
    Mspec <- callModule(SpecplotWidget, "specp",
                        reactives = reactive({internalValues$plotInitArgs}),
                        
                        layout = fullLayout,
                        keys = reactive({GlobalOpts(values)$keyinput.keydown}))
    
    
    
    
    observe({
        for(i in c("plotArgs", "zoom", "marker", "hover", "data")){
            internalValues[[i]] <- Mspec[[i]]
        }
    }, priority = 5)
    
    observeEvent(Mspec$marker$mz,{
        
        if(length(Mspec$marker$mz) && is.numeric(Mspec$marker$mz)){
            
            GlobalOpts(values)$mzquery.SpectrumMz <- Mspec$marker$mz[1]
            
        }
        
    })
    
    
    
    output$pdfButton <- downloadHandler(filename= function(){
        return(paste0(spectrumFilename(internalValues$specinfo),".pdf"))}, 
        content = function(file){
            
            pdf(file,
                14,6
            )
            
            if(!is.null(Mspec$plotArgs)){
                do.call(specplot2,Mspec$plotArgs)
            }
            
            dev.off()
            
        },
        contentType = "application/pdf")
    
    output$peaklistButton <- downloadHandler(filename= function(){
        return(paste0(spectrumFilename(internalValues$specinfo),".tsv"))}, 
        content = function(file){
            if(!is.null(Mspec$plotArgs) && !is.null(Mspec$plotArgs$spectrum)){
                data.table::fwrite(data.frame(mz = Mspec$plotArgs$spectrum[,1],
                                              intensity = Mspec$plotArgs$spectrum[,2]),
                                   file, sep = "\t")
            }else{
                data.table::fwrite(data.frame(mz = 0,
                                              intensity = 0),
                                   file, sep = "\t")
            }
        },
        contentType = "text/tab-separated-values")
    
    return(internalValues)
}


#' @describeIn SpecModule2 UI function for SpecModule2
#' @export
SpecModule2UI <- function(id){
    ns <- NS(id)
    
    htmlOutput(ns("specAll"))
    
    
}


#' isOutputVisible
#' 
#' Check if an output is currently visible in the browser. 
#' Outputs which have not been reported as hidden are assumed to be visible.
#' 
#' @param session a shiny session
#' @param id the full (namespaced) id of the output
#' 
#' @return TRUE or FALSE
#' @noRd
isOutputVisible <- function(session, id){
    !isTRUE(session$clientData[[paste0("output_", id, "_hidden")]])
}


#' loadSpectrum
#' 
#' Get the spectrum and metadata defined by the \code{reactives} of \code{\link{SpecModule2}()}
#' 
#' @param feed list, see \code{reactives} in \code{\link{SpecModule2}()}
#' @param msdata named list of xcmsRaw objects
#' @param MSnExp OnDiskMSnExp object with the same files as msdata, optional
#' 
#' @return a list with items \code{plotArgs} and \code{specinfo}, or NULL if there is no spectrum
#' @noRd
loadSpectrum <- function(feed, msdata, MSnExp = NULL){
    
    plotArgs <- feed[!names(feed) %in% c("specinfo", "scantable", "type", "spectra")]
    
    if(!is.null(feed$spectrum)){
        
        specinfo <- feed$specinfo
        
    }else if(!is.null(feed$scantable) && nrow(feed$scantable) > 0 && !is.null(msdata)){
        
        type <- if(is.null(feed$type)){"ms2"}else{feed$type}
        
        scans <- getRawScans(feed$scantable, msdata, type)
        
        if(!length(scans$spectra)){return(NULL)}
        
        #a single scan is shown as recorded
        plotArgs$spectrum <- if(length(scans$spectra) == 1){scans$spectra[[1]]}else{mergeMS(scans$spectra)}
        
        #getScanInfo has more information, but the MSnExp object is not always available
        specinfo <- tryCatch({
            getScanInfo(basename(as.character(feed$scantable$file)), 
                        feed$scantable$scan, MSnExp, type = type)},
            error = function(e){NULL},
            warning = function(w){NULL})
        
        if(is.null(specinfo) || nrow(specinfo) != nrow(feed$scantable)){
            specinfo <- scans$specinfo
        }
        
        #labels may not have intensity values on the same scale as the spectrum
        if(!is.null(plotArgs$labels)){
            mzmatch <- match(round(plotArgs$labels[,1],5), round(plotArgs$spectrum[,1],5))
            plotArgs$labels <- plotArgs$labels[!is.na(mzmatch),, drop = F]
            plotArgs$labels[,2] <- unname(plotArgs$spectrum[na.omit(mzmatch),2])
        }
        
    }else{
        return(NULL)
    }
    
    if(is.null(plotArgs$fileName) && !is.null(specinfo)){
        plotArgs$fileName <- parseTitle(specinfo)
    }
    
    return(list(plotArgs = plotArgs,
                specinfo = specinfo))
}


#' getRawScans
#' 
#' Get scans and their metadata from xcmsRaw objects. Scans that cannot be found are ignored.
#' 
#' @inheritParams loadSpectrum
#' @param scantable data.frame with columns \code{file} and \code{scan}
#' @param type "ms1", "ms2" or "acquisition", see \code{\link{getScanInfo}()}
#' 
#' @return a list with items \code{spectra} (list of matrices) and \code{specinfo}, 
#' with a selection of the columns returned by \code{\link{getScanInfo}()}
#' @noRd
getRawScans <- function(scantable, msdata, type = "ms2"){
    
    scans <- lapply(seq(nrow(scantable)), function(i){
        
        tryCatch({
            
            filename <- basename(as.character(scantable$file[i]))
            rawfile <- msdata[[match(filename, basename(names(msdata)))]]
            scan <- scantable$scan[i]
            level <- type
            
            if(type == "acquisition"){
                level <- if(scan %in% rawfile@msnAcquisitionNum){"ms2"}else{"ms1"}
                scan <- match(scan, if(level == "ms2"){rawfile@msnAcquisitionNum}else{rawfile@acquisitionNum})
            }
            
            if(level == "ms2"){
                list(spectrum = getMsnScan(rawfile, scan),
                     specinfo = data.frame(acquisitionNum = rawfile@msnAcquisitionNum[scan],
                                           msLevel = rawfile@msnLevel[scan],
                                           retentionTime = rawfile@msnRt[scan],
                                           precursorMZ = rawfile@msnPrecursorMz[scan],
                                           filename = filename,
                                           stringsAsFactors = F))
            }else{
                list(spectrum = getScan(rawfile, scan),
                     specinfo = data.frame(acquisitionNum = rawfile@acquisitionNum[scan],
                                           msLevel = 1,
                                           retentionTime = rawfile@scantime[scan],
                                           precursorMZ = 0,
                                           filename = filename,
                                           stringsAsFactors = F))
            }
        },
        error = function(e){NULL})
    })
    
    scans <- scans[!sapply(scans, is.null)]
    
    return(list(spectra = lapply(scans, "[[", "spectrum"),
                specinfo = do.call(rbind, lapply(scans, "[[", "specinfo"))))
}


#' scanSummary
#' 
#' List all scans that make up a spectrum
#' 
#' @param specinfo data.frame as returned by \code{\link{getScanInfo}()}
#' 
#' @return character(1), e.g. "Scans: file1.mzXML#1/5, file2.mzXML#3", or NULL if there are no scans
#' @noRd
scanSummary <- function(specinfo){
    
    if(is.null(specinfo) || nrow(specinfo) == 0){return(NULL)}
    
    scans <- split(specinfo$acquisitionNum, basename(as.character(specinfo$filename)))
    
    paste("Scans:", paste0(names(scans), "#", sapply(scans, paste, collapse = "/"), collapse = ", "))
}


#' spectrumFilename
#' 
#' Suggest a file name (without extension) to export a spectrum
#' 
#' @inheritParams scanSummary
#' 
#' @return character(1)
#' @noRd
spectrumFilename <- function(specinfo){
    
    if(is.null(specinfo) || nrow(specinfo) == 0){return("spectrum")}
    if(nrow(specinfo) > 1){return("averagedSpectra")}
    
    paste0(basename(as.character(specinfo$filename)), "_", specinfo$acquisitionNum)
}
