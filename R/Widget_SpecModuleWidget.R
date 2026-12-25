#' SpecplotWidget
#' 
#' 
#' Module for interactive mass spectrum view: plots a spectrum with 
#' \code{\link{specplot2}()} and handles zooming, hovering and peak selection.
#' 
#' @inheritParams SpecModule2
#' @param keys a \link[shiny]{reactive} object registering keystrokes
#' @param reactives a \link[shiny]{reactive} list with \code{spectrum} and other 
#' arguments for \code{\link{specplot2}()}. An additional element
#' \code{markermz} can be used to mark the peak closest to this m/z value.
#' @param layout a \link[shiny]{reactive} list with layout options, see \code{details}
#' 
#' @details 
#' \subsection{layout}{
#' \describe{
#' \item{active}{if not TRUE, nothing will be shown}
#' \item{height}{plot height in pixels}
#' \item{selectCallback}{if TRUE, plot is interactive}
#' \item{highlights}{data.frame with columns \code{mz} and \code{intensity} 
#' (absolute intensities), peaks to be highlighted in blue}
#' \item{ppm}{m/z tolerance for finding the peak closest to \code{markermz}}
#' \item{tooltip}{text to be shown when hovering over the plot}
#' \item{showHover}{if TRUE, highlight the peak closest to the cursor in green}
#' \item{brushDirection}{"x" to zoom along the m/z axis only, "xy" to 
#' zoom in on the intensity axis as well}
#' \item{maxxrange}{m/z range to show when not zoomed in. By default,
#'  this is the range of the spectrum}
#' \item{xlink}{\code{NULL} or a list with elements \code{id} and \code{xrange}. 
#' Whenever \code{id} changes, the spectrum will zoom to \code{xrange} 
#' (or zoom out if \code{xrange} is \code{NULL}).}
#' }
#' }
#' 
#' @return a \code{reactivevalues} object, including these elements:
#' \describe{
#' \item{plotArgs}{list of arguments for \code{\link{specplot2}()} that 
#' reproduce the current view}
#' \item{marker}{data.frame with the selected peak (\code{mz} and relative \code{intensity})}
#' \item{hover}{data.frame with the peak closest to the cursor}
#' \item{data}{data.frame with \code{mz} and relative \code{intensity} of all peaks}
#' \item{zoom}{list with \code{xrange}, \code{yrange} (\code{NULL} if not zoomed in) and
#'  \code{origin} of the current view ("data", "user" or "link")}
#' }
#' 
#' @describeIn SpecplotWidget Server module, to be called with \link[shiny]{callModule}()
#' 
#' @export 
SpecplotWidget <- function(input, output, session,
                           reactives = reactive({list(spectrum = NULL,
                                                      markermz = NULL,
                                                      xrange = NULL)}),
                           layout = reactive({list(active = T,
                                                   height = 550,
                                                   selectCallback = T)}),
                           keys  = reactive({"NO"})){
  
  ns <- NS(session$ns(NULL))
  
  internalValues <- reactiveValues(baseArgs = NULL, #arguments as supplied through reactives()
                                   plotArgs = NULL, #arguments that reproduce the current view
                                   
                                   marker = NULL, #selected peak with $mz and $intensity
                                   highlights = NULL, #peaks to be highlighted with $mz and $intensity
                                   hover = NULL, #peak hovered over with $mz and $intensity
                                   
                                   data = NULL,
                                   norm = 1,
                                   zoom = list(xrange = NULL, yrange = NULL, origin = "data"),
                                   ui = NULL #layout elements that require the plot UI to be redrawn
  )
  
  lastLink <- NULL #id of the last externally supplied zoom level 
  
  #change the view, and scale intensities to highest peak in this view
  setView <- function(xrange = NULL, yrange = NULL, origin = "user"){
    
    spectrum <- internalValues$baseArgs$spectrum
    
    internalValues$norm <- spectrumNorm(internalValues$baseArgs, xrange)
    
    internalValues$data <- data.frame(mz = spectrum[,1],
                                      intensity = spectrum[,2]/internalValues$norm)
    
    if(length(internalValues$marker$mz)){
      internalValues$marker <- internalValues$data[match(internalValues$marker$mz[1], 
                                                         internalValues$data$mz),]
    }
    
    internalValues$hover <- NULL
    internalValues$zoom <- list(xrange = xrange,
                                yrange = yrange,
                                origin = origin)
  }
  
  #zoom into brushed area, or zoom out if there is none
  zoomToBrush <- function(){
    
    if(is.null(internalValues$baseArgs)){return(NULL)}
    
    if(is.null(input$Mspec_brush)){
      return(setView())
    }
    
    xrange <- c(input$Mspec_brush$xmin, input$Mspec_brush$xmax)
    yrange <- NULL
    
    if(identical(internalValues$ui$brushDirection, "xy")){
      #y axis will be rescaled to the highest peak within xrange
      rescale <- internalValues$norm/spectrumNorm(internalValues$baseArgs, xrange)
      yrange <- c(0, min(100, input$Mspec_brush$ymax*rescale))
    }
    
    setView(xrange, yrange)
  }
  
  observe({
    lay <- layout()
    
    internalValues$highlights <- if(length(lay$highlights)){lay$highlights}else{NULL}
    internalValues$maxxrange <- lay$maxxrange
    internalValues$ui <- list(active = isTRUE(lay$active),
                              selectCallback = isTRUE(lay$selectCallback),
                              height = if(is.null(lay$height)){550}else{lay$height},
                              brushDirection = if(is.null(lay$brushDirection)){"x"}else{lay$brushDirection},
                              showHover = isTRUE(lay$showHover),
                              tooltip = lay$tooltip)
  }, priority = 20)
  
  observe({
    newArgs <- if(isTRUE(internalValues$ui$active)){reactives()}else{NULL}
    
    isolate({
      
      if(is.null(newArgs$spectrum)){
        
        internalValues$baseArgs <- NULL
        internalValues$marker <- NULL
        internalValues$hover <- NULL
        internalValues$data <- NULL
        internalValues$zoom <- list(xrange = NULL, yrange = NULL, origin = "data")
        
      }else{
        
        specItems <- c("spectrum", "xrange", "yrange", "markermz")
        
        newSpectrum <- !identical(internalValues$baseArgs[specItems], newArgs[specItems])
        
        internalValues$baseArgs <- newArgs
        
        if(newSpectrum){
          
          lastLink <<- layout()$xlink$id
          internalValues$marker <- NULL
          setView(newArgs$xrange, newArgs$yrange, origin = "data")
          internalValues$marker <- findMarker(internalValues$data,
                                              newArgs$markermz,
                                              ppm = layout()$ppm,
                                              xrange = newArgs$xrange)
        }else{
          #keep marker and zoom level if only the annotation has changed
          setView(internalValues$zoom$xrange, internalValues$zoom$yrange, 
                  internalValues$zoom$origin)
        }
      }
    })
  }, priority = 15)
  
  #externally controlled zoom
  observe({
    link <- layout()$xlink
    
    isolate({
      if(!identical(link$id, lastLink)){
        lastLink <<- link$id
        
        if(!is.null(link) 
           && !is.null(internalValues$baseArgs)
           && !identical(link$xrange, internalValues$zoom$xrange)){
          setView(link$xrange, origin = "link")
        }
      }
    })
  }, priority = 12)
  
  #compile the arguments for specplot2
  observe({
    if(is.null(internalValues$baseArgs)){
      internalValues$plotArgs <- NULL
    }else{
      
      args <- internalValues$baseArgs
      args$markermz <- NULL
      
      args$xrange <- if(!is.null(internalValues$zoom$xrange)){
        internalValues$zoom$xrange
      }else if(!is.null(internalValues$maxxrange)){
        internalValues$maxxrange
      }else{
        spectrumRange(args$spectrum)
      }
      args$yrange <- internalValues$zoom$yrange
      
      if(is.null(args$norm)){
        args$norm <- internalValues$norm
        if(is.null(args$maxi)){args$maxi <- internalValues$norm*100}
      }
      
      marker <- internalValues$marker
      if(length(marker$mz)){
        marker$intensity <- args$spectrum[match(marker$mz, args$spectrum[,1]),2]
      }
      
      args$highlights <- combineHighlights(args$highlights,
                                           "#20BACE80",
                                           internalValues$highlights,
                                           "#6A88C380",
                                           marker,
                                           "#FFAB3680")
      
      internalValues$plotArgs <- args
    }
  }, priority = 10)
  
  hasPlot <- reactiveVal(FALSE)
  observe({hasPlot(!is.null(internalValues$plotArgs))}, priority = 5)
  
  #encapsulates the plot with a div to switch out tooltips 
  #without rerendering the plot
  output$specAll <- renderUI({
    if(isTRUE(internalValues$ui$active)){
      
      div(title = paste(c(if(length(internalValues$hover$mz)){
        round(internalValues$hover$mz[1],5)}else{NULL},
        internalValues$ui$tooltip),
        collapse = "\n"),
        htmlOutput(ns("specPlotOnly"))
      )
    }
  })
  
  output$specPlotOnly <- renderUI({
    if(hasPlot() && internalValues$ui$active){
      
      scallback <- internalValues$ui$selectCallback
      
      plotOutput(ns("Mspec"),
                 click = if(scallback){clickOpts(ns("Mspec_click"), 
                                                 clip = T)}else{NULL},
                 
                 hover = if(scallback){hoverOpts(id = ns("Mspec_hover"),
                                                 #plot is redrawn when highlighting peaks,
                                                 #so do that less frequently
                                                 delay = if(internalValues$ui$showHover){150}else{10})}else{NULL},
                 
                 dblclick = if(scallback){dblclickOpts(id = ns("Mspec_dblclick"),
                                                       clip = F, 
                                                       delay = 400)}else{NULL},
                 
                 brush = if(scallback){brushOpts(id = ns("Mspec_brush"),
                                                 direction = internalValues$ui$brushDirection,
                                                 resetOnNew = TRUE,
                                                 delayType = "throttle"
                 )}else{NULL},
                 
                 height = paste0(internalValues$ui$height,"px")
      )
    }
  })
  
  
  output$Mspec <- renderPlot({
    if(!is.null(internalValues$plotArgs)){
      
      do.call(specplot2, internalValues$plotArgs)
      
      if(internalValues$ui$showHover && length(internalValues$hover$mz)){
        
        par(xpd = FALSE)
        points(internalValues$hover$mz,
               internalValues$hover$intensity,
               bty = "n", type = "h", lwd = 5, col = "#00FF0080")
        
      }
    }
  })
  
  observeEvent(input$Mspec_click,{
    
    #Shift + click: set marker
    if(length(keys()) > 0 && keys() == 16 && !is.null(internalValues$data)){
      
      internalValues$marker <- nearPoints(internalValues$data,
                                          input$Mspec_click,
                                          xvar = "mz",
                                          yvar = "intensity",
                                          threshold = 100,
                                          maxpoints = 1)
    }
    
    ###TEMPORARY FIX FOR BROKEN DOUBLECLICK, Ctrl + click
    if(length(keys()) > 0 && keys() == 17){
      zoomToBrush()
    }
  })
  
  observeEvent(input$Mspec_dblclick, {
    zoomToBrush()
  })
  
  observeEvent(input$Mspec_hover,{
    if(is.null(input$Mspec_brush) && !is.null(internalValues$data)){
      
      internalValues$hover <- nearPoints(internalValues$data,
                                         input$Mspec_hover,
                                         xvar = "mz",
                                         yvar = "intensity",
                                         threshold = 100,
                                         maxpoints = 1)
    }
  })
  
  return(internalValues)
}


#' @describeIn SpecplotWidget UI function for SpecplotWidget
#' @export
SpecplotWidgetUI <- function(id){
  ns <- NS(id)
  
  htmlOutput(ns("specAll"))
  
}


#' spectrumRange
#' 
#' m/z range of a spectrum, with some space around the outermost peaks
#' 
#' @param spectrum matrix or data.frame with m/z values in the first column
#' 
#' @return numeric(2)
#' @noRd
spectrumRange <- function(spectrum){
  
  if(is.null(spectrum) || nrow(spectrum) == 0){return(c(0,1000))}
  
  range(spectrum[,1]) + c(-1,1)
}


#' spectrumNorm
#' 
#' Get the factor that scales the highest peak in a given m/z range to 100
#' 
#' @param plotArgs list with \code{spectrum} and optionally \code{norm} 
#' or \code{maxi}, see \code{\link{specplot2}()}
#' @param xrange m/z range; if NULL, all peaks will be used
#' 
#' @return numeric(1), never 0
#' @noRd
spectrumNorm <- function(plotArgs, xrange = NULL){
  
  if(!is.null(plotArgs$norm)){
    norm <- plotArgs$norm
  }else if(!is.null(plotArgs$maxi)){
    norm <- plotArgs$maxi/100
  }else{
    
    intensities <- plotArgs$spectrum[,2]
    
    if(!is.null(xrange)){
      intensities <- intensities[plotArgs$spectrum[,1] >= min(xrange)
                                 & plotArgs$spectrum[,1] <= max(xrange)]
    }
    
    norm <- if(length(intensities)){max(intensities)/100}else{1}
  }
  
  if(!length(norm) || is.na(norm) || norm == 0){return(1)}
  
  return(norm)
}


#' findMarker
#' 
#' Find the peak closest to an m/z value
#' 
#' @param data data.frame with \code{mz} and \code{intensity} columns
#' @param mz m/z value to look for
#' @param ppm m/z tolerance in ppm
#' @param xrange only look for peaks inside this m/z range
#' 
#' @return a data.frame with one row, or NULL if there is no matching peak
#' @noRd
findMarker <- function(data, mz, ppm = 5, xrange = NULL){
  
  if(!length(mz) || is.na(mz[1]) || is.null(data)){return(NULL)}
  if(!length(ppm)){ppm <- 5}
  
  if(!is.null(xrange)){
    data <- data[data$mz >= min(xrange) & data$mz <= max(xrange),]
  }
  
  if(nrow(data) == 0){return(NULL)}
  
  sel <- which.min(abs(data$mz - mz[1]))
  
  if(abs(data$mz[sel] - mz[1]) > mz[1]*ppm*1e-6){return(NULL)}
  
  return(data[sel,])
}


#' combineHighlights
#' 
#' Combine sets of peaks into a \code{highlights} data.frame for \code{\link{specplot2}()}
#' 
#' @param ... alternating between data.frames (or NULL) with m/z and intensity in the
#'  first two columns, and the default color for these peaks
#' 
#' @return a data.frame, or NULL if there is nothing to highlight
#' @noRd
combineHighlights <- function(...){
  
  args <- list(...)
  peaks <- args[c(TRUE,FALSE)]
  colors <- args[c(FALSE,TRUE)]
  
  res <- mapply(function(p, color){
    if(is.null(p) || nrow(p) == 0){return(NULL)}
    
    data.frame(mz = p[,1],
               intensity = p[,2],
               color = if("color" %in% colnames(p)){p[,"color"]}else{color},
               stringsAsFactors = F)
    
  }, peaks, colors, SIMPLIFY = F)
  
  return(do.call(rbind, res))
}
