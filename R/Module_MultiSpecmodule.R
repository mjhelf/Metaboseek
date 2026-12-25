#' MultiSpecmodule
#' 
#' Multiple interactive mass spectrum views, each shown by a \code{\link{SpecModule2}()}. 
#' New spectra replace the first one that is not marked "Keep". 
#' All spectra marked "Compare" share the same m/z range, and peaks
#'  they have in common will be highlighted.
#' 
#' @inherit MseekModules
#' @param reactives \code{reactive({})} list specifying the current spectrum, see 
#' \code{reactives} in \code{\link{SpecModule2}()}
#' @param layout \code{reactive({})} list with layout options for all spectra, see 
#' \code{layout} in \code{\link{SpecModule2}()}. If \code{highlights} are provided,
#'  these will be shown instead of peaks shared between spectra.
#' @param static list with \code{title}, and optionally the maximum number of 
#' spectra (\code{slots}, 5 by default)
#' 
#' @return a \code{reactivevalues} object. \code{marker} is the most recently selected peak 
#' in any of the spectra, \code{active}, \code{keep} and \code{compare} are 
#' logical vectors with the state of each spectrum.
#' 
#' @describeIn MultiSpecModule Server logic
#' 
#' @export 
MultiSpecmodule <- function(input,output, session,
                            values = reactiveValues(MSData = NULL,
                                                    GlobalOpts = NULL),
                            reactives = reactive({NULL}),
                            layout = reactive({list()}),
                            static = list(title = "MS spectra",
                                          slots = 5)){
  
  ns <- NS(session$ns(NULL))
  
  nslots <- if(is.null(static$slots)){5}else{static$slots}
  slots <- seq(nslots)
  
  internalValues <- reactiveValues(marker = NULL,
                                   
                                   feeds = vector("list", nslots), #reactives and layout for each spectrum
                                   highlights = vector("list", nslots),
                                   active = rep(FALSE, nslots),
                                   keep = rep(FALSE, nslots),
                                   compare = rep(TRUE, nslots),
                                   
                                   compareAll = TRUE, #highlight peaks shared between spectra
                                   maxxrange = NULL, #range covering all compared spectra
                                   xlink = NULL, #current zoom level of all compared spectra
                                   
                                   redraw = 0)
  
  #put new spectrum into the first slot that is available
  observe({
    req(isOutputVisible(session, ns("multiOut")))
    
    feed <- reactives()
    feedLayout <- layout()
    
    isolate({
      available <- which(!internalValues$keep)
      
      if(!is.null(feed) && length(available)){
        internalValues$feeds[[available[1]]] <- list(reactives = feed,
                                                     layout = feedLayout)
        internalValues$active[available[1]] <- TRUE
      }
    })
  }, priority = 50)
  
  Specs <- lapply(slots, function(i){
    callModule(SpecModule2, paste0("Spec",i),
               values = values,
               reactives = reactive({internalValues$feeds[[i]]$reactives}),
               layout = reactive({
                 
                 linked <- internalValues$compare[i]
                 feedLayout <- as.list(internalValues$feeds[[i]]$layout)
                 
                 res <- modifyList(list(height = 350,
                                        brushDirection = "xy",
                                        showHover = TRUE),
                                   feedLayout[names(feedLayout) != "highlights"])
                 
                 c(res[!names(res) %in% "active"],
                   list(active = internalValues$active[i],
                        highlights = if(!is.null(feedLayout$highlights)){
                          feedLayout$highlights}else{internalValues$highlights[[i]]},
                        maxxrange = if(linked){internalValues$maxxrange}else{NULL},
                        xlink = if(linked){internalValues$xlink}else{NULL}))
               }))
  })
  
  #controls and synchronisation for each of the spectra 
  lapply(slots, function(i){
    
    observeEvent(Specs[[i]]$marker,{
      internalValues$marker <- Specs[[i]]$marker
    })
    
    #zoom level of the other spectra follows if user zooms in or out, 
    #or if a new spectrum comes with a defined m/z range
    observeEvent(Specs[[i]]$zoom,{
      zoom <- Specs[[i]]$zoom
      
      if(internalValues$active[i]
         && internalValues$compare[i]
         && (zoom$origin == "user" || (zoom$origin == "data" && !is.null(zoom$xrange)))){
        
        internalValues$xlink <- list(id = sum(internalValues$xlink$id, 1),
                                     xrange = zoom$xrange)
      }
    })
    
    observeEvent(input[[paste0("checkkeep",i)]],{
      internalValues$keep[i] <- input[[paste0("checkkeep",i)]]
    })
    
    observeEvent(input[[paste0("checkcompare",i)]],{
      internalValues$compare[i] <- input[[paste0("checkcompare",i)]]
    })
    
    observeEvent(input[[paste0("removespec",i)]],{
      
      last <- sum(internalValues$active)
      
      if(i > last){return(NULL)}
      
      #move spectra up if the deleted one is not the last one
      neworder <- c(setdiff(slots, i), i)
      
      internalValues$feeds <- lapply(neworder, function(n){
        feed <- internalValues$feeds[[n]]
        if(!is.null(feed)){
          #keep the current zoom level when moving a spectrum
          feed$reactives["xrange"] <- list(Specs[[n]]$zoom$xrange)
        }
        return(feed)
      })
      internalValues$feeds[nslots] <- list(NULL)
      internalValues$keep <- c(internalValues$keep[-i], FALSE)
      internalValues$compare <- c(internalValues$compare[-i], TRUE)
      internalValues$active <- slots < last
      
      internalValues$redraw <- internalValues$redraw + 1
    })
  })
  
  observeEvent(input$checkCompare,{
    internalValues$compareAll <- input$checkCompare
  })
  
  #find common m/z range and shared peaks 
  observe({
    
    sel <- which(internalValues$active & internalValues$compare)
    
    spectra <- lapply(Specs[sel], function(x){x$plotArgs$spectrum})
    
    hasPeaks <- vapply(spectra, function(x){!is.null(x) && nrow(x) > 0}, logical(1))
    spectra <- spectra[hasPeaks]
    sel <- sel[hasPeaks]
    
    highlights <- vector("list", nslots)
    
    if(internalValues$compareAll && length(spectra) > 1){
      names(spectra) <- paste0("Spec", sel)
      highlights[sel] <- sharedPeaks(spectra)
    }
    
    internalValues$highlights <- highlights
    internalValues$maxxrange <- if(length(spectra)){
      range(unlist(lapply(spectra, function(x){x[,1]}))) + c(-1,1)
    }else{NULL}
  })
  
  output$pdfButton <- downloadHandler(filename= function(){
    return("spectrum.pdf")}, 
    content = function(file){
      
      pdf(file,
          14,6
      )
      
      for(i in which(internalValues$active)){
        if(!is.null(Specs[[i]]$plotArgs)){
          do.call(specplot2, Specs[[i]]$plotArgs)
        }
      }
      
      dev.off()
      
    },
    contentType = "application/pdf")
  
  output$multiOut <- renderUI({
    
    #make sure that all controls are up to date after moving spectra
    internalValues$redraw
    
    actives <- which(internalValues$active)
    
    isolate({
      fluidPage(
        fluidRow(
          column(3,
                 h4(static$title)),
          column(3,
                 downloadButton(ns('pdfButton'), "Download spectra")),
          column(3,
                 checkboxInput(ns('checkCompare'), "allow comparisons", 
                               value = internalValues$compareAll)
          )
        ),
        
        lapply(actives, function(i){
          tagList(
            fluidRow(
              column(3,
                     actionButton(ns(paste0('removespec',i)), "Remove")),
              column(3,
                     checkboxInput(ns(paste0('checkkeep',i)), "Keep",
                                   value = internalValues$keep[i])),
              column(3,
                     checkboxInput(ns(paste0('checkcompare',i)), "Compare",
                                   value = internalValues$compare[i]))
            ),
            fluidRow(
              SpecModule2UI(ns(paste0('Spec',i)))
            )
          )
        })
      )
    })
  })
  
  return(internalValues)
  
}

#' @describeIn MultiSpecModule UI elements
#' @export
MultiSpecmoduleUI <-  function(id){
  ns <- NS(id)
  htmlOutput(ns("multiOut"))
}


#' sharedPeaks
#' 
#' Find peaks that occur in more than one spectrum
#' 
#' @param spectra named list of matrices with m/z and intensity values
#' @param ppm m/z tolerance
#' 
#' @return a list with one item per spectrum: a data.frame with \code{mz} and \code{intensity} 
#' of the shared peaks, or NULL if there are none
#' @noRd
sharedPeaks <- function(spectra, ppm = 5){
  
  comp <- mergeMSold(spectra, ppm = ppm)
  shared <- which(comp$counts > 1)
  
  lapply(seq(length(spectra)), function(i){
    res <- data.frame(mz = comp$mz[shared,i],
                      intensity = comp$intensity[shared,i])
    
    res <- res[!is.na(res$mz),]
    
    if(nrow(res) == 0){return(NULL)}
    
    return(res)
  })
}
