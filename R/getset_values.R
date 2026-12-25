#' MseekAccessors
#' 
#' Getter and setter functions for the elements of the \code{values} object, 
#' a nested \code{reactivevalues} object that is shared between Metaboseek modules. 
#' Modules should use these functions instead of accessing elements 
#' with \code{values$...} directly, so that they do not depend on 
#' how the data is organized internally.
#' 
#' @details 
#' The getters are reactive: when used inside a reactive context, that 
#' context will be invalidated when the data changes.
#' 
#' All setters can be used for elements inside of the returned
#' object, e.g. \code{GlobalOpts(values)$PPMwindow <- 5} or 
#' \code{MSLayouts(values)[["Group1"]] <- newlayout}.
#' 
#' If a branch does not exist in \code{x}, the getters return \code{NULL}.
#' 
#' See \code{\link{FeatureTable}()}, \code{\link{activeFT}()} and \code{\link{FTselection}()} for
#'  access to individual Feature Tables.
#' 
#' @param x the \code{values} object (\code{reactivevalues})
#' @param value replacement value
#' 
#' @return The getters return the requested element, the setters return \code{x} (modified 
#' by reference)
#' 
#' @examples
#' values <- shiny::reactiveValues(GlobalOpts = shiny::reactiveValues(PPMwindow = 5))
#' 
#' shiny::isolate({
#'   GlobalOpts(values)$PPMwindow <- 10
#'   GlobalOpts(values)$PPMwindow
#' })
#' 
#' @name MseekAccessors
#' @rdname MseekAccessors
NULL

#### Branches ####

#' @describeIn MseekAccessors loaded MS data and associated settings 
#' @export
MSData <- function(x){
    x$MSData
}

#' @rdname MseekAccessors
#' @export
'MSData<-' <- function(x, value){
    x$MSData <- value
    return(x)
}

#' @describeIn MseekAccessors global settings, see also \code{\link{MseekOptions}()}
#' @export
GlobalOpts <- function(x){
    x$GlobalOpts
}

#' @rdname MseekAccessors
#' @export
'GlobalOpts<-' <- function(x, value){
    x$GlobalOpts <- value
    return(x)
}

#' @describeIn MseekAccessors information on the current project
#' @export
projectData <- function(x){
    x$projectData
}

#' @rdname MseekAccessors
#' @export
'projectData<-' <- function(x, value){
    x$projectData <- value
    return(x)
}

#' @describeIn MseekAccessors all Feature Tables, and data on how they are displayed
#' @export
featureTables <- function(x){
    x$featureTables
}

#' @rdname MseekAccessors
#' @export
'featureTables<-' <- function(x, value){
    x$featureTables <- value
    return(x)
}

#### Feature Tables ####

#' @describeIn MseekAccessors named list of all Feature Tables (\code{MseekFT} objects)
#' @export
FTlist <- function(x){
    x$featureTables$tables
}

#' @rdname MseekAccessors
#' @export
'FTlist<-' <- function(x, value){
    x$featureTables$tables <- value
    return(x)
}

#' @describeIn MseekAccessors named character vector with the IDs of all Feature Tables, 
#' names are the names displayed to the user
#' @export
FTindex <- function(x){
    x$featureTables$index
}

#' @rdname MseekAccessors
#' @export
'FTindex<-' <- function(x, value){
    x$featureTables$index <- value
    return(x)
}

#' @describeIn MseekAccessors logical vector defining which rows of the active Feature Table
#'  pass the current filters
#' @export
rowFilters <- function(x){
    x$featureTables$row_filters
}

#' @rdname MseekAccessors
#' @export
'rowFilters<-' <- function(x, value){
    x$featureTables$row_filters <- value
    return(x)
}

#' @describeIn MseekAccessors state of the main table: \code{liveView} is the 
#' currently visible part of the active Feature Table 
#' @export
MainTable <- function(x){
    x$featureTables$Maintable
}

#' @rdname MseekAccessors
#' @export
'MainTable<-' <- function(x, value){
    x$featureTables$Maintable <- value
    return(x)
}

#' @describeIn MseekAccessors selected rows in the \code{liveView} of the main table,
#'  NULL if nothing is selected
#' @export
selectedRows <- function(x){
    x$featureTables$Maintable$selected_rows
}

#' @rdname MseekAccessors
#' @export
'selectedRows<-' <- function(x, value){
    x$featureTables$Maintable$selected_rows <- value
    return(x)
}

#### MS data ####

#' @describeIn MseekAccessors named list of \code{xcmsRaw} objects
#' @export
MSrawData <- function(x){
    x$MSData$data
}

#' @rdname MseekAccessors
#' @export
'MSrawData<-' <- function(x, value){
    x$MSData$data <- value
    return(x)
}

#' @describeIn MseekAccessors named list of all \code{rawLayout} objects, which
#'  define how MS data files are grouped
#' @export
MSLayouts <- function(x){
    x$MSData$layouts
}

#' @rdname MseekAccessors
#' @export
'MSLayouts<-' <- function(x, value){
    x$MSData$layouts <- value
    return(x)
}

#' @describeIn MseekAccessors name of the active \code{rawLayout}
#' @export
activeMSLayout <- function(x){
    x$MSData$active
}

#' @rdname MseekAccessors
#' @export
'activeMSLayout<-' <- function(x, value){
    x$MSData$active <- value
    return(x)
}

#' @describeIn MseekAccessors the active \code{rawLayout} object
#' @export
MSLayout <- function(x){
    x$MSData$layouts[[x$MSData$active]]
}

#' @rdname MseekAccessors
#' @export
'MSLayout<-' <- function(x, value){
    x$MSData$layouts[[x$MSData$active]] <- value
    return(x)
}

#### Project ####

#' @describeIn MseekAccessors path of the current project folder
#' @export
projectFolder <- function(x){
    x$projectData$projectFolder
}

#' @rdname MseekAccessors
#' @export
'projectFolder<-' <- function(x, value){
    x$projectData$projectFolder <- value
    return(x)
}

#### Data shared between some of the modules ####

#' @describeIn MseekAccessors all loaded molecular networks, 
#' see \code{\link{LoadNetworkModule}()}
#' @export
Networks <- function(x){
    x$Networks
}

#' @rdname MseekAccessors
#' @export
'Networks<-' <- function(x, value){
    x$Networks <- value
    return(x)
}

#' @describeIn MseekAccessors current SIRIUS results, see \code{\link{SiriusModule}()}
#' @export
SiriusResults <- function(x){
    x$SiriusModule
}

#' @rdname MseekAccessors
#' @export
'SiriusResults<-' <- function(x, value){
    x$SiriusModule <- value
    return(x)
}

#' @describeIn MseekAccessors currently defined Feature Table filters, 
#' see \code{\link{MultiFilterModule}()}
#' @export
MultiFilter <- function(x){
    x$MultiFilter
}

#' @rdname MseekAccessors
#' @export
'MultiFilter<-' <- function(x, value){
    x$MultiFilter <- value
    return(x)
}
