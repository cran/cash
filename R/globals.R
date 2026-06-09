#' @importFrom utils globalVariables
#CRAN
    #no visible binding for global variable 'betaX', 'resp', 'draw' (ggplot2)
        globalVariables(c("betaX","resp","draw"))
    #unable to verify current time
        Sys.setenv("_R_CHECK_SYSTEM_CLOCK_"=0)