#' Summary method for an object of class `MaddisonData`
#'
#' `summary.MaddisonData` returns a [`data.frame`] with columns `ISO`, 
#' `yrBeginGDPpc`, `yrEndGDPpc`, `p_naGDPpc`, 
#' `yrBeginPop`, `yrEndPop`, `p_naPop`,
#' `yrBeginGDP`, `yrEndGDP`, `p_naGDP`, and `p_contiguous`. 
#' 
#' @param object = object of class `MaddisonData`. 
#' @param sortBy = column of output used for sorting; default = `ISO`
#' @param decreasing default = `FALSE`
#' @param ... = optional arguments for `summary` (not used)
#' 
#' @returns a [`data.frame`] with [`rownames`] `sort(unique(ISO))` and columns
#' \itemize{ 
#' \item `ISO` = One row for each level of `ISO` in `unique(object[, 'ISO'])`
#' \item `yrBeginGDPpc` = first `year` with `!is.na(gdppc)` for `ISO`
#' \item `yrEndGDPpc` = last `year` with `!is.na(gdppc)` for `ISO`
#' \item `p_naGDPpc` = `mean(is.na(gdppc))` between `yrBegin` and `yrEnd`
#' \item `yrBeginPop` = first `year` with `!is.na(pop)` for `ISO`
#' \item `yrEndPop` = last `year` with `!is.na(pop)` for `ISO`
#' \item `p_naPop` = `mean(is.na(pop))` between `yrBegin` and `yrEnd`
#' \item `yrBeginGDP` = first `year` with `!is.na(GDP)` for `ISO`
#' \item `yrEndGDP` = last `year` with `!is.na(GDP)` for `ISO`
#' \item `p_naGDP` = `mean(is.na(GDP))` between `yrBegin` and `yrEnd`
#' \item `p_contiguous` = `sum(!is.na(GDP)) / (diff(range(year)+1)) = (1 - (proportion of gaps in the time sequence))` 
#' }
#' 
#' @export
#'
#' @examples
#' GBR_USA <- subset(MaddisonData, ISO %in% c('GDP', 'USA'))
#' summary(GBR_USA) 
#' 
#' @keywords manip 
summary.MaddisonData <- function(object, sortBy='ISO', decreasing=FALSE, 
                                    ...){
##
## 1. ISOs
##   
  ISOs <- sort(unique(object[, 'ISO', drop=TRUE]))
  sumDat <- data.frame(ISO=ISOs, yrBeginGDPpc=NA, yrEndGDPpc=NA, p_naGDPpc=NA, 
                  yrBeginPop=NA, yrEndPop=NA, p_naPop=NA, 
                  yrBeginGDP=NA, yrEndGDP=NA, p_naGDP=NA, p_contiguous=NA)
  rownames(sumDat) <- ISOs
##
## 2. check
##
  rqdCols <- c('ISO', 'year', 'gdppc', 'pop')
  goodNames <- (rqdCols %in% names(object))
  if(any(!goodNames)){
    msg <- paste('Error in summary.MaddisonData: object lacks required', 
                 'column(s)\n', paste(rqdCols[!goodNames], collapse='; '))
    stop(msg)
  }
##
## 3. compute
##
  obj <- cbind(object, GDP = with(object, gdppc*pop))
  for(iso in ISOs){
    ISO. <- subset(obj, ISO==iso)
    
    ISOgdppc <- subset(ISO., !is.na(gdppc))
    yrRngGDPpc <- range(ISOgdppc$year)
    sumDat[iso, c("yrBeginGDPpc", "yrEndGDPpc")] <- yrRngGDPpc 
    sumDat[iso, "p_naGDPpc"] <- mean(is.na(ISOgdppc$gdppc))
#    
    ISOpop <- subset(ISO., !is.na(pop))
    yrRngPop <- range(ISOpop$year)
    sumDat[iso, c("yrBeginPop", "yrEndPop")] <- yrRngPop 
    sumDat[iso, "p_naPop"] <- mean(is.na(ISOpop$pop))
#    
    ISOgdp <- subset(ISO., !is.na(GDP))
    yrRngGDP <- range(ISOgdp$year)
    sumDat[iso, c("yrBeginGDP", "yrEndGDP")] <- yrRngGDP 
    sumDat[iso, "p_naGDP"] <- mean(is.na(ISOgdp$GDP))
#
    nYrsGDP <- nrow(ISOgdp)
    sumDat[iso, "p_contiguous"] <- (nYrsGDP / (diff(yrRngGDP)+1) )
}
##
## 4. Done
##  
    sumDat
}
