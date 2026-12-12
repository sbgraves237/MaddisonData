#' tstOcCh 
#' 
#' 
#' @description
#' Dataset to test occasional changes in slope.   
#'
#' The chapter on 
#' \href{https://en.wikiversity.org/wiki/Media_Literacy_and_You/The_impact_of_the_media_on_political_economy_since_the_time_of_the_Pharaohs}{"The impact of the media on political economy since the time of the Pharaohs"
#'  in the book-in-progress on *Media Literacy and You*} descibes the selection 
#' the four technology leaders with the highest average annual incomes (GDPpc = 
#' GDP per capita at purchasing power parity adjusted for inflation), ignoring 
#' countries with high GDPpc based in substantial part on scarce commodities 
#' like petroleum and others that led for shorter periods of time than Holland 
#' / the Netherlands (NLD), England / Great Britain / the United Kingdom (GBR), 
#' the US, including its colonial predecessors (USA), and Singapore (SGP). A 
#' primary feature of plots of `log(gdppc)` suggests periods of potentially 
#' constant slope separated by abrupt changes. 
#' 
#' `tstOcCh` is [`data.frame`] with columns `year`, `y0`, `y1`, and `y5` 
#' of hypothetical unobserved levels plus six variables of simulated 
#' observations with names like `y0.1`, ..., `y5.9`, being `y0`, `y1`, and `y5`
#' observed with error with standard devitions of 0.1 and 0.9. 
#'
#' @format ## `tstOcCh`
#' A [`data.frame`] with 11 columns: 
#' \describe{
#'   \item{year}{c(11:20, 31:40)}
#'   \item{dyr}{c(1, diff(year))}
#'   \item{y0}{unobserved level that is constant 0}
#'   \item{y1}{unobserved level that is constant 1 for 10 observations 
#'      followed by 1:10, suggesting an abrupt change in slope at year = 31}
#'   \item{y5}{unobserved level that is constant 5 for 10 observations 
#'      followed by 1:10, suggesting two abrupt changes in slope: one at year = 
#'      21 to negative slope followed by a second abrupt change to postive 
#'      slope at year = 31.}
#'   \item{y0.1, y0.9, y1.1, y1.9, y5.1, y5.9}{being simulated observations 
#'      with standard deviation of measurement error = 0.1 or 0.9 added to the 
#'      unobserved levels y0, y1, and y5, respecitvely}
#' }
#' @examples
#' year <- c(11:20, 31:40)
#' tstOcCh <- data.frame(year=year, dyr=c(1, diff(year)), y0=0, 
#'       y1=c(rep(1, 10), 1:10), y5=c(rep(5, 10), 1:10))
#' set.seed(1)
#' tstOcCh$y0.1 <- (tstOcCh$y0 + 0.1*rnorm(20))
#' tstOcCh$y0.9 <- (tstOcCh$y0 + 0.9*rnorm(20))
#' tstOcCh$y1.1 <- (tstOcCh$y1 + 0.1*rnorm(20))
#' tstOcCh$y1.9 <- (tstOcCh$y1 + 0.9*rnorm(20))
#' tstOcCh$y5.1 <- (tstOcCh$y5 + 0.1*rnorm(20))
#' tstOcCh$y5.9 <- (tstOcCh$y5 + 0.9*rnorm(20))
#' 
#' with(tstOcCh, matplot(year, cbind(y5, y5.1, y5.9), type='b'))
#' @source made up like this code, then `save(tstOdDh, file=..rdb)`, 
#'     change extension from `rdb` to `rda`, and move to `\data`
#' @docType data
#' @keywords datasets
#' @usage data(tstOcCh)
#' @name tstOcCh
NULL
