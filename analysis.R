load_stock_data <- function(file="portfolio.txt", offline=FALSE) {
  symbols <- unique(toupper(trimws(readLines(file))))
  symbols <- symbols[nzchar(symbols)]
  stopifnot(length(symbols)>0)
  if(offline) snapshot <- read.csv("monthly.csv")
  fetch <- function(s) {
    if(offline) {
      d <- data.frame(Date=as.Date(snapshot$Date), Price=snapshot[[s]])
    } else {
      x <- quantmod::getSymbols(s, src="yahoo", from="2021-01-01",
             to="2022-01-01", auto.assign=FALSE)
      d <- data.frame(Date=as.Date(zoo::index(x)),
                      Price=as.numeric(quantmod::Ad(x)))
      d <- subset(d, is.finite(Price) & Date < as.Date("2022-01-01"))
      d <- d[!duplicated(format(d$Date,"%Y-%m"), fromLast=TRUE),]
    }
    d <- d[order(d$Date),]
    months <- format(d$Date,"%Y-%m")
    if(!identical(unname(months),sprintf("2021-%02d",1:12)) ||
       any(!is.finite(d$Price))) stop("Incomplete monthly series for ",s)
    data.frame(Month=months,Price=round(d$Price,2))
  }
  setNames(lapply(symbols,fetch),symbols)
}
calculate_statistics <- function(d) {
  p <- d$Price
  counts <- table(sprintf("%.2f",p))
  modes <- if(max(counts)==1) "None" else
    paste(names(counts)[counts==max(counts)],collapse=", ")
  d$SMA3 <- as.numeric(TTR::SMA(p,n=3))
  list(data=d, summary=data.frame(Mean=mean(p), Median=median(p),
       Mode=modes, SD=sd(p), DecemberSMA=tail(d$SMA3,1)))
}
