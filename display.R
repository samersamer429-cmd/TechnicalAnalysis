source("analysis.R")
display_stock <- function(s,r,folder) {
  d <- r$data
  cat("\n",s,"\n")
  print(d,row.names=FALSE)
  print(r$summary,row.names=FALSE)
  write.csv(d,file.path(folder,paste0(s,".csv")),row.names=FALSE)
  png(file.path(folder,paste0(s,".png")),width=1050,height=600)
  on.exit(dev.off())
  plot(1:12,d$Price,type="o",xaxt="n",xlab="2021",ylab="USD",
       main=s,col="#184462",lwd=3)
  axis(1,1:12,month.abb)
  lines(1:12,d$SMA3,col="#c25525",lwd=3)
  legend("topleft",c("Price","3-month SMA"),col=c("#184462","#c25525"),lwd=3)
}
run_analysis <- function(offline=FALSE) {
  folder <- if(offline) "snapshot" else "yahoo"
  dir.create(folder,showWarnings=FALSE)
  results <- lapply(load_stock_data(offline=offline),calculate_statistics)
  for(s in names(results)) display_stock(s,results[[s]],folder)
  summary_table <- do.call(rbind,lapply(results,function(r) r$summary))
  write.csv(summary_table,file.path(folder,"summary.csv"))
  print(summary_table)
  invisible(results)
}
