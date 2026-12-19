packages <- c("quantmod","TTR","zoo")
missing <- setdiff(packages, rownames(installed.packages()))
if(length(missing)) install.packages(missing, repos="https://cloud.r-project.org")
print(sapply(packages, function(p) as.character(packageVersion(p))))
