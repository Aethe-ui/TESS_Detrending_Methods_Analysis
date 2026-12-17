file <- sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1])
setwd(dirname(dirname(normalizePath(file))))
source("expo/app.R")
shiny::runApp(app,host="127.0.0.1",port=as.integer(Sys.getenv("EXPO_PORT","7842")),launch.browser=Sys.getenv("EXPO_BROWSER","yes")=="yes")
