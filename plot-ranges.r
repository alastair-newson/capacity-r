# set date ranges of interest for plotting by visual inspection is needed

enddate<-with(drtmp,date.round(latest[dbname=="PRUIM"]))
startdate<-(enddate-3*7*24*3600)

