#
# Data prepration Functions
#

# Convert from character date time into internal POXISct format
#
# check for 2 date mask format that have been used (orginal SQL to_char(date) masks)
#

#
# 'dd mm yy hh24:mi:ss'   '%d %b %Y %:%M:%S'
# 'yymmdd hh24:mi:ss'     '%Y%m%d %H%M%S'
# 'yyyy-mm-dd hh24:mi:ss' '

awr.datetime<-function(x) {
  datemasks<-c( '%d %b %Y %H:%M:%S' , '%Y%m%d %H%M%S', '%Y%m%d %H:%M:%S', '%y/%m/%d %H:%M', '%Y-%m-%d %H:%M:%S', '%Y-%m-%d')
  for (fmt in datemasks) {
    if (!is.na( as.POSIXct(strptime(x[1], fmt))  )) {
      return (as.POSIXct(strptime(x,fmt, tz="UTC")))     # use UTC as a common base in all conversions
      break  # wont get here beacuse of the return
    }
  }
  print (paste("no matching formats found for ",x[1]))
}

#
# Round dates
#st

# round as seconds and add back to date basline to get back to POSIXct
# Default to 60 mins (1 hour)
# 

date.round<-function(t,m=60) {
  secs<-m*60
  strptime("1970-01-01", "%Y-%m-%d", tz="UTC")+(round(as.numeric(t)/secs)*secs)  
}


#
# Round dates to the nearest hour
#

# As Round dates hard coded to 1 hour 
# Redundant but peppered over the scripts

# TO DO
#
# call as a simple wrapper to date.round
date.round.hr<-function(t) {
  date.round(t)
  #strptime("1970-01-01", "%Y-%m-%d", tz="UTC")+(round(as.numeric(t)/3600)*3600)  
}

#
# Filter out an input data.frame to just the date range of interest
#

# Dependencies:  startdate and endate variables
#
# Input IP is a data.frame with the filter date in a varialble CT


filterTime<-function(ip) { return ( ip[ip$ct>=startdate & ip$ct<=enddate,] ) }

#
# Filter input data.frame based on a time range, start date + a number of days (instead of enddate)
#

filterTimeRange<-function(ip,startdt,days) { 
  # use startdt in POSIX.ct format
  #startdt<-strptime(startdt,format="%d %b %Y")
  enddt<-startdt+(3600*24*days)
  return ( ip[ip$ct>=startdt & ip$ct<=enddt,] ) 
}

#
# Add together SGA components into one SGA figure 
#

# Dependencies:  global variable gb holding gigabytes in ^2 format
#
# Input:  data.frame with variables db_buffers, redo_buffers, variable_size, fixed_size

addSGATotal<-function(ip) { 
  return ( as.numeric(ip$db_buffers/gb) + as.numeric(ip$redo_buffers/gb) + as.numeric(ip$variable_size/gb) + as.numeric(ip$fixed_size/gb) ) 
}



#
# HELPER Functions
#

#
# return the server type list for a give model
#

serverType<-function(model) {
  serverCapacities[serverCapacities$model==model,]
}

#
# Get the server model for a given database
#

# depedencies: instlist data.frame variable (holds list of databases, instances, hosts,num_cpus, cores, sockets, ram)
#              hostlist data.frame varaible (holds list of hosts augmented with host server model - by hand)
#              
# Processing: returns the server model, and "generic" if the model is not found

getDbServerModel<-function(db,inst=1) {
  server<-instlist[(instlist$dbname==db & instlist$inst==inst),"host_name"] 
  model<-ifelse( server %in% hostlist$host_name,hostlist[hostlist$host_name==server,"model_id"],"generic")
  return (serverCapacities[serverCapacities$model==model,])
} 

#
# Get the host model for a given host
#

# depedencies: hostlist data.frame varaible (holds list of hosts augmented with host server model - by hand)
#              
# Processing: returns the server model, and "generic" if the model is not found

getHostServerModel<-function(host) {
  server<-host 
  model<-ifelse( server %in% hostlist$host_name,hostlist[hostlist$host_name==server,"model_id"],"generic")
  return (serverCapacities[serverCapacities$model==model,])
} 

#
# Get the RAM on a give host
#

# depedencies: hostlist data.frame varaible (holds list of hosts augmented with host server model - by hand)
#              
# Processing: returns the ram on the host, and "generic" model ram if host is not found (maybe should error)

getHostRam<-function(host) {
  server<-host 
  return ( ifelse( server %in% hostlist$host_name,hostlist[hostlist$host_name==server,"ram"],32*gb) )

  # Use OS data picked up from database server (in hostlist rather than generic h/w list in serverCapacities)
  # 2016-Jun-08
  # model<-ifelse( server %in% hostlist$host_name,hostlist[hostlist$host_name==server,"model_id"],"generic")
  # return (serverCapacities[serverCapacities$model==model,"ram"])
} 

#
# Get the host for a database instance
#

# dependencies:  instlist
#
# TO DO 
# Handling temporal instance-> host mapping

getDBHost<-function(db,inst=1) {
  # look a using merge or intersect to find where a row matches 
  # jury rig, don't handle instances for now
  return ( ifelse ( db %in% instlist$dbname, instlist[instlist$dbname==db & instlist$inst==inst,"host_name"],"none") )
  #return ( instlist[instlist$dbname==db & instlist$instances==inst,"hosts"])
}

#
# Get the instance for a database on a given host
#

# dependencies:  instlist
#
# TO DO 
# Handling temporal instance-> host mapping

getDBInst<-function(db,host) {
  # look a using merge or intersect to find where a row matches 
  # jury rig, don't handle instances for now
  return ( ifelse ( db %in% instlist$dbname, instlist[instlist$dbname==db & instlist$host_name==host,"inst"],"none") )
  #return ( instlist[instlist$dbname==db & instlist$instances==inst,"hosts"])
}

#
# Get the num of cores associated with a database/instance
#

# dependencies:  instlist
#
# Inst list holds the values from OS metrics.  OS metrics show 
#
# TO DO 
# Handling temporal instance-> host mapping

getInstNumCPU<-function(db,inst=1) {
  # look a using merge or intersect to find where a row matches 
  # jury rig, don't handle instances for now
  return ( ifelse ( db %in% instlist$dbname, instlist[instlist$dbname==db & instlist$inst==inst,"num_cpus"],NA) )
  #return ( instlist[instlist$dbname==db & instlist$instances==inst,"hosts"])
}

#
# System name lookup
#

#
# Dependencies: sys.db.map data.frame (populated by hand) maps DBs to System names
#
# This is not mapped for most exercises
#
# lookup sys.db.map$shortdesc from sys.db.map$db 
#

getSystemName<-function(db) {
  # look a using merge or intersect to find where a row matches 
  # jury rig, don't handle instances for now
  #return ( ifelse ( db %in% sys.db.map$db, sys.db.map[sys.db.map$db==db,"shortdesc"],db) )
  return ( sys.db.map[sys.db.map$db==db,"shortdesc"] )
  #return ( instlist[instlist$dbname==db & instlist$instances==inst,"hosts"])
}

getHostDBList<-function(host_name) {
  return ( instlist[instlist$host_name==host_name,"dbname"])
}



#
# AGGREGATING
#


# =========================================
# Cumulative totals
#
# merge (add) hourly metrics onto a data frame holding metrics over the same period
#
# This is for maintaining the data frame that holds results for a single measure from across all the 
# input data frames (metrics files from each database)
#
# Processing: join and merge in new result on the date field (aligned to hour)
#             name the new column (input variable) - need to be unique to work properly
#             replace missing values (NA) with 0s.  (stats from different databases have different time ranges)
#             find the index of the column just added by the merge
#             update the new column with cumulate (add in previous column) and scaled (new column)
#             return the new data frame
#             
# input:  data frame: ct + a number of measures (chart time)
#         data to add: in data frame (ct,x) (ct=chart time in posix, x=measure) (typically the output from one of the 'agg.*' functions)
#         factor: multiply the new before adding, e.g. scaling from B to MB, scaling from one CPU model to another
#         vname: unique name for the column added
#         cumulate: TRUE  = add new value to previous value and store cumulative (mountain range plot)
#                   FALSE = store value (as scaled).  Use for reset cumulator for by-server plots, or non-cumulated graph


# t=total data.frame
# v=variable to add (output from function)
# f=factor - multiply variable by this number when adding
# vname = variable name - must be unique for this to work
# cumulate: TRUE = cumulative, FALSE = record value

#
# TO DO
#

addTotal<-function(t,v,f,vname,cumulate) {
  cols<-colnames(t)
  t<-merge(t,v,by.x="ct",by.y="ct",all.x=TRUE)                                   # merg in new result
  colnames(t)<-c(cols,vname)                                                     # name the new column
  t[[vname]]<-lapply(t[[vname]],function(x) { replace(x, is.na(x), 0) } )        # replace NA with 0's in added column
  colidx<-which(names(t)==vname)                                                 # find the number of the current column to add in previous
  t[colidx]<-as.numeric(t[[colidx-1]])*cumulate + as.numeric(t[[colidx]])  * f   # cumulate total and multiplication factor
  
  return (t)
}

#
# Base data.frame for cumulating statistics
#

# dependencies: none

cumulator.df<-function(startdate,period=14,inc.mins=60) {
  data.frame(ct=startdate+(seq(from=0,to=3600*24*period,by=inc.mins*60)),base=c(0.0))
}

#
# Round metrics into hourly values using mean
#

#
# Parameters: measure   name of the measure col in data.frame
#

# depedencies: function date.round.hr()
#              column CT (chart time) has been created on the metrics dataset
#              instance number in variable <instno>
#
# input : measure for aggregation - one of the v$sysstat metrics collected, using local short name
# output: data frame ct,cpu


# TO DO
# - Change output name, cpu is from when only the cpu was aggregated
# - Possible non-hourly period
# - Refactor parameter names these are inconsistent with metric.plot
#

#
# Original Preverse code
#
#agg.metric<-function(measure) {  
#  return (aggregate(     x=list(cpu= metrics[metrics$inst==instno,c(measure)] )
#                         , by=list(ct=date.round.hr(metrics[metrics$inst==instno,c("ct")])), FUN=mean, na.rm=TRUE))
#}

agg.metric<-function(measure,metrics=NULL,instno=NULL,inc.mins=60) {  
  if (is.null(metrics)) { metrics<-get("metrics",envir=.GlobalEnv) }    # backward compatibility using global 'metrics'
  if (is.null(instno))  { instno<-get("instno",envir=.GlobalEnv) }      # backward compatibility using global 'instno'
  
      return (aggregate(     x=list(cpu= metrics[metrics$inst==instno,c(measure)] )
                         , by=list(ct=date.round(metrics[metrics$inst==instno,c("ct")],m=inc.mins)), FUN=mean, na.rm=TRUE))
}

#
# Round metrics by host 
#

# depedencies: function date.round.hr()
#              column CT (chart time) has been created on the metrics dataset
#              instance number in variable <instno>
# input : measure for aggregation - one of the v$sysstat metrics collected, using local short name
# output: data frame ct,cpu

# TO DO
# Change output name, cpu is from when only the cpu was aggregated
# Parameter for passing metric input (functional paradigm)
# Possible non-hourly period


agg.metric.host<-function(measure) {  
  return (aggregate(     x=list(cpu= metrics[ metrics$inst==instno & metrics$host_name==host_name ,c(measure)] )
                         , by=list(ct=date.round.hr(metrics[metrics$inst==instno & metrics$host_name==host_name,c("ct")])), FUN=mean, na.rm=TRUE))
}

#
# Round metrics with a number of standard deviations added
#

# Dependencies:  function date.round.hr
#                metrics holds the data being rounded
#                standard deviation metrics have been collected and are held in a variable named <measure>_sd
#              instance number in variable <instno>
# input:  metrics$<measure>, metrics$<measure>_sd
#         ci number of standard deviations to add to the mean default 1.
# output: data frame ct,x   (chart time, metric rounded by the hour)    
# 

# The standard deviation is collected by the sizing tools AWR miner
# 
#
# TO DO
# Change output name, cpu is from when only the cpu was aggregated
# Parameter for passing metric input (functional paradigm)
# Possible non-hourly period


agg.metric.sd<-function(measure,ci=1) { 
  sd<-paste(measure,"_sd",sep="")
  return (aggregate(     x=list(cpu= metrics[metrics$inst==instno,c(measure)] + metrics[metrics$inst==instno,c(sd)] * ci )
                         , by=list(ct=date.round.hr(metrics[metrics$inst==instno,c("ct")])), FUN=mean, na.rm=TRUE))
}

#
# Round os with a number of standard deviations added
#

# Dependencies:  function date.round.hr()
#                <os> holds the data being rounded
#                instance number in variable <instno>
# input:  oss$<measure>
# output: data frame ct,x   (chart time, metric rounded by the hour)    
# 

# The standard deviation is collected by the sizing tools AWR miner
# 
#
# TO DO
# Change output name, cpu is from when only the cpu was aggregated
# Parameter for passing metric input (functional paradigm)
# Possible non-hourly period

agg.os<-function(measure,metrics=NULL,instno=NULL) {
  # TODO CHECK - should this read os<-get() instead of metrics<-get()
  if (is.null(os))      { metrics<-get("os"    ,envir=.GlobalEnv) }      # backward compatibility using global 'metrics'
  if (is.null(instno))  { instno <-get("instno",envir=.GlobalEnv) }      # backward compatibility using global 'instno'
  
  # TODO - think about how to report period by db, or include in this measure
  # period in mins = as.numeric(round(mean(diff(os[os$inst==instno,"ct"]))))
    return (aggregate(    x=list( cpu=os[os$inst==instno,c(measure)] )
                        , by=list( ct=date.round.hr(os[os$inst==instno,c("ct")])), FUN=mean, na.rm=TRUE))
}

#
# Round os with a number of standard deviations added
#

# Dependencies:  function date.round.hr()
#                <sga> holds the data being rounded
#                instance number in variable <instno>
# input:  sga$<measure>
# output: data frame ct,x   (chart time, metric rounded by the hour)    
# 

# TO DO
# Change output name, ram is from when only the ram was aggregated
# Parameter for passing sga input (functional paradigm)
# Possible non-hourly period


agg.sga<-function(measure,metrics=NULL,instno=NULL,inc.mins=60) {
  if (is.null(metrics)) { metrics<-get("metrics",envir=.GlobalEnv) }    # backward compatibility using global 'metrics'
  if (is.null(instno))  { instno<-get("instno",envir=.GlobalEnv) }      # backward compatibility using global 'instno'
  
  return (aggregate(    x=list( ram=sga[sga$inst==instno,c(measure)] )
                        , by=list( ct=date.round(sga[sga$inst==instno,c("ct")],m=inc.mins)), FUN=mean, na.rm=TRUE))
}


#
# Round waits into hourly values using mean
#

#
# Parameters: measure   name of the measure col in data.frame
#

# depedencies: function date.round.hr()
#              column CT (chart time) has been created on the waits dataset
#              instance number in variable <instno>
#              default for waits ip data.frame is GlobaEnv.waits
#
# input : measure for aggregation - one of the v$waitstat metrics collected, using local short name
#
# output: data frame ct,cpu  (for consumption by agg total)


# TO DO
# - Change output name, cpu is from when only the cpu was aggregated
# - Possible non-hourly period
# - Refactor parameter names these are inconsistent with metric.plot
#

#
# Original Preverse code
#
#agg.metric<-function(measure) {  
#  return (aggregate(     x=list(cpu= metrics[metrics$inst==instno,c(measure)] )
#                         , by=list(ct=date.round.hr(metrics[metrics$inst==instno,c("ct")])), FUN=mean, na.rm=TRUE))
#}

agg.waits<-function(measure,waits=NULL,instno=NULL) {  
  if (is.null(waits))   { waits<-get("waits",envir=.GlobalEnv) }        # backward compatibility using global 'waits'
  if (is.null(instno))  { instno<-get("instno",envir=.GlobalEnv) }      # backward compatibility using global 'instno'
  
  return (aggregate(     x=list(cpu= waits[waits$inst==instno,c(measure)] )
                         , by=list(ct=date.round.hr(waits[waits$inst==instno,c("ct")])), FUN=mean, na.rm=TRUE))
}

#
# cpu utilisation xfer function
#

#
# Allow for difference between reported and used capacity on threaded/os combinations
#
# Simple transfer function modelled as as a discontinuity between 2 lines.  
#   1 represents one thread/core (0,0) to (1/threads/core,throughput used up) (1/2=50%,80%), 
#   2 represents 2 threads/core active (50%,80%) to (100%,100%)
#
# e.g at 50% reported capacity (breadkpoint) 80% of capacity has been used (breakutil)
#
# Modelling the breakpoints means there' some flexibility as it will be load dependent.
# Would like to see the imperical impact of on SPARC before modelling here.  Might follow same
# broad break, could be 2 breaks, could be a smoother curve.
# 
# Currently models 2 threads on an n-core CPU
#
# Work on Oracle loads at 50% = 80% utilised
# reported utility < 50% of server, = %*80%/50%, > 50%, 80% +(1-%)*20%/50%
#
# Dependencies:  none
# 
# Input:  threadsec          thread seconds used
#         threads            number of threads   (cpus reported by Oracle)
#         breakpoint=0.5     repoted util where line changes
#         breakutil=0.8      utilisation when the line changes
# 
# Output: threadsec          thread sec effective utilisation
#
# Two versions: cpu.xfer      input cpu (vector)    out cpu (vector)
#               cpu.xfer.agg  input df (ct,cpu)     out df (ct,cpu)    - for use in aggregation totalling
#
#
# =================================================================================
cpu.xfer<-function(threadsec,threads=num_cpus,breakpoint=0.5,breakutil=0.8) {
  util<-threadsec/threads
  return ( (ifelse(util<breakpoint,util*breakutil/breakpoint,breakutil+(util-breakpoint)*(1-breakutil)/breakpoint))*threads )
}


cpu.xfer.agg.new<-function(df,threads=num_cpus,breakpoint=0.5,breakutil=0.8,is.util=FALSE) {
#browser()
  # util is in decimal 0-1, 1= 100% util
# IP=metric[cpu], measured in centi-seconds, /100 to get seconds, /threads to get decimal util
# IP=UTIL, given in %, / 100 to get as a decimal
  if (is.util) { util<-df$cpu/100 } else { util<-df$cpu/(100*threads) }
  #util<-df$cpu/threads
  df$cpu<-ifelse(util<breakpoint,util*breakutil/breakpoint,breakutil+(util-breakpoint)*(1-breakutil)/breakpoint)*threads
  return ( df )
}

# TODO - use cpu.xfer function for caluclation?
cpu.xfer.agg<-function(df,threads=num_cpus,breakpoint=0.5,breakutil=0.8,is.util=FALSE) {
  util<-df$cpu/threads
  df$cpu<-ifelse(util<breakpoint,util*breakutil/breakpoint,breakutil+(util-breakpoint)*(1-breakutil)/breakpoint)*threads
  return ( df )
}

# =================================================================================

# Tests ===========================================================================
#util<-seq(0,1000,100)  # xfer across 10 cpus 10 cpus = 10*100 = 1000 
#plot(util,cpu.xfer(util,10*100))
#cpu.xfer(metrics$cpu_avg,64*100)
#cpu.xfer.agg(agg.metric("cpu_avg"),num_cpus*100)
# =================================================================================

#
# Set up 'global' variables used for chart plotting 
#

#
# Description:  collect legend colour     <legendcol>
#                       legend text       <legend list>
#                       graph line colour <graphcol>
#               reset   idx    - used for indexing legends
#                       colidx - used for colour indexing

initLegend<-function() {
  idx<<-1
  colidx<<-1
  # future refactoring - use legendcol<<-numeric(0)
  legendcol<<-colidx
  graphcol<<-colidx
  legendlist<<-""
}


#
# Plotting
#

#
# Round os with a number of standard deviations added
#

# Dependencies:  function date.round.hr()
#                <sga> holds the data being rounded
#                instance number in variable <instno>
# input:  sga$<measure>
# output: data frame ct,x   (chart time, metric rounded by the hour)    
# 

# TO DO
# Change output name, ram is from when only the ram was aggregated
# Parameter for passing sga input (functional paradigm)
# Possible non-hourly period

#
# imageSizes
#

# Stanardise the paper sizes

imageSize<-function(ratio.name="3x4",width=1200,ratio=NA,res=100) {
  if (!exists("imageSizes")) paperSizes<<-read.csv(paste(refdir,"print-ratios.csv",sep=""),header=TRUE,as.is=TRUE)
  if (is.na(ratio)) { 
    ratio<-paperSizes[paperSizes$name==ratio.name,"ratio"]
    opfmt<-paperSizes[paperSizes$name==ratio.name,"name"]
  } else {
    opfmt<-paste("1x",round(1/ratio),sep="")
  }
  return ( list(width=width,height=ceiling(width*ratio),res=res,name=opfmt )) 
}

# setup a defaut
img<-imageSize()


#
# axes.max
#

# Find a maximum value for axes.  Round to the nearest decade and *1.2 to give space at top of graph
#
# Dependencies:  
#
# variables:  ip  : a vector or list containing the values for plotting
#            qth  : quantity threshold (vector)
#            qth.max.factor : account for commercial constraints, multiply the max found by this factor
#                           : and return the qth below or equal to this value
#                           : i.e. the qth <= factor * found max qth

axes.max<-function(ip,qth,qth.max.factor) {
  if (missing(qth)) {   # missing quantise thresholds, round to nearest 0.1 decade, and add 10%
      xm.l<-log10(max(ip,1))
      xm.e<-as.integer(xm.l)
      return (10^xm.e*(round(10^(xm.l-as.integer(xm.l))*1.1,digits=1)))
  }
  a.max<-min(qth[max(ip)<=qth])
  if (missing(qth.max.factor)) return (a.max*1.1)    # return max
  
  # qth + qth.max.factor set
  min(qth[a.max*qth.max.factor<=qth])*1.1
}

#axes.max(db.cpu.cum[length(db.cpu.cum)]/2)
#axes.max(db.cpu.cum[length(db.cpu.cum)]/2,qth=qth)
#axes.max(1:7,qth=qth)
#axes.max(1:7,qth=qth,2.0) # commercial rule, find next size no more than 2x current size

#
# axes.max, quantised for Cloud charting 
#

# Find a maximum value for axes.  Round to the nearest quantised capacity and *1.2 for space at top of graph
#
# Dependencies:  
#
# variables:  ip  : a vector or list containing the values for plotting
#             qth : quantisation thresholds
#

#axes.max.qth<-function(ip) {
#  xm.l<-log10(max(ip,1))
#  xm.e<-as.integer(xm.l)
#  return (10^xm.e*(round(10^(xm.l-as.integer(xm.l))*1.1,digits=1)))  
#}

#
# DrawPlotArea
#

# Standardised plotting function
# 
# Dependencies:
# 
# Variables:  startdate : earliest date required for the plot
#             plotTitle : default title for the plot for back compatibility
#

#drawPlotArea(cpuMax,"CPU Thread Secs/sec",plotTitle,startdate)
#drawPlotArea(cpuMax,"CPU Thread Secs/sec",plotTitle,startdate, period=7)
#drawPlotArea(cpuMax,"CPU Thread Secs/sec",plotTitle,startdate, period=8)
#drawPlotArea(cpuMax,"CPU Thread Secs/sec",plotTitle,startdate, period=14)
#drawPlotArea(cpuMax,"CPU Thread Secs/sec",plotTitle,startdate, period=28)

drawPlotArea<-function(ymax,ylabel,title="", plot.startdate=startdate, period=14, plot.enddate=NULL) {
  
  # plot(NULL, ...) plots an empty grid
  # set up range
  # I've got a period and 2 dates that define a period so decide on priority
  # set the end date to null and use the period (default 2 weeks).  If end date is set use that instead

  # set the plot Title - backwardly compatible with using plotTitle as a 'global' variable
  if (is.null(title))  if (!is.null(plotTitle)) title<-plotTitle else title<-""
  
  # range is startdate, nvl( enddate, startdate+period  )
  if (is.null(plot.enddate)) plot.enddate<-plot.startdate+period*24*3600
  # set the period (will come out as 14 anyway if picked up default)
  period<-as.numeric(plot.enddate-plot.startdate)
  
  plot( NULL, type='n', ylim=c(0,ymax), xlim=range(plot.startdate,plot.enddate)
        , xlab="Time", ylab=ylabel, main=title, xaxt="n"
        , cex=0.8, cex.lab=0.8, cex.axis=0.8)
  
  # set up the date range for use in the axis
  dr<-as.POSIXct(round(range(plot.startdate,plot.enddate),"hours"))                           # date range rounded to hours
  #plot.enddate<-(plot.startdate+14*24*3600)
  
  # get intelligent about vertical lines
  # gridx<-seq(dr[1],dr[2], by="6 hour")                                                       # xgrid 6 hourly
  # gridx<-seq(dr[1],dr[2], by="7 day") 

  grid( NA,NULL, col = "lightgray", lty = "dotted", lwd = par("lwd"))                         # horizontal grid lines (auto)  gridx<-seq(dr[1],dr[2], by="day")                                                           # gridx is every day
  gridx.base<-seq(from=date.round(plot.startdate),to=plot.enddate,by=3600*24)                 # gridx.base = each day in range
  gridx.we<-gridx.base[strftime(gridx.base,format="%w",tz="UTC") %in% c(1,6) ]     # mondays (1) or saturday (6), treat all time zone as UTC - data arrives without TZ

  # add weekend strips over 7 days 
  if (period >7 ) {
    
    #
    # Weekend stripes 
    #
    
    # check whether first item is sat or mon,  if sat (6) start idx=1, or miss mon, & sat idx=2
    startidx<-ifelse (strftime(gridx.we[1],format="%w")==6,1,2) 
    for (px in seq(startidx,length(gridx.we),by=2) ) {
      polygon(gridx.we[c(px,px,px+1,px+1)],c(0,ymax,ymax,0),col=6+alpha01,border=NA)
    }

  }
  
  # daily lines under 14 days, weekend lines after
  if (period <= 14) { 
    
    gridx<-seq(dr[1],dr[2], by="day") 
    
  } else {
    
    gridx<-gridx.we   # x-lines line up with w/e blocks
    
  }
  
  axis.POSIXct(1,at=gridx, format="%a %d/%m",cex=0.8, cex.lab=0.8, cex.axis=0.7)  # xaxis (date)
  abline(v=gridx,col="lightgray",lty="dotted",lwd=par("lwd"))                                 # vertical grid lines at 6hr intervals
  
}

#
# Colour palette 
#

createRampPalette<- function (rampcols=c("green","blue","orange","red"),ramplength=24) {
  
  Lab.palette<-colorRampPalette(rampcols,space = "Lab")
  ramp.colours<-Lab.palette(ramplength)
  chart.colours<-c(ramp.colours)
  alpha05<<-length(chart.colours)
  alpha02<<-length(chart.colours)*2
  alpha01<<-length(chart.colours)*3
  palette(c(chart.colours))
  palette(c(chart.colours, adjustcolor(palette(), alpha.f = 0.5), adjustcolor(palette(), alpha.f = 0.2), adjustcolor(palette(), alpha.f = 0.1)))
  numcolours<<-ramplength
  #numcolours<<-(length(palette())/4)
  barplot(rep(1,numcolours), yaxt="n", col=1:numcolours)
}

createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=50)

#
# FFT based smoothing
#

# Dependencies: none
# 
# Approach:  take FFT of whole length of data
#            remove high spatial frequency partials
#            take inverse FFT for smoothed curve

# removing HF partials by setting the partial to 0+0i
# The FFT set is a mirror of the partials the length of the input (there are n/2 partials)
# removing HF: 
#  n=highest partial required
#  remove n to length/2 (halfway)
#  remove length/2 (halfway) to halfway + n (LF -> HF | HF -> LF) remove middle HR partials
#  i.e. Remove n to total length-n
#
# Implemented by setting a filter width = n (partials to keep)


smooth<-function(ip,filterWidth) {
  filterEnd<-length(ip)-filterWidth
  ip.fft<-fft(ip)
  ip.fft[filterWidth:filterEnd]=0+0i
  return ( Re( fft(ip.fft,inverse=TRUE)/length(ip.fft) ) )
}

#
# Regression Line
#

#
# Dependencies: prints line to plot area
#             : plot area with x and y axes matching regression input ranges (or no line)
# 
# Approach:  lm model linear prediction

# Parameters: 
#      px,py          x and y lists or vectors input to model (can be outside the plot range as model source)
#      pxmin,pxmax    x min/max as predictors for y, can be outside range of model input
#      plty           line type for output, 1=solid, 2=dashed.  Can make different line segments with max/min & lty
#      colidx         defaults to first colour in palette, otherwise set a colour
# regLine(db.cpu$ct,db.cpu[[dbinst]],plty=1,colidx=colidx)

regLine<- function (px,py,pxmin=-1,pxmax=-1,plty=1,colidx=1) {
  ip<-data.frame(x=px,y=py)
  
  # for dates restrict the input to cyclic periods (7 days
  # functional way - find start date, floor( enddate - startdate, "7 days" )
  maxip<-min(px)+(floor(as.numeric(max(px)-min(px))/7)*3600*24*7)
  
  m<-lm(y ~ x, data=ip[ip$x<maxip,])
  
  # output range 
  if (pxmin<0) { pxmin=min(px) }
  if (pxmax<0) { pxmax=max(px) }

  # input range      : min(px), maxip
  # predicted range  : pxmin  , pxmax - normally higher than model ip, but maxip and pxmin could overlap 
  # use min = max(maxip,pxmin)
  # use max = pxmax
  op.range<-data.frame(xlow=c(min(px),max(maxip,pxmin)),xhigh=c(maxip,pxmax))
  
  # idx maps to 1=solid, 2= dashed , convenient not planned!
  for (idx in 1:2) {
     op<-data.frame(x=seq(op.range[idx,"xlow"],op.range[idx,"xhigh"],length.out=100))
     op$y<-predict(m,op,se.fit = FALSE)
     lines(op$x,op$y, col=colidx,pch=1,type="l",lty=idx) 
  }
  #lines(op$x,op$y, col=colidx,pch=1,type="l",lty=plty)
}

#
# Printer capacity lines on the graph
#

# Description: gives consistency on graph & short cut for drawing capacity lines

# Processing: This is a one size fits all!
#
#   Looks up capacity values from a server database
#   
#   parameters: model         key to capacity database (eg "X5-2")
#               resource      resource to look up from database - can be a new 'resource' then capacity needs entering
#               servers       a vector of servers.  Lines will be printed once / server,  eg c(1:4) for half rack, or c(3,7) for quart half rack cells
#               capacity      override the value from the database (normally for resources or servers not in the database)
#               util          scale the line position by utlization (decimal). e.g. 0.7 for cpu, 0.2 to show flash iops on IO plot
#               scale         scale metrics, e..g from MB to GB for throughput plot, scale CPU from one current cpu to target cpu
#               col           colour index from the palette (defaults to first colour in palette)
#               cur.capacity  current capacity - offset the line by this capacity - used for adding in a new server over existing capacity.
#               endtext       Add some text after the automatically generated text, e.g. " Quarter Rack CoD minimum"
#               autotext      TRUE/FALSE FALSE removes the automatically generated text

#   Example Use:
#
#   Typical:           printServerCapacity(model="X5-2",resource="cores",servers=c(1,2,3,4)) 
#
#   Unknown server:    printServerCapacity(model="My Model",capacity=1024,servers=c(1,2))
#
#   70% utilization:   printServerCapacity(... ,util=0.7)
#
#   Add above existing:   printServerCapacity(model="X5-2",resource="cores",servers=c(1:2),cur.capacity=80)
#
#   3yrs requirement:     printServerCapacity(model=NULL,resource="cores",capacity=177, endtext="3yr Growth",autotext=FALSE)
#           
#             
#             Capacity variable
#
# Dependencies: serverCapacities data.frame with server model characteristics
#
# 
#

#
# TO DO:
#
# Use the serverCapacity database for looking up cur.capacity? common resource/util/scaling need server type and number?
#

#printServerCapacity(model=targetServer$model,resource="diskgbs",scale=1024,servers=c(3,7,14),col=capacityCol )

printServerCapacity<-function(model,resource,servers=1,capacity=-1,util=1.0,scale=1,col=palette()[1],cur.capacity=0,endtext="",autotext=TRUE)  {
  #browser()
  rtitles<-data.frame(shortname=c("cores","threads","specint","ram","rammax","diskiops","flashiops","diskgbs","flashgbs","hpdiskiops","hpdiskgbs","diskvol","flashvol","hpdiskvol")
                      ,title=c("Cores","Threads","SpecInt Rate","RAM","Max RAM","Disk IOPS","Flash IOPS","Disk GB/s","Flash GB/s","HP Disk IOPS","HP DIsk GB/s","Usable GB","Flash GB","Usable GB")
                      ,units=c("server","server","server","server","server","cell","cell","cell","cell","cell","cell","cell","cell","cell")
                      ,stringsAsFactors=FALSE)
  
  # if capacity can't be found assume this is manually put in data, e.g. comparing HP kit
  
  print(paste("alternate model exists test: model=",model,"   test:",model %in% serverCapacities$model, sep=" "))
  if ( model %in% serverCapacities$model ) {                  # see if the model exists in the server capacities (result = factor vector of length 1 item, hence = 1 test)
    if (capacity<0) { capacity<-serverCapacities[serverCapacities$model==model,resource] }    # lookup the capacity for the model
    print(paste("resource:", resource, "capacity is set as: ", capacity))
  }
  
  title<- ifelse ( resource %in% rtitles$shortname , rtitles[rtitles$shortname==resource,"title"], resource )
  units<-rtitles[rtitles$shortname==resource,"units"]
  
  # #4309F6 - purple blue
  col.server<-col
  #+alpha05
  xoffset<-startdate+24*3600*1
  #  capacity*util
  #browser()
  for (server in servers) {
    outtext<-if (autotext) paste(model," ",title," x",server, " ",units,"s"[server!=1]," (",util*100,"% util) ",sep="")
    text(xoffset, capacity*server*scale*util+cur.capacity
         , paste(outtext,endtext,sep="")
         , cex=0.8,adj=c(0,-0.5),col=col.server)
    lines(c(startdate,enddate),c(capacity*server,capacity*server)*scale*util+cur.capacity,col=col.server, lty=5, lwd=1.5)
  }
  
}

#
# Data Preparation for OS data.  This file tends t have gaps and needs a bit of work filling them in
#


# Description: consistently prepare OS data 

# Processing: 
#
#

#
#   parameters: osdf          OS data.frame read rom the CSv file
#

#
# Dependencies: instances - data.frame of instance host details
#

#
# TO DO:
#
# Tidy up final data population using LAG
# 
# Handle instance starts half way though data set (this was designed to fill gaps, not non-existant data)
# If there's no previous row fill with 0s
# 
# TODO
# WARNING this is a temporary fix up.   There could be another database on the same host that has the valid data.
#                                       Design is flawed  - data is recorded by DB, but related to host.
#                                       Consider holding data by host not database! Bigger change will have to wait
#                                       Will have to wait till all data is processed before fix up using data from
#                                       other active databases on host where they exist
#
#osdf<-o.tmp
os.data.prep<-function(osdf) {
#browser()
  statlist<-c("idle","busy","usr","sys","iowait","rsrc_mrg_wait")                     # stats needing a delta
  instCount<-length(instlist$inst)   # think this is wrong, see below
  
  # derive db and inst from passed data.frame
  db<-osdf$dbname[1]
  instances<-unique(osdf$inst)
  instCount<-length(instances)
  
  all.snaps<-merge(unique(osdf[,c("snap_id","dbid","dbname")]),instances,by=NULL)     # list of snap,inst combinations.  Merge no by = cartesian
  colnames(all.snaps)<-c("snap_id","dbid","dbname","inst")                            # name for merge
  
  # merge osdf with all.snaps to add missing rows
  osdf<-merge(osdf,all.snaps,by=c("snap_id","dbid","inst","dbname"),all.y=TRUE)       # add missing rows to osdf
  
  instcols<-c("inst","dbname","host_name","num_cpus","cores","sockets","ram")         # list of instance details to populate
  
  # TODO - is there a more set way to do this? looks like should be a join/merge operation
  # do the instance/host level details
  
  # Need to key on DB and instance to get data from instlist (osdf is for 1 database)
  for (i in instances) {
    osdf[(is.na(osdf$host_name) & osdf$inst==i),instcols]<-instlist[instlist$inst==i & instlist$dbname==db,instcols]  
  }
  
  # add in the CT time column for the added samples
  # create a full uniqe snap/ct using snap, min(ct) by snap  (all instances have the same time, missing data is unknown)
  snaptimes<-aggregate(x=list(ct=osdf$ct),  by=list(snap_id=(osdf$snap_id)), FUN=min, na.rm=TRUE)   # missing times = snapid, mintime
  
  # have a list of snapids and ct times, need to merge (update) osdf with these values.
  osdf<-merge(osdf,snaptimes,by=c("snap_id"),all.x=TRUE)
  
  osdf["ct.x"]<-NULL                                     # ends up with 2 ct columns,  ct.x has NA, ct.y is complete
  colnames(osdf)[colnames(osdf) == 'ct.y'] <- 'ct'     # rename the ct.y column
  
  # handle NA data
  datacols<-c("idle","busy","usr","sys","iowait","nice","rsrc_mrg_wait","load","vm_in_bytes","vm_out_bytes")
  
  # this next bit is a kludge and there should be a better way to do this!
  # look at replace function
  
  
  # TODO this is all very procedural! Vectorise?
  for (i in instances) {  
    psnap<-NULL
#    browser()
    for (tgt in osdf[osdf$inst==i ,"snap_id"]) {
      if ( is.na(osdf[osdf$snap_id==tgt & osdf$inst==i,"idle"])) {   # if this row is blank use the last rows values
        if ( is.null(psnap) )  { # first rowfix
              osdf[osdf$snap_id==tgt & osdf$inst==i,datacols]<-c(100,0,0,0,0,0,0,0,0,0)
         } else { # all other rows
              osdf[osdf$snap_id==tgt & osdf$inst==i,datacols]<-osdf[osdf$snap_id==psnap & osdf$inst==i,datacols]
         }
      }
      psnap<-tgt
    }
  }
  # Now the data frame with instCount lag works!
  df<-data.frame (snap_id=osdf$snap_id[-(1:instCount)], inst=osdf$inst[-(1:instCount)], lapply ( statlist, function(measure) { diff(osdf[[measure]],lag=instCount,difference=1) } ))
  colnames(df)<-c("snap_id","inst",paste("d.",statlist,sep=""))      # set columns names for new series (d.<statname>)
  
  osdf<-merge(osdf,df,by=c("snap_id","inst"),all.x=TRUE)             # add delta columns to existing OS data frame  
  osdf[1:instCount,paste("d.",statlist,sep="")]<-0                   # set missing first value to 0 on statlist columns
  
  return (osdf)
  
}

#
# Metric Plot - Generic cumulative plot for a single measure on 
#

# Description:  standard plot for cumulative metric

# Processing: Creative cumulative data set from all databases and instances
#             Plot on standard layout.  Colours set in the global environment
#             Save plot to file (optional)
#             Plot legend, by default
#

#
# parameters: metric           calls, exe, cpu, bgcpu etc (name of the column without avg, max suffix)
#             measure=avg      whether 'avg' or 'max' is required (avg will plot a smoothed max)
#             ymax=NULL        max value on the y axix, default calulcate max*1.2
#             save.pngs=FALSE  save the plot as a file
#

#
# Dependencies: instances - data.frame of instance host details
#

#
# TO DO:
#
# - Supress legend so capacity lines can be added before legend, need to pass out legend objects
# - yaxis readable names lookup
# - Automatic plot max y value 
#
metric.names<-read.csv(paste(refdir,"metric_names.csv",sep=""),header=TRUE,as.is=TRUE)
#metric.plot("phyrd_blks")
metric.plot<- function(metric,measure="avg",save.pngs=FALSE,ymax=NULL,p.dblist=NULL,p.stack=TRUE,p.legend=TRUE,p.img=imageSize()) {
  #browser()
  capacityCol.max<-rgb(255,165,0,125,maxColorValue = 255)   # orange 50% alpha
  m.avg <-cumulator.df(startdate)
  m.max <-cumulator.df(startdate)
  
  initLegend()
  legendcol<-NULL
  legendlist<-NULL
  
  if (is.null(p.dblist)) { l.dblist<-dblist } else { l.dblist<-p.dblist }
  
  for (db in l.dblist) {
    metrics<-get(paste("metrics.",db,sep=""))
    
    #
    # TODO: 2018-07-24 see general disucssion udner CPU about unqiue instance numbers
    #
    # tempfix: unique(instlist)
    
    instances<-unique(instlist[instlist$dbname==db,"inst"])
    
    for (instno in instances) {
      print(paste(db,"instance",instno,sep=" "))
      
      #
      # TODO: 2018-07-24: check host_name variable set is not used, then remove
      #
      
      host_name<-instlist[instlist$dbname==db & instlist$inst==instno,"host_name"]
      dbinst<-paste(db,instno,sep="_")
      
      #tmp.metrics<-head(metrics[,c("ct","ass_avg")],6)
      #tmpmax<-agg.metric(paste(metric,"_avg",sep=""),metrics)
      
      #m.avg<-addTotal(m.avg  , agg.metric(paste(metric,"_avg",sep=""),metrics),  1, dbinst, TRUE)
      #m.max<-addTotal(m.max  , agg.metric(paste(metric,"_max",sep=""),metrics),  1, dbinst, TRUE)
      m.avg<-addTotal(m.avg  , agg.metric(paste(metric,"_avg",sep=""),metrics,instno),  1, dbinst, p.stack)
      m.max<-addTotal(m.max  , agg.metric(paste(metric,"_max",sep=""),metrics,instno),  1, dbinst, p.stack)
      graphcol<-c(graphcol,colidx)  # 
      
    } # instances loop
    
    legendlist[idx]<-db
    legendcol<-c(legendcol,colidx)
    idx<-idx+1
    colidx<-colidx%%numcolours+1 # change colour every DB
    
  } # db loop
  #browser()
  
  #
  # Plotting secion
  #
  
  #browser()
  
  m.txt<-gsub(" ","-",measure)
  filepreffix<-paste(testname,gsub("_","-",metric),m.txt,"auto-profile-",sep="-")
  pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
  print(pngfile)
  
  if (save.pngs) { png(file=pngfile,width=p.img$width,height=p.img$height, res=p.img$res) }
  metric.title<-metric.names[metric.names$preffix==metric,"title"]
  plotTitle<-paste(testname," Cumulative Profile - ",metric.title," (",measure,")",sep="")
  
  # match("b",names(df))  # number of column matching name
  # find last column (ncol(m.max)) and get max of that column as input into max.axes
  
  if (is.null(ymax)) { ymax<-axes.max(max(m.max[,ncol(m.max)])) }
  #scale=1   # easy scaling
  scale<-metric.names[metric.names$preffix==metric,"scale"]
  metric.units<-metric.names[metric.names$preffix==metric,"units"]
  drawPlotArea(ymax/scale,metric.units,title=plotTitle)
  
  plotseries<-if(measure=="max") { plotseries<-m.max  } else { plotseries<-m.avg }   # ifelse construct creates a list not a copy of the data.frame!
  #browser()
  for (idx in c(1:(length(plotseries)-2)) ) {
    if (p.stack) {
        polygon( c(plotseries$ct, rev(plotseries$ct)), c(plotseries[[idx+1]], rev(plotseries[[idx+2]]))/scale,col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
      } else {
        lines( plotseries$ct, plotseries[[idx+2]]/scale,col=graphcol[idx]+alpha05)
      }
  }
  
  # put in max line if measure is avg, and modify the legend details
  if (measure=="avg") {
    #lines(m.max$ct, smooth(m.max[[length(m.max)]],50), col=capacityCol.max, type="l", lty=1)
    if (p.stack) { lines(m.max$ct, m.max[[length(m.max)]]/scale, col=capacityCol.max, type="l", lty=1) }
    legendlist<-c(legendlist,"Sum of 15s Maximums")
    legendcol<-c(legendcol,capacityCol.max)
  }
  
  if(p.legend) { legend('topright', rev(legendlist), col=rev(legendcol), cex=0.75, lty=c(1), lwd=c(2) ) }                       

  if (save.pngs) { dev.off() }

  if (!p.legend) { return ( data.frame(legendlist,legendcol)) }
}



