# Baseline AWR load

# Example of Globals

# test directory -  leave for backward compatibility
#statsdir<-"/home/alastair/Documents/Projects/Vodafone/capacity/"
#refdir<-"/home/alastair/R/capacity/"
#outputdir<-statsdir
#testdate<-"2016.06.01"
#testname="Vodafone"
#systemname="SCRIPTS"
#testshortname<-"Vodafone"
#platform<-"Linux X86"

source("test-globals.r")  # use without path will call the local project directory

Sys.setenv(TZ='UTC')                       # very important!, various date functions do auto TZ conversion without warning, set once here for commmon TX
source(paste(refdir,"capacity-planning-functions.r",sep=""))
source(paste(refdir,"colours.r",sep=""))

# ** TODO  Remove column names from here, make sure correct in CSV files
#          figure out what to do about old data sets!
#

# ===== Column titles for CSV files
metric.cols<-c("snap_id","dbid","inst","dbname","host_name","begin_time","end_time","aas_avg","aas_max","aps_avg","aps_max"
                ,"ass_avg","ass_max","os_load_avg","os_load_max","exe_avg","exe_max","sqlresp_avg","sqlresp_max"
                ,"calls_avg","calls_max","commits_avg","commits_max","cpu_avg","cpu_max","bkg_time_avg","bkg_time_max"
                ,"bkg_cpu_avg","bkg_cpu_max","dbtime_avg","dbtime_max","dbtime_cpu_ratio_avg","dbtime_cpu_ratio_max"
                ,"dbtime_wait_ratio_avg","dbtime_wait_ratio_max","hcpu_util_avg","hcpu_util_max","hcpu_usage_avg","hcpu_usage_max"
                ,"buff_hit_ratio_avg","buff_hit_ratio_max","db_blk_change_avg","db_blk_change_max","con_gets_avg","con_gets_max"
                ,"logical_avg","logical_max","phyr_avg","phyr_max","phyw_avg","phyw_max","iops_avg","iops_max","io_mb_avg","io_mb_max"
                ,"phyr_tot_avg","phyr_tot_max","phyw_tot_avg","phyw_tot_max","long_scan_avg","long_scan_max","full_idx_scan_avg","full_idx_scan_max"
                ,"iops_read_avg","iops_read_max","iops_write_avg","iops_write_max"
                ,"redo_bytes_max","redo_bytes_avg","iops_redo_avg","iops_redo_max","cell_io_interconn_bytes_avg","cell_io_interconn_bytes_max"
                ,"pga_avg","pga_max","mem_sorts_ratio_avg","mem_sorts_ratio_max","net_vol_avg","net_vol_max"
                ,"px_no_dwngrade_avg","px_no_dwngrade_max","pq_sess_count_avg","pq_sess_count_max","pq_qc_sess_count_avg","pq_qc_sess_count_max","ct")

sga.cols<-c("snap_id","dbid","inst","dbname","host_name","begin_time","end_time","db_buffers","redo_buffers","variable_size","fixed_size","sga_size","ct")

os.cols<-c("snap_id","dbid","inst","dbname","host_name","begin_time","end_time"
          , "num_cpus","idle","busy","usr","sys","iowait","nice","rsrc_mrg_wait","load"
          ,"cores","sockets","ram","vm_in_bytes","vm_out_bytes","ct")

#paste(colnames(t.tmp),",")

t.cols<-c("snap_id","begin_time","end_time","dbid","inst","dbname","host_name"
          ,"db_time_pct","db_cpu_pct","concurrency_pct","user_io_pct","system_io_pct","commit_pct"
          ,"cluster_pct","other_pct","config_pct","application_pct","queuing_pct","idle_pct","scheduler_pct"
          ,"administrative_pct","network_pct"
          ,"db_time_wait_time","db_time_waits","db_cpu_wait_time","db_cpu_waits"
          ,"concurrency_wait_time","concurrency_waits","user_io_wait_time","user_io_waits"
          ,"system_io_wait_time","system_io_waits","commit_wait_time","commit_waits"
          ,"cluster_wait_time","cluster_waits","other_wait_time","other_waits"
          ,"config_wait_time","config_waits","application_wait_time","application_waits"
          ,"queuing_wait_time","queuing_waits","idle_wait_time","idle_waits"
          ,"scheduler_wait_time","scheduler_waits","administrative_wait_time","administrative_waits"
          ,"network_wait_time","network_waits","ct" )

w.cols<-c(1)


kb<-1024          
mb<-kb*1024
gb<-mb*1024
tb<-gb*1024


# reduce the data set using start and end dates, for comparisons work
#startdate<-strptime("18 Jan 2014 00:00",format="%d %b %Y %H:%M")
#enddate<-startdate+(3600*24*14)

# 2 week analysis
#enddate<-strptime("01 Feb 2014 00:00",format="%d %b %Y %H:%M")
#startdate<-enddate-(3600*24*14)

# Use all data in each set - see what there is
#startdate<-strptime("18 Jan 2013 00:00",format="%d %b %Y %H:%M")
#enddate<-strptime("18 Jan 2015 00:00",format="%d %b %Y %H:%M")
# Add together SGA components
# metrics

# =======================================================================================
# LOADING DATASETS
# 
# 3 files per database (AWR source)  metrics, sga, os
#
# =======================================================================================

metricfiles<-list.files(path=statsdir,pattern='.*metric.csv$')
osfiles<-list.files(path=statsdir,pattern='.*os.csv$')
sgafiles<-list.files(path=statsdir,pattern='.*sga.csv$')
dbtimefiles<-list.files(path=statsdir,pattern='.*dbtime_class.csv$')
dbeventfiles<-list.files(path=statsdir,pattern='*dbtime_event.csv$')
dbtimepvtfiles<-list.files(path=statsdir,pattern='*dbtime_class_pvt.csv$')
dbinfofile<-list.files(path=statsdir,pattern='*dbinfo.csv$')
dbparamfile<-list.files(path=statsdir,pattern='*dbparams.csv$')
memadfile<-list.files(path=statsdir,pattern='*mem_advisory.csv$')

# scan the os files to get DB and Host details, just read the first 8 (assumes no more than 8 instances/database), could just do the whole files
# but will be marginally more efficient.  Maybe just go with all rows.

rm(instlist,dblist,hostlist)
# Initialisting data.frames vector types don't need to be specified, set by the first data added
instlist = data.frame(matrix(vector(), 0, 7, dimnames=list(c(), c("dbname","inst","host_name","num_cpus","cores","sockets","ram"))), stringsAsFactors=F)

file<-osfiles[5]
for (file in osfiles) {
 #browser(expr=(file=="PM3_20180720_os.csv"))
  print(file)
  os<-read.csv(paste(statsdir,file,sep=""),header=TRUE,nrows=-1,as.is=TRUE)  # can't assume an instance is running in first 8 sample, have to read the lot
  instlist<-rbind(instlist,unique(os[,c("dbname","inst","host_name","num_cpus","num_cpu_cores","num_cpu_sockets","physical_memory_bytes")]))
}

rm(dbinfo)
dbinfo.colnames<-colnames(read.csv(paste(statsdir,dbinfofile[1],sep=""),header=TRUE,nrows=8,as.is=TRUE))
dbinfo<-data.frame(matrix(vector(),0,8,dimnames = list(c(),dbinfo.colnames)))
rm(dbinfo.colnames)

for (file in dbinfofile) {
  dbinfo<-rbind(dbinfo,read.csv(paste(statsdir,file,sep=""),header=TRUE,as.is=TRUE))
}

dbinfo

# There's additional rows in instance list because of different cpu nos during the AWR sample
# there's DB name clash from cloning -  can use host+db as key, but then embeds instance into the DB name , Oh bother

serverCapacities<-read.csv(paste(refdir,"server_models.csv",sep=""),header=TRUE,as.is=TRUE)
specIntRate<-read.csv(paste(refdir,"rint2006-results.csv",sep=""),header=TRUE,as.is=TRUE)
metric.names<-read.csv(paste(refdir,"metric_names.csv",sep=""),header=TRUE,as.is=TRUE)
colnames(instlist)<-c("dbname","inst","host_name","num_cpus","cores","sockets","ram")

# Host list is manually prepared from mapping hosts to server models, if not avaialbe map to generic server
hostlist<-unique(instlist[,c("host_name","num_cpus","cores","sockets","ram")])
hostlist$server<-"generic"       
hostlist$model_id<-"generic"

dblist<-unique(instlist[,"dbname"])

source("awr-load-servers.r")

instlist
hostlist
dblist
dbinfo
serverCapacities

db<-dblist[1]
rm(metrics,sga,os,m.tmp,s.tmp,o.tmp,t.tmp)

# 
# TODO dbname uppercase vs lowercase filenames
# FIXUP: lowercase function on filename searches
#
#      : Memory Advisor has been diabled, need corrected collection

for (db in dblist) {
  print(db) 
  
  filedate<-strsplit(osfiles[grep(toupper(db),toupper(metricfiles))],"_")[[1]][2]
  m.tmp<-read.csv(paste(statsdir,toupper(db),"_",filedate,"_metric.csv",sep=""),header=TRUE)   # skip 1 row that has readable heading
  s.tmp<-read.csv(paste(statsdir,toupper(db),"_",filedate,"_sga.csv",sep=""),header=TRUE)
  o.tmp<-read.csv(paste(statsdir,toupper(db),"_",filedate,"_os.csv",sep=""),header=TRUE)
# put in capture version test
    #a.tmp<-read.csv(paste(statsdir,toupper(db),"_",filedate,"_mem_advisory.csv",sep=""),header=TRUE)
  
  t.tmp<-read.csv(paste(statsdir,toupper(db),"_",filedate,"_dbtime_class_pvt.csv",sep=""),header=TRUE)
  #w.tmp<-read.csv(paste(statsdir,toupper(db),"_",filedate,"_dbtime_class.csv",sep=""),header=TRUE)
  
  # TODO - this was a data capture repair, what was it doing? !!
  tryCatch( w.tmp<-read.csv(paste(statsdir,toupper(db),"_",filedate,"_dbtime_class.csv",sep=""),header=TRUE)
            , error = function(e)
                 { efile<-paste(toupper(db),"_",filedate,"_dbtime_class.csv",sep="" )
                   full.efile<-paste(statsdir,efile,sep="")
                   print(paste("problem loading ", efile ,  ", file size = ",file.info(full.efile)$size, sep="" ))
                   w.tmp<<-data.frame(matrix(vector(), 0, 13
                                      , dimnames=list(c(), c("snap_id","begin_time","end_time"
                                                             ,"dbid","inst","dbname","host_name","ordering"
                                                             ,"pct_dbtime","wait_class","total_waits"
                                                             ,"time_waited","avg_wait_ms")))
                                     , stringsAsFactors=F)
                   print("empty w.tmp created")
                }  
            )

#  a.tmp<-read.csv(paste(statsdir,toupper(db),"_",filedate,"_mem_advisory.csv",sep=""),header=TRUE)   # skip 1 row that has readable heading
  
#  m.tmp<-read.csv(paste(statsdir,toupper(db),"_metric.csv",sep=""),header=TRUE)   # skip 1 row that has readable heading
#  s.tmp<-read.csv(paste(statsdir,toupper(db),"_sga.csv",sep=""),header=TRUE)
#  o.tmp<-read.csv(paste(statsdir,toupper(db),"_os.csv",sep=""),header=TRUE)
  
  summary(m.tmp)
  summary(s.tmp)
  summary(o.tmp)
  summary(t.tmp)
  summary(w.tmp)
  #summary(a.tmp)
#  summary(a.tmp)
  # set dates
  m.tmp$ct<-awr.datetime(m.tmp$begin_time)
  s.tmp$ct<-awr.datetime(s.tmp$begin_time)
  o.tmp$ct<-awr.datetime(o.tmp$begin_time)
  t.tmp$ct<-awr.datetime(t.tmp$begin_time)
  w.tmp$ct<-awr.datetime(w.tmp$begin_time)
  #a.tmp$ct<-awr.datetime(w.tmp$begin_time)
#  a.tmp$ct<-awr.datetime(a.tmp$begin_time)
  
  colnames(s.tmp)<-sga.cols  # sga column names are not good from the CSV file # FIX
  colnames(o.tmp)<-os.cols   # os column names
  colnames(t.tmp)<-t.cols
  colnames(w.tmp)
    # pre process metrics, sgs, os
  
  s.tmp$total<-addSGATotal(s.tmp)    # create one SGA total
  
  # === Prepare OS Stats ======
  # OS stats are cumulative, want period deltas, calculate these and add to the original data set
  # os.csv ordering FIXED in scripts rel 1.1
  o.tmp<-o.tmp[order(o.tmp$snap_id, o.tmp$inst),]   # correct collection was not ordered (could pre-process in unix)
  
  # replace out-dented commented lines with data prep function
  
  o.tmp<-os.data.prep(o.tmp)
  statlist<-c("idle","busy","usr","sys","iowait","rsrc_mrg_wait")    # stats needing a delta
                                                                     # need to delta across the instances not next row
#  instCount<-length(instlist$inst)
  #
  # TODO - will cause problems with discontinuity for an instance, need to do by instance not by reading offset along vector
  #
  
                                                                     # o.tmp$snap_id[-(1:instCount)]  [-n] remove element n, [-(1:3)] remove 1,2,3
#  df<-data.frame (snap_id=o.tmp$snap_id[-(1:instCount)], lapply ( statlist, function(measure) { diff(o.tmp[[measure]],lag=instCount,difference=1) } ))  # deltas for stats list
#  colnames(df)<-c("snap_id",paste("d.",statlist,sep=""))             # set columns names for new series (d.<statname>)
#  o.tmp<-merge(o.tmp,df,by.x="snap_id",by.y="snap_id",all.x=TRUE)    # add delta columns to existing OS data frame  
#  o.tmp[1:instCount,paste("d.",statlist,sep="")]<-0                  # set missing first value to 0 on statlist columns
 
   
  # replace -ve values with value from source:  caused by server restart, accumulator =  period value
  # Use replace function (replace(inputlist,true/false vector, replacement vector for each true)):  update where true in true/false vector
  for (measure in statlist) {                                       # work through the measures one by one
    ip<-paste("d",measure,sep=".")                                  # construct ip variable name from statlist (d.<statname>)
    rlist<-o.tmp[[ip]] < 0                                          # create the replace list - TRUE = replace value - used twice
    o.tmp[[ip]]<-replace(o.tmp[[ip]],rlist,o.tmp[rlist,measure])    # ip = d.<name>, new value = <name>, NB <<- for context
  }
  summary(o.tmp)
  
  #
  # === Prepare WAIT STATS ====
  #
  
  # fill NA values with 0s in columns 8:52
  for (colname in colnames(t.tmp)[8:52] )  t.tmp[is.na(t.tmp[,colname]), colname] <-0

  #
  # TODO Lag delta aleady calculated on PIVOT data set - why here! 
  #     Is this artifact from normalised dataset?
  #     Was this processing used for the non-pivot data set w.tmp and re-used by mistake?
  #     Has the collection SQL been changed to do deltas?
  # 
  
  # 2016-12-19 comment out but keep until resolved
  
  # Fixed on collections > 1.6
  
  # data fix, col db_cpu_wait_time is cumulative, need to be delta readings, do by instance (can't use offest, instance gaps will cause problems)
  #statlist<-c("db_cpu_wait_time","db_time_wait_time")
  #for (inst in instlist[instlist$dbname==db,"inst"]) { 
  #  index<-t.tmp$inst==inst
  #  for (measure in statlist) { 
  #    t.tmp[index,measure][-1]<-diff(t.tmp[index,measure],lag=1,difference=1)    # calculate deltas
  #    t.tmp[index,measure][1]<-t.tmp[index,measure][2]                           # handle first value (copy from 2nd)
  #    }
  #}
  
  print (paste(s.tmp$begin_time[1],"to",s.tmp$begin_time[length(s.tmp$begin_time)],sep=" "))
  length(s.tmp$begin_time)
  
  assign( paste("os.",db,sep=""), o.tmp)
  assign( paste("metrics.",db,sep=""), m.tmp)
  assign( paste("sga.",db,sep=""), s.tmp)
  assign( paste("waits.",db,sep=""), t.tmp)
  assign( paste("topnt.",db,sep=""), w.tmp)
  #assign( paste("memad.",db,sep=""), a.tmp)
  
# Combine into a single metrics list
  
#  if (!exists("metrics")) {
#    metrics<-m.tmp
#    sga<-s.tmp
#    os<-o.tmp
#  } else {
#    metrics<-rbind(m.tmp,metrics)
#    sga<-rbind(s.tmp,sga)
#    os<-rbind(o.tmp,os)
#  }
  
}


#  ds1 <- data.frame(x=c(1,2,3,4), y=c(5,6,7,8))
#  ds2 <- data.frame(x=c(9,10,11,12), y=c(13,14,15,16))
# version dependent

#
# TODO - version dependency test (function?) no collection info => < known version
#

#for (db in dblist) {
#  print(db) 
#  a.tmp<-read.csv(paste(statsdir,toupper(db),"_",filedate,"_mem_advisory.csv",sep=""),header=TRUE)
#  try( a.tmp$ct<-awr.datetime(a.tmp$begin_time),TRUE)  # allow for empty file
#  s<-summary(a.tmp)
#  assign( paste("memad.",db,sep=""), a.tmp)
#}

#  ds3 <- data.frame(x=c(1,2,3,4), y=c(5,6,7,8))
#  ds4 <- data.frame(x=c(9,10,11,12), y=c(13,14,15,16))
# x.n <- c('ds1','ds2','ds3','ds4')
#
  # # create a list of data frames
  # x.list <- lapply(x.n, get)
#
  # # combine into a single dataframe
  # do.call(rbind, x.list)
#x  y
#1   1  5
#2   2  6
#3   3  7
#4   4  8
#5   9 13
#6  10 14
#7  11 15
#8  12 16
#9   1  5
#10  2  6
#11  3  7
#12  4  8
#13  9 13
#14 10 14
#15 11 15
#16 12 16

# work out how to do this without vars!
vars<-ls()
m.vars<-vars[grep('metrics.*',vars)]
#m.list<-lapply(m.vars, get)        # this is the full contents (use directly in the function call)
rm(vars)


# Haven't solved how to get 2 dates back from an aggregation, do a merge on 2 aggregations
# do.call(rbind,list) executes rbind on the list of data.frames.  The list here is build from 'getting' the frames from vector m.vars (lapply)
date.ranges<-merge(aggregate(ct ~ dbname * inst, data=do.call(rbind,lapply(m.vars, get)) , FUN=min )  
                   , aggregate(ct ~ dbname * inst, data=do.call(rbind,lapply(m.vars, get)) , FUN=max),  
                   by=c("dbname","inst"),all.x=TRUE )


colnames(date.ranges)<-c("dbname","inst","earliest","latest")

#
# plot date ranges - visual check for coverage
#

#
# Add print these out, I'v started wnding these out for comment
# 13.03.2018
#

imageSizes<-read.csv(paste(refdir,"print-ratios.csv",sep=""),header=TRUE,as.is=TRUE)
img<-imageSize()                                         # Original (default) - 3x4, 1200x900 res=100
#img<-imageSize(ratio.name="1x3",width=1200,res=100)    # Wide
#img<-imageSize(ratio.name="1x4",width=1200,res=100)    # very Wide) 
#img<-imageSize(ratio.name="3x4",width=1200,res=140)    # PPT - higher res increases size of fonts
#img<-imageSize(ratio.name="root3",width=1200,res=100)  # Wider Ratio for reports (save vertical space)

img<-imageSize(ratio.name="3x4",width=1200,res=100)    # PPT - smaller fonts 

save.pngs<-FALSE

createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8)


#
# Manual zoom in
#

startdate<-date.round(strptime("14 JUL 2018",format="%d %b %Y"))
enddate<-date.round(strptime("28 JUL 2018",format="%d %b %Y"))

#
# Check whole range
#

startdate<-date.round(min(date.ranges$earliest))-5
enddate<-date.round(max(date.ranges$latest))+5  # add a bit of space for printing out date rannges

filepreffix<-paste(testname,"range-check",sep="-")
pngfile=paste(outputdir,filepreffix,".png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }


drawPlotArea(ymax=length(dblist)+5,ylabel = "database",title = "Date Ranges Visual check"
             , plot.startdate=startdate
             , plot.enddate=enddate)

dbname<-dblist[1]

dbidx<-1

for (dbname in dblist) {
  xmin<-min(date.ranges$earliest[date.ranges$dbname==dbname])
  xmax<-max(date.ranges$latest[date.ranges$dbname==dbname])
  lines(c(xmin,xmax), c(dbidx,dbidx), col=1, type="l", lty=1, lwd=1)
  dbidx<-dbidx+1
}

#
#   TODO ************  Fixed 13.03.2018
#

# can't asssume inst==1 exists, choose min inst?
# want the instance with the earliest 

# the problem has now arised on Inmarsat!

#drtmp<-date.ranges[date.ranges$inst==1,] # Fix needed

# Dates in date.ranges are factors, convert to character then dates (date format for later date formatting on chart)
drtmp<-aggregate(date.ranges[,c("earliest","latest")],by=list(date.ranges$dbname)
                 ,function(x) {  min(as.POSIXct(as.character(x),format='%Y-%m-%d %H:%M:%S'),na.rm=TRUE) } )

colnames(drtmp)<-c("dbname","earliest","latest")
text(drtmp$earliest,c(1:length(dblist))
     ,paste(drtmp$dbname,as.character(drtmp$earliest,format="%d/%b"),"-",as.character(drtmp$latest,format="%d/%b"))
     ,cex=0.7,col=6,adj = c(0,-0.5))


if (save.pngs) {dev.off()}

#
# Data Continuity visual check
#
# Are there data points (especially on first db server on host)
#
# 
#
createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8)

filepreffix<-paste(testname,"range-continuity",sep="-")
pngfile=paste(outputdir,filepreffix,".png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

drawPlotArea(ymax=length(instlist$dbname)+length(dblist)*2+5,ylabel = "database",title = "Date Ranges Visual check - instance discontinuity"
             , plot.startdate=startdate
             , plot.enddate=enddate)


dby<-1
dbname<-dblist[3]
for (dbname in dblist) {
  
  metrics<-get(paste("metrics.",dbname,sep="")) # will show where snapshots exist
  
  xmin<-min(date.ranges$earliest[date.ranges$dbname==dbname])
  xmax<-max(date.ranges$latest[date.ranges$dbname==dbname])
  
 # lines(c(xmin,xmax), c(dby,dby), col=8, type="l", lty=1, lwd=3)
  lapply(instlist[instlist$dbname==dbname,"inst"],function(i) 
    {points(metrics[metrics$inst==i,"ct"],metrics[metrics$inst==i,"inst"]+dby,col=i+alpha05,pch=1,cex=0.3)} )
  
  text(xmin,dby+1,dbname,cex=0.7,col="black",adj = c(0,-0.5))
  
  dby<-dby+max(instlist[instlist$dbname==dbname,"inst"])+2
}

if (save.pngs) {dev.off()}

#
#  TODO: worst case there isn't a single instance on a server that covers all the period with host cpu
#        create a vector/host from all the available data, there will be measurements when databases are running
#

#
# Set date ranges based on visual inspection
#

source("plot-ranges.r")

rm(drtmp)

#startdate<-date.round(min(date.ranges$earliest))
#enddate<-(startdate+14*24*3600)

# hard code for testing
#startdate<-date.round(max(date.ranges[date.ranges$dbname=="DBM","earliest"]))
#enddate<-(startdate+14*24*3600)
#enddate<-date.round(max(date.ranges$latest))
#startdate<-(enddate-14*24*3600)

#summary(filterTime(get(m.vars[1])))[,c(6,10,12,31,35)]
#summary(filterTimeRange(metrics,strptime("20 JUN 2015",format="%d %b %Y"),4))[,c(6,10,12)]

