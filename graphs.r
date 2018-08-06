# ==============================================================================================
# Server Analysis
#
# Report - Run through without stopping version
#
# 1 CPU cumulative report
# 1 RAM cumulative report missing
# 
# 1 4x   CPU, RAM, IOPS, MB/s
# 1 4x   IOPS r/w,  MB/s r/w,   DBtime
#
# ==============================================================================================

# ========== Standard init for these cumulative plots
# set the variables up as globals and reset in the init function
rm(idx,legendcol,legendlist,results.hr,result.cols)
#numcolours<-(length(palette())/3)-4

#serverCapacities<-read.csv(paste(refdir,"server_models.csv",sep=""),header=TRUE)

#db<-'DBM'
#inst<-1

### ============================================================================
#   4 plot layout
### ============================================================================

#nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
#par(oma=c(5,4,4,2)) # default
#par(oma=c(1,1,1,1)) # default
#par(mar=c(5,6,6,5))
#layout.show(nf)
imageSizes<-read.csv(paste(refdir,"print-ratios.csv",sep=""),header=TRUE,as.is=TRUE)
img<-imageSize()                                         # Original (default) - 3x4, 1200x900 res=100
img<-imageSize(ratio.name="1x3",width=1200,res=100)    # Wide
img<-imageSize(ratio.name="1x4",width=1200,res=100)    # very Wide) 
img<-imageSize(ratio.name="3x4",width=1200,res=140)    # PPT - higher res increases size of fonts
img<-imageSize(ratio.name="3x4",width=1200,res=80)     # PPT - smaller fonts
img<-imageSize(ratio.name="root3",width=1200,res=100)  # Wider Ratio for reports (save vertical space)

# ============================================================
# PRINT 4 plot pages cumulating values over all instances
# ============================================================
dblist

db<-dblist[1]
instlist[instlist$dbname==db,"host_name"]

server<-getDbServerModel(db)
serverModel<-server$model

targetServer<-serverType("ProLiant DL580 G7 (2.40 GHz, Intel Xeon E7-4870)")
targetServer<-serverType("generic")
targetServer<-serverType("X6-2")
targetServer<-serverType("SPARC T5-1B")
targetServer<-serverType("Oracle Cloud")

paper<-imageSize(ratio.name="1x3",width=1200)

save.pngs<-FALSE
# =============== PLOTTING SUMMARY PLOT ============================
filepreffix<-paste(testname,serverModel,"summary-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

#nf <- layout(matrix(c(1),1,1,byrow=TRUE), c(2), c(1), TRUE)
#nf <- layout(matrix(c(1,2),2,1,byrow=TRUE), c(3,3), c(1,1), TRUE)
#nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
#layout.show(nf)
#par(oma=c(5,4,4,2)) # default
#par(oma=c(1,1,1,1)) # default
#par(mar=c(5,6,6,5))
#svg(filename=paste(outputdir,filepreffix,"summary.svg",sep=""), width=16, height=12, pointsize=12)

capacityCol<-"slateblue3"
# ========================================================
# Process and collect DATA
# ========================================================

# ========= CPU  ==========

# Set the colour palette() standardised for this customer
#createRampPalette(rampcols=c("blue","orange","red"),ramplength=100)

createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=7)
#createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=30)
#createRampPalette(rampcols=c("blue","lightblue","darkgreen","lightgreen"),ramplength=30)

# smoothing filter paramters
sw<-400
swbase<-400
period<-as.integer(enddate-startdate)
#period<-14
# Collect by server data

### ======================================================================================
#   CUMULATIVE Plot offset by server
#   DATA Preparation  CPU and RAM
### ======================================================================================
createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8,plotbar=FALSE)

# colour ramp based on # dbs
length(dblist)
createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=length(dblist),plotbar=TRUE)

#createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=30)

db.cpu<-cumulator.df(startdate,period)
db.cpu.max<-cumulator.df(startdate,period)
os.cpu<-cumulator.df(startdate,period)
host.cpu<-cumulator.df(startdate,period)
host.capacity<-cumulator.df(startdate,period)
db.ram<-cumulator.df(startdate,period)
host.ram<-cumulator.df(startdate,period)
host.ram.capacity<-cumulator.df(startdate,period)

hostnames<-c("z","z") # keep an ordered list of hostnames for later plotting
dbnames<-c("z","z")   # keep and ordered list of dbnames for later plotting
initLegend()

legendcol<-NULL
graphcol<-NULL
legendlist<-NULL

unique.host<-unique(instlist$host_name)
#db.per.server<-lapply(unique(instlist$hosts), function(host) { instlist[instlist$hosts==host,c("dbname")][1]  }  )
#instlist[instlist$hosts==unique.host[1],c("dbname")]
#db<-db.per.server[1]
instno<-1

#host_name<-unique.host[6]
for (host_name in unique.host) {
  print(paste("processing:",host_name))
  
  db.on.host<-instlist[instlist$host_name==host_name,"dbname"]
  server<-getHostServerModel(host_name)
  
  # num_cpus is an attribute of the host
  num_cpus<-instlist[instlist$dbname==db.on.host[1] & instlist$host_name==host_name,"num_cpus"]  # use the db number, where generic used gives the right number
  serverModel<-server$model
  cpu.scaling<-server$specint_thread/targetServer$specint_thread
  ram.on.host<-getHostRam(host_name)

  # need a single db/instance to get the host_cpuutil from AWR data
  db<-db.on.host[1]
  instno<-instlist[instlist$host_name==host_name & instlist$dbname==db,"inst"]
  metrics<-get(paste("metrics.",db,sep=""))    # get the metrics for the host_cpu aggregation
  os<-get(paste("os.",db,sep=""))              # get the os for the host_ram aggregation
  
  # cpu.xfer.agg returns cpu thread-sec/sec, (i.e. scaling does not need num_cpus scaling)
  # use the old version of cpu.xfer value needs scaling to 0-1 where 1 is full capacity, op will be multiplied back again
  # for % divide by 100 (num_cpus=100), and OP will multiply back by 100.
  
  # os.cpu cpu.xfer op is % util, op/100 * num_cpus = threads needed * scaling
  os.cpu<-addTotal(os.cpu, cpu.xfer.agg(agg.metric("host_cpuutil_avg"),100,is.util=TRUE), cpu.scaling*num_cpus/100,host_name,FALSE)   # add in os cpu here as still have valid scaling calculation
  host.capacity<-addTotal(host.capacity, data.frame(ct=host.capacity$ct,cpu=c(1)), cpu.scaling*num_cpus,host_name,TRUE)   # add in the capacity for this host on first DB, data frame is 1s or 0s * scaled CPUs
  host.ram.capacity<-addTotal(host.ram.capacity, agg.os("ram"), 1/gb,host_name,TRUE)   # add in the capacity for this host on first DB, data frame is 1s or 0s * scaled CPUs
  
  firstDB<-TRUE
  db<-db.on.host[1]
  for (db in db.on.host)  {
    
    metrics<-get(paste("metrics.",db,sep=""))
    sga<-get(paste("sga.",db,sep=""))
    
    # missing instance number (load on this host)
    # naming columns differently
    # agg.metric uses glocal instno if not passed as variable, change from inst to instno 13.03.2018
    instno<-instlist[instlist$dbname==db & instlist$host_name==host_name, 'inst']
    dbinst<-paste(db,instno,host_name,sep='_')
    print(paste("processing:",dbinst))
  
    hostnames<-c(hostnames,host_name)  # add in the hostname for this databse instance
    dbnames<-dbnames<-c(dbnames,db)    # add in the dbname for this instance
    
    #cpu.xfer.agg.new returns cpu in thread-secs/sec scaled by utilisation,  * cpu.scaling = required threads/cores
    # cpu_avg is in centi-secs.  Divide by 100 to secs, divide by num_cpus to normalise to 0-1 scale.  OP is in cS, divide by 100
    db.cpu    <-addTotal(db.cpu    , cpu.xfer.agg(agg.metric("cpu_avg"),num_cpus*100), cpu.scaling/100, dbinst, !firstDB)  # accumulate if not first db
    db.cpu.max<-addTotal(db.cpu.max, cpu.xfer.agg(agg.metric("cpu_max"),num_cpus*100), cpu.scaling/100, dbinst, !firstDB)  # accumulate if not first db

    host.cpu<-addTotal(host.cpu, data.frame(ct=host.cpu$ct,cpu=c(firstDB)) ,cpu.scaling*num_cpus,dbinst,TRUE)   # add in the capacity for this host on first DB, data frame is 1s or 0s * scaled CPUs

    db.ram<-addTotal(db.ram, agg.sga("total"), 1, paste(dbinst,"sga",sep="_"), !firstDB)             # aumulate if its not the first DB
    db.ram<-addTotal(db.ram, agg.metric("pga_bytes_max"), 1/gb, paste(dbinst,"pga",sep="_"), TRUE)
    host.ram<-addTotal(host.cpu, data.frame(ct=host.cpu$ct,ram=c(firstDB)) ,ram.on.host,dbinst,TRUE)   # add in the capacity for this host on first DB, data frame is 1s or 0s * scaled CPUs
    
    #addTotal<-function(t=total-list, v=source-vector,v,f=factor/scaling,vname=name for vector,cumulate)
    
    firstDB<-FALSE
  
    legendlist[idx]<-paste(db," - ",instno,"",host_name)
    # palette has 3 colours, each DB starts at each new colour and increments along by instance
    #colidx<-which(dblist==db)*numcolours/3+inst-(numcolours/3)    # last element is correction because db index starts from 1 not 0
    #colidx<-which(dblist==db)+inst*numcolours/4-(numcolours/4)    # last element is correction because inst index starts from 1 not 0
    
    # do by db - all 1 db has same colour
    colidx<-which(dblist==db)
    legendcol<-c(legendcol,colidx)
    graphcol<-c(graphcol,colidx)  # 1 line added per row on db.cpu
    idx<-idx+1
    #colidx<-colidx%%numcolours+1  # change graph col by instance not database
    
  }
  
}


head(db.cpu)
head(host.cpu)
head(os.cpu)
hostnames
dbnames
opfmt<-img$name
#legendcol<-legendcol[-1]  # remove the first item from the list
#graphcol<-graphcol[-1]    # remove the first item from the list


### ======================================================================================
#   CUMULATIVE Plot offset by server
#   Plotting
### ======================================================================================
max(colidx)
#createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=16)
#createRampPalette(namedCols("capacity"),ramplength = max(8,max(graphcol)+2))
save.pngs<-FALSE

filepreffix<-paste(testname,"cpu-cum-byhost",sep="-")
pngfile=paste(outputdir,filepreffix,".png",sep="")
if (save.pngs) {png(file=pngfile,width=img$width,height=img$height, res=img$res)}

plotTitle<-paste(testname, "CPU Cumulative Profile")

cpuMax<-axes.max(sum(hostlist$num_cpus))
drawPlotArea(cpuMax,"CPU Thread Secs/sec",plotTitle,period=period)

db.cols<-colnames(db.cpu)
host.cols<-colnames(host.capacity)

#idx<-3
# Draw database CPU (from metrics) cumulated by instance on each server.
for (idx in c(3:(length(db.cpu))) ) {  # idx1 = ct, idx2 = 0 base
  #if (idx==10) browser()
  #browser()
  if ( hostnames[idx]!=hostnames[idx-1] ) {      # set up details to handle first data after a host change differently
    host.idx<-which(host.cols==hostnames[idx])-1 # go backwards one host to cumulate from previous host (up to current host)
    after.first.db<-FALSE
  }
  #colidx<-which(dblist==db)+inst*numcolours/4-(numcolours/4)
  polygon(c(db.cpu$ct, rev(db.cpu$ct)), c(db.cpu[[idx-1]]*after.first.db+host.capacity[[host.idx]], rev(db.cpu[[idx]]+ host.capacity[[host.idx]]) ), col=graphcol[idx-2]+alpha05,border=graphcol[idx-2]+alpha05)
  after.first.db<-TRUE
}

# draw sum Max Fg CPU reported CPU as line on each server, get the last database on the server idx*3-6 (idx-2)*3
#for (idx in c(3:(length(os.cpu)))) {
#
# TO DO keep a TRUE,FALSE list for something showing which entry in db.cpu corresponds to the last DB on a server
#
# only want to do for very last db instance on the server

#for (idx in c(3:(length(os.cpu)))) {
#    print(idx)
# # lines(db.cpu.max$ct,db.cpu.max[[idx]]+host.capacity[[idx-1]],col=graphcol[idx*3-6], type="l", lty=1, lwd=0.8 )
#  lines(db.cpu.max$ct,db.cpu.max[[idx]]+host.capacity[[idx-1]],col=graphcol[idx], type="l", lty=1, lwd=0.8 )
#}


# draw OS reported CPU as line on each server
for (idx in c(3:(length(os.cpu)))) {
  print(idx)
  #lines(os.cpu$ct,os.cpu[[idx]]+host.capacity[[idx-1]],col=graphcol[idx*3-8], type="l", lty=5, lwd=0.6 )
  lines(os.cpu$ct,os.cpu[[idx]]+host.capacity[[idx-1]],col=numcolours-2+alpha05, type="l", lty=1, lwd=0.8 )
}

# Draw a line separating each of the hosts
for (idx in c(2:(length(host.capacity))) ) {
  lines(host.capacity$ct, host.capacity[[idx]], col=1+alpha05, type="l", lty=1)
}

# TODO Colour and legend ordering!

#printServerCapacity(model="X5-2",resource="threads",servers=c(1),util=0.50,col="darkgrey",endtext="(Eighth Rack Capacity)") 
#printServerCapacity(model="X5-2",resource="threads",servers=c(2),util=0.50,col="darkgrey",endtext="(Quarter Rack Capacity)") 
#legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.75, lty=c(1), lwd=c(1.5) )                           
legend('topright', c(rev(legendlist),"OS CPU") , col=c(rev(legendcol),numcolours-2+alpha05), cex=0.75, lty=c(1), lwd=c(1.5) )                           

if (save.pngs) {dev.off()}

### ======================================================================================
#   CUMULATIVE Plot offset by server
#   Plotting RAM
### ======================================================================================

#createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=16)

filepreffix<-paste(testname,"ram-cum-byhost",sep="-")
pngfile=paste(outputdir,filepreffix,".png",sep="")
if (save.pngs) {png(file=pngfile,width=img$width,height=img$height, res=img$res)}

plotTitle<-paste(testname, "RAM Cumulative Profile")

ramMax<-600
drawPlotArea(ramMax,"GB RAM",plotTitle,period=period)

db.cols<-colnames(db.cpu)
host.cols<-colnames(host.capacity)

#idx<-6
# Draw database cpu (from metrics) cumulated by instance on each server.
for (idx in c(3:(length(db.cpu))) ) {  # idx1 = ct, idx2 = 0 base
  #if (idx==10) browser()
  
  if ( hostnames[idx]!=hostnames[idx-1] ) {      # set up details to handle first data after a host change differently
    host.idx<-which(host.cols==hostnames[idx])-1 # go backwards one host to cumulate from previous host (up to current host)
    after.first.db<-FALSE
  }
  # don't use colour scheme do own here.  All DB's are the same
  
  rdb<-strsplit(db.cols[idx],"_")[[1]][1]
  rinst<-as.numeric(strsplit(db.cols[idx],"_")[[1]][2])
  colidx<-which(dblist==rdb)*numcolours/4+rinst-(numcolours/4)
  print (paste("rdb:rinst ",rdb,":",rinst," which:",which(dblist==rdb),"  which*numcols/4:",which(dblist==rdb)*numcolours/4,"  +rinst-numcols/4: ",colidx,sep=""))
  # 2 plot items - SGA and PGA.  idx=3, col 3,4  idx=4 col=5,6.   rdx=idx*2-3
  rdx<-idx*2-3
  polygon(c(db.ram$ct, rev(db.ram$ct)), c(db.ram[[rdx-1]]*after.first.db+host.ram.capacity[[host.idx]], rev(db.ram[[rdx]]+ host.ram.capacity[[host.idx]]) ), col=colidx+alpha05,border=colidx+alpha05)
  polygon(c(db.ram$ct, rev(db.ram$ct)), c(db.ram[[rdx]]+host.ram.capacity[[host.idx]], rev(db.ram[[rdx+1]]+ host.ram.capacity[[host.idx]]) ), col=colidx+alpha05,border=colidx+alpha05)
  after.first.db<-TRUE
}


# Draw a line separating each of the hosts
for (idx in c(2:(length(host.ram.capacity))) ) {
  lines(host.ram.capacity$ct, host.ram.capacity[[idx]], col=graphcol[idx-1], type="l", lty=1)
}

#printServerCapacity(model="X5-2",resource="threads",servers=c(1),util=0.50,col="darkgrey",endtext="(Eighth Rack Capacity)") 
#printServerCapacity(model="X5-2",resource="threads",servers=c(2),util=0.50,col="darkgrey",endtext="(Quarter Rack Capacity)") 
legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.75, lty=c(1), lwd=c(1.5) )                           

if (save.pngs) {dev.off()}

### ********************************************************************************************************

### =============================== GRAPHS.R ====================================
#
#  CORE GRAPHS.R functionality 
#
### =============================== GRAPHS.R ====================================

save.pngs<-TRUE


#targetServer<-serverType("Exadata Cloud")
targetServer<-serverType("ProLiant DL580 G7 (2.40 GHz, Intel Xeon E7-4870)")
#targetServer<-serverType("X6-2")
#targetServer<-serverType("SPARC T5-1B")

#createRampPalette(rampcols=randCols(paletteLen=3),ramplength=8,plotbar=TRUE)

createRampPalette(rampcols=namedCols("capacity"),ramplength=8,plotbar=FALSE)
#
#createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8)
capacityCol.max<-rgb(255,165,0,125,maxColorValue = 255)   # orange 50% alpha
capacityCol="goldenrod4"
capacityCol="steelblue4"

img<-imageSize()                                         # Original (default)
img<-imageSize(ratio.name="1x3",width=1200,res=100)    # Wide
img<-imageSize(ratio.name="3x4",width=1200,res=140)    # PPT - higher res increases size of fonts
img<-imageSize(ratio.name="root3",width=1200,res=100)  # Wider Ratio for reports (save vertical space) 
img<-imageSize(ratio.name="3x4",width=1200,res=100)    # PPT - smaller fonts
#res<-100   #  default   (width=1200)
#res<-140   # use for PPT images (readable on a page on) on width=1200

opfmt<-img$name

#filepreffix<-paste(testname,"summary-1-",sep="-")
#pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
#if (save.pngs) { png(file=pngfile,width=2000,height=1500, res=100) }

#nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
#nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
#nf <- layout(matrix(c(1,2),1,2,byrow=TRUE), c(1.4,0.8), c(1,1), TRUE)
#layout.show(nf)
#par(oma=c(5,4,4,2)) # default
#par(oma=c(1,1,1,1)) # default


### ======================================================================================
#   CUMULATIVE Plot (no /server offset)
#   DATA Preparation
### ======================================================================================
# colour cycle with 8 colours, or 1 colour ramp
createRampPalette(namedCols("capacity"),ramplength=8)
numcolours

#numcolours<-length(dblist)+2
#createRampPalette(namedCols("capacity"),ramplength=numcolours)
#numcolours
# create 4 way plot 
#par(mar=c(5,6,6,5))
period<-as.integer(enddate-startdate)

db.cpu<-cumulator.df(startdate,period)
db.cpu.max<-cumulator.df(startdate,period)
db.cpu.cum<-cumulator.df(startdate,period)
db.cpu.sd<-cumulator.df(startdate,period)
db.aas<-cumulator.df(startdate,period)

db.cpu.inst.max<-cumulator.df(startdate,period)

initLegend()
legendlist<-NULL
legendcol<-NULL

db<-dblist[1]

# do it for all databases on the server of the first database
#dblist.sav<-dblist
#dblist<-dblist[1]
for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  
  # TODO temp fix 2018-07-24 instlist can have duplicate instances beacuse of changing host name - instance moves around a cluster, or cloned
  instances<-unique(instlist[instlist$dbname==db,"inst"])

  instno<-1
  for (instno in instances) {
    print(paste(db,"instance",instno,sep=" "))
    
    #
    # TODO: temp fix for num_cpus varying over time series. 
    #
    # Problem: num_cpus could vary over the time series.  num_cpus is derived from the hostname with one value for whole time series
    #          hostname can have more than one value with instance changing host 
    #          REWORK with num_cpus as a vector not a single value
    #
    # tempfix: pick one host_name and num_cpus on assumption most of the time this will be a move between servers of the same capacity in a cluster.
    #          append [1]   ..."host_name"][1]
    #
    # Note: host_name setting looks like it is redundnant code here
  
    host_name<-instlist[instlist$dbname==db & instlist$inst==instno,"host_name"][1]
    num_cpus<-instlist[instlist$dbname==db & instlist$inst==instno,"num_cpus"][1]
    dbinst<-paste(db,instno,sep="_")
    
    # need to scale cpu to specint ration between server and target, Oracle sees threads as CPUs in AWR
    
    server<-getDbServerModel(db,instno)
    serverModel<-server$model
    cpu.scaling<-server$specint_thread/targetServer$specint_thread
    
    #
    # TODO: num_cpus used in the cpu.xfer calculation is fixed, it can vary of the time series if the host changes.
    #
    
    #db.cpu<-addTotal(db.cpu, cpu.xfer.agg.old(agg.metric("cpu_avg"),num_cpus*100) ,        1*cpu.scaling/100, paste(dbinst,"cpu_avg",sep="_"), FALSE)
    db.cpu    <-addTotal(db.cpu    , cpu.xfer.agg(agg.metric("cpu_avg"),num_cpus*100) , cpu.scaling/100, paste(dbinst,"cpu_avg",sep="_"), FALSE)
    db.cpu.max<-addTotal(db.cpu.max, cpu.xfer.agg(agg.metric("cpu_max"),num_cpus*100) , cpu.scaling/100, paste(dbinst,"cpu_max",sep="_"), TRUE)
    db.cpu.inst.max<-addTotal(db.cpu.inst.max, cpu.xfer.agg(agg.metric("cpu_max"),num_cpus*100) , cpu.scaling/100, paste(dbinst,"cpu_max",sep="_"), FALSE)
    db.cpu.cum<-addTotal(db.cpu.cum, cpu.xfer.agg(agg.metric("cpu_avg"),num_cpus*100) , cpu.scaling/100, paste(dbinst,"cpu_avg","cum",sep="_"), TRUE)

    #db.cpu.sd<-addTotal(db.cpu.sd, agg.metric.sd("cpu_per_s",0.5),    1*cpu.scaling, paste(dbinst,"cpu_per_sd","cum",sep="_"), TRUE)  # 
    
    graphcol<-c(graphcol,colidx)  # 1 lines added per row on db.cpu
    

  }  # instance loop
  
  legendlist[idx]<-db
  idx<-idx+1
  legendcol<-c(legendcol,colidx)
  colidx<-colidx%%numcolours+1  # change graph col by database not instance
  
  head(db.cpu.cum)
  
} # db loop

graphcol<-graphcol[-1]  # TODO fix dummy first item in graphcol vector

### ======================================================================================
#   CUMULATIVE CPU Plot (4 way plot #1)
#   Plotting
### ======================================================================================
#save.svgs<-TRUE
save.pngs<-FALSE

filepreffix<-paste(testname,opfmt,"cpu-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
#svgfile=paste(outputdir,filepreffix,"totals.svg",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }
#if (save.svgs) { svg(file=svgfile,width=img$width/img$res,height=img$height/img$res) }

#createRampPalette(rampcols=randCols(paletteLen=3),ramplength=8,plotbar=TRUE)

#cpuMax<-260
# Max of capacity available - specially for single server/database

cpuMax<-axes.max( max( c(num_cpus,db.cpu.max[,ncol(db.cpu.max)]) )) 
plotTitle<-paste(testname, "CPU Cumulative Profile")
drawPlotArea(cpuMax,paste("CPU Thread Secs/sec (Target ",targetServer$server_name,")",sep=""),period=as.numeric(period),plotTitle)

for (idx in c(1:(length(db.cpu.cum)-2)) ) {
  polygon( c(db.cpu.cum$ct, rev(db.cpu.cum$ct)), c(db.cpu.cum[[idx+1]], rev(db.cpu.cum[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
  #  lines(db.aas$ct, db.aas[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
}


# draw the OS data
#for (idx in c(1:(length(os.cpu)-2)) ) {
#  lines(os.cpu$ct, os.cpu[[idx+2]], col=legendcol[idx]+2, type="l")
#}

# higest likely CPU line

# find the highest peak (max) at a sample time
# find the sum of averages
# replace the average of the highest sample with the higest sample, i.e. value = sum - avg + max
tx<-cbind(db.cpu[3:length(db.cpu)],db.cpu.inst.max[3:length(db.cpu.cum)])      # inst and max in one set for easy apply manipulation

lines(db.cpu$ct,
       apply(tx,1,function(x) { l<-length(x); hl<-l/2 ; al<-1:hl; ml<-(hl+1):l;   
                                m<-max(x[ml]) ;              # max inst value
                                w<-min(which(x[ml]==m)) ;    # which instance has this value, arbitarily choose 1 if >1 have same value
                                sum(x[al])+m-x[[w]];         # sum(avg) +   max(max)-   avg val for max(max) - note w=offset in 'short list'
                         } )
      , col=capacityCol.max, type="l", lty=1)

rm(tx)

# Draw highest individual 15s peak within hourdb.cpu.cum[[length(db.cpu.cum)]]
#lines(db.cpu$ct, apply(db.cpu.max[3:length(db.cpu.max)],1,max), col=capacityCol.max, type="l", lty=1)


# Draw the 15s max capacity used
#lines(db.cpu.cum$ct,db.cpu.max[[idx+2]],col=capacityCol.max,type="l",lty=1)

# Draw vertical line at a given time show an event location, e.g. this is where you supplied an AWR report
#lines(  rep(awr.datetime("20170220 08:00:00"),2)   , c(cpuMax*0.1,cpuMax*0.8), col=12, type="l", lty=2)

# cloud
#printServerCapacity(model="Oracle Cloud",resource="threads",servers=c(0.125),util=1, col=capacityCol,autotext=FALSE,endtext = "OC3/OC3M") 
#printServerCapacity(model="Oracle Cloud",resource="threads",servers=c(0.25),util=1, col=capacityCol,autotext=FALSE,endtext = "OC4/OC4M") 
#printServerCapacity(model="Oracle Cloud",resource="threads",servers=c(0.5),util=1, col=capacityCol,autotext=FALSE,endtext = "OC5/OC5M") 
#printServerCapacity(model="Oracle Cloud",resource="threads",servers=c(1),util=1, col=capacityCol,autotext=FALSE,endtext = "OC6/OC6M") 

#printServerCapacity(model="X3-2",resource="threads",servers=c(1,2),util=0.7, col=capacityCol) 

#printServerCapacity(model="X6-2",resource="threads",servers=c(1,2),util=0.7, col=capacityCol) 

#printServerCapacity(model="X6-2",resource="threads",servers=c(0.25),util=0.7, col=capacityCol,autotext=FALSE,endtext = "Exadata X6-2 Quarter Rack x1 server at 70% utilisation") 
#printServerCapacity(model="X6-2",resource="threads",servers=c(0.5),util=0.7, col=capacityCol,autotext=FALSE,endtext = "Exadata X6-2 Quarter Rack min commit (22 Cores) at 70% utilisation") 
#printServerCapacity(model="X6-2",resource="threads",servers=c(0.5),util=1, col=capacityCol,autotext=FALSE,endtext = "Exadata X6-2 Quarter Rack min commit (22 Cores)") 

# x6-2 cloud min commit
#printServerCapacity(model="X6-2",resource="threads",capacity=88,servers=c(1),util=0.7, col=capacityCol, endtext="Exadata x6-2") 
#printServerCapacity(model="X6-2",resource="threads",capacity=88,servers=c(1),util=1, col=capacityCol, endtext="Exadata CS Minimum commit") 

#printServerCapacity(model=targetServer$model,resource="threads",servers=c(1,2),util=0.7, col=capacityCol,endtext=" (Quarter Rack)") 
#printServerCapacity(model=targetServer$model,resource="threads",servers=c(3),util=0.7, col=capacityCol,endtext=" (Half Rack 1st compute node)") 
#printServerCapacity(model=targetServer$model,resource="base CPU",servers=c(1),capacity=44,util=1.0, col=capacityCol, endtext = "Quarter Rack Non-Metered Minimim 22 OCPU (44 threads)", autotext = FALSE)
#printServerCapacity(model=targetServer$model,resource="burst CPU",servers=c(1),capacity=64,util=1.0, col=capacityCol, endtext = "Burst Max 2x-non metered 32 Cores (64 threads)", autotext = FALSE)
#printServerCapacity(model=targetServer$model,resource="max CPU",servers=c(1),capacity=168,util=1.0, col=capacityCol, endtext = "Quarter Rack Max 84 OCPU (168 threads)", autotext = FALSE)
#printServerCapacity(model="X5-2",resource="threads",servers=c(2:4),util=0.7, col=capacityCol) 
#printServerCapacity(model=serverModel,resource="threads",servers=c(4),util=1.0, col=capacityCol, endtext=" (Current Capacity)") 
#printServerCapacity(model=serverModel,resource="threads",servers=c(4),util=0.7, col=capacityCol) 
#printServerCapacity(model=serverModel,resource="threads",servers=c(4),util=0.7, col=capacityCol) 
#printServerCapacity(model=serverModel,resource="cores",servers=c(1),capacity=50,util=1.0,scale=2,endtext = "This Years Demand - 50 X3-2 cores", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="cores",servers=c(1),capacity=142,util=1.0,scale=2,endtext = "Next Years Demand - 142 X3-2 cores", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="cores",servers=c(1),capacity=177,util=1.0,scale=2,endtext = "Next Years Demand + 2G Tracing- 177 X3-2 cores ", autotext=FALSE)
#printServerCapacity(model="X5-2",resource="cores",servers=c(1,2,3),cur.capacity=144,util=1.0,scale=2,col=10+alpha05,endtext = " ", autotext = FALSE)
#printServerCapacity(model="X5-2",resource="cores",servers=c(4),cur.capacity=144,util=1.0,scale=2,col=10,endtext = "(Additional servers)")

legend('topright', c("Likely combined peak",rev(legendlist)) , col=c("orange",rev(legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               
#legend('topright', c("sum of max 15sec samples",rev(legendlist))  , col=c(capacityCol.max,rev(legendcol)), cex=0.6, lty=c(1), lwd=c(1.5) )                               

if (save.pngs) { dev.off() }
if (save.svgs) { dev.off() }

### =====================================================================================
#   Memory Plot  (4 way plot #2)
#   Plotting
### ======================================================================================

db.ram.cum<-cumulator.df(startdate,period) 
db.ram.ins<-cumulator.df(startdate,period) 
initLegend()
legendcol<-NULL
legendlist<-NULL

for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  os<-get(paste("os.",db,sep=""))
  sga<-get(paste("sga.",db,sep=""))
  
  # file will be for one db only (source AWR repository)
  db_name<-db #as.character(unique(metrics$dbname))
  
  #
  # TODO: Instance host change, see above disucssion under CPU
  #
  # Tempfix:  unqiue instance number list
  
  instances<-unique(instlist[instlist$dbname==db_name,"inst"])
  
  for (instno in instances) {
    # Get the means over the hr (AWR may be 15 or 30 min collections)
    
    print(paste(db,"instance",instno,sep=" "))
    
    #
    # TODO: host_name setting here looks redundant - check and remove
    #
    
    host_name<-instlist[instlist$dbname==db_name & instlist$inst==instno,"host_name"]
    dbinst<-paste(db_name,instno,sep="_")
    
    db.ram.cum<-addTotal(db.ram.cum, agg.sga("total"), 1, paste(dbinst,"sga",sep="_"), TRUE)
    db.ram.cum<-addTotal(db.ram.cum, agg.metric("pga_bytes_max"), 1/gb, paste(dbinst,"pga",sep="_"), TRUE)
    db.ram.ins<-addTotal(db.ram.ins, agg.sga("total"), 1, paste(dbinst,"sga",sep="_"), FALSE)        # each sga is not cumulated
    db.ram.ins<-addTotal(db.ram.ins, agg.metric("pga_bytes_max"), 1/gb, paste(dbinst,"pga",sep="_"), TRUE) # add pga onto sga
    
    # db/instance aligned colouring
    #colskip<-numcolours/length(dblist)
    #colidx<-(which(dblist==db)-1)*colskip+1
    
    graphcol<-c(graphcol,colidx,colidx)  # 2 lines added per row on db.ram

  } # instance loop
  
  legendlist[idx]<-db_name
  legendcol<-c(legendcol,colidx)
  idx<-idx+1
  colidx<-colidx%%numcolours+1    # change graph colour per database not instance

} # dbloop

graphcol<-graphcol[-1]  # TODO fix dummy first item in graphcol vector

filepreffix<-paste(testname,opfmt,"ram-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

plotTitle<-paste(testname, "Memory (SGA+PGA) Instance Profile")
scale=1   # data is already in GB

ram<-instlist$ram[1]/gb
ramMax<-ram*nrow(instlist)

ramMax<-128
ramMax<-axes.max(max(db.ram.cum[,ncol(db.ram.cum)]))
ramMax<-256

drawPlotArea(ramMax*1.2/scale,"SGA + PGA (GB)",startdate, period=as.numeric(period),title = plotTitle)

for (idx in c(1:(length(db.ram.cum)-2)) ) {
  polygon( c(db.ram.cum$ct, rev(db.ram.cum$ct)), c(db.ram.cum[[idx+1]], rev(db.ram.cum[[idx+2]])) ,col=graphcol[idx]+alpha05,border=graphcol[idx])
}

#printServerCapacity(model="Oracle Cloud",resource="ram",servers=c(0.125),util=1, col=capacityCol,autotext=FALSE,endtext = "OC3") 
#printServerCapacity(model="Oracle Cloud",resource="ram",servers=c(0.25),util=1, col=capacityCol,autotext=FALSE,endtext = "OC4") 
#printServerCapacity(model="Oracle Cloud",resource="ram",servers=c(0.5),util=1, col=capacityCol,autotext=FALSE,endtext = "OC4M") 
#printServerCapacity(model="Oracle Cloud",resource="ram",servers=c(0.5),util=1, col=capacityCol,autotext=FALSE,endtext = "OC5") 
#printServerCapacity(model="Oracle Cloud",resource="ram",servers=c(1),util=1, col=capacityCol,autotext=FALSE,endtext = "OC5M") 
#printServerCapacity(model="Oracle Cloud",resource="ram",servers=c(1),util=1, col=capacityCol,autotext=FALSE,endtext = "OC6") 

printServerCapacity(model="X6-2",resource="ram",servers=c(1,2),util=1, col=capacityCol) 

#printServerCapacity(model="X6-2",resource="ram",servers=c(3,6),util=1, col=capacityCol,autotext=FALSE,endtext = "Exadata /server") 


#printServerCapacity(model="Current Server",resource="ram",capacity=ram,servers=c(4),col=capacityCol) 
#printServerCapacity(model="X6-2",resource="ram",capacity=768,servers=c(2:4),col=capacityCol) 
#printServerCapacity(model="X6-2",resource="ram",capacity=720,servers=c(1,2),col=capacityCol) 
#printServerCapacity(model="Exadata Cloud",resource="ram",capacity=248,servers=c(1,2),col=capacityCol, endtext="(Quarter Rack)") 
#printServerCapacity(model="Exadata Cloud",resource="ram",capacity=248,servers=c(3,4),col=capacityCol, endtext="(Half Rack)") 

#printServerCapacity(model=serverModel,resource="ram",servers=c(1),capacity=944,util=1.0,scale=1,endtext = "This Years Demand - 944 GB", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="ram",servers=c(1),capacity=2400,util=1.0,scale=1,endtext = "Next Years Demand - 2400 GB", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="ram",servers=c(1),capacity=2960,util=1.0,scale=1,endtext = "Next Years Demand + 2960 GB", autotext=FALSE)

legend('topright', rev(legendlist)  , col=rev(legendcol), cex=0.75, lty=c(1), lwd=c(1.5) )                               

if (save.pngs) { dev.off() }

### ======================================================================================
#   IOPS
#   Plotting
### ======================================================================================

db.iops.max<-cumulator.df(startdate,period)
db.iops.avg<-cumulator.df(startdate,period)
db.iops.r.max<-cumulator.df(startdate,period)
db.iops.r.avg<-cumulator.df(startdate,period)
db.iops.w.max<-cumulator.df(startdate,period)
db.iops.w.avg<-cumulator.df(startdate,period)

db.iops.perinst.max<-cumulator.df(startdate,period)


initLegend()
legendlist<-NULL
legendcol<-NULL
 
for (db in dblist) {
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
  
  redundancy=2 # inflate writes by the redudancy
  #addTotal<-function(t=total-list, v=source-vector,v,f=factor/scaling,vname=name for vector,cumulate)

  db.iops.max<-addTotal(db.iops.max, agg.metric("phyr_iops_max"),           1, paste(dbinst,"read",sep="-"), TRUE)
  db.iops.max<-addTotal(db.iops.max, agg.metric("phyw_iops_max"), redundancy, paste(dbinst,"write",sep="-"), TRUE)
  db.iops.avg<-addTotal(db.iops.avg, agg.metric("phyr_iops_avg"),               1, paste(dbinst,"read",sep="-"), TRUE)
  db.iops.avg<-addTotal(db.iops.avg, agg.metric("phyw_iops_avg")    , redundancy, paste(dbinst,"write",sep="-"), TRUE)

  db.iops.perinst.max<-addTotal(db.iops.perinst.max, agg.metric("phyr_iops_max"),           1, paste(dbinst,"read",sep="-"), FALSE)
  db.iops.perinst.max<-addTotal(db.iops.perinst.max, agg.metric("phyw_iops_max"), redundancy, paste(dbinst,"write",sep="-"), FALSE)
    
  db.iops.r.max<-addTotal(db.iops.r.max, agg.metric("phyr_iops_max"),           1, paste(dbinst,"read",sep="-"), TRUE)
  db.iops.r.avg<-addTotal(db.iops.r.avg, agg.metric("phyr_iops_avg"),               1, paste(dbinst,"read",sep="-"), TRUE)
  db.iops.w.max<-addTotal(db.iops.w.max, agg.metric("phyw_iops_max"), redundancy, paste(dbinst,"write",sep="-"), TRUE)
  db.iops.w.avg<-addTotal(db.iops.w.avg, agg.metric("phyw_iops_avg")    , redundancy, paste(dbinst,"write",sep="-"), TRUE)

  #colskip<-numcolours/length(dblist)
  #colidx<-(which(dblist==db)-1)*colskip+1
  
  graphcol<-c(graphcol,colidx,colidx)  # 2 lines added per row on db.iops

  } # instances loop

  legendlist[idx]<-db
  legendcol<-c(legendcol,colidx)
  idx<-idx+1
  
  colidx<-colidx%%numcolours+1  #  change graph colour per database

} # db loop

graphcol<-graphcol[-1]
### ======================================================================================
#   IOPS total (4 way plot #3)
#   Plotting - Magnified wrt Disk
### ======================================================================================

filepreffix<-paste(testname,opfmt,"iops-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

# use for 2 up plot
#nf <- layout(matrix(c(1,2),2,1,byrow=TRUE), c(3,3), c(1,1), TRUE)

measure<-"avg"

plotTitle<-paste(testname, "IOPS Cumulative Profile - ",ifelse(measure=="max","sum of max 15s samples","1 hour averages"))
scale=1   # easy scaling
ioMax<-axes.max(max(db.iops.max[,ncol(db.iops.max)])) 
#ioMax<-axes.max(max(db.iops.avg[,ncol(db.iops.avg)])) 

drawPlotArea(ioMax/scale,"IOPS",startdate,period=as.numeric(period),title=plotTitle)

plotseries<-if(measure=="max") { plotseries<-db.iops.max} else { plotseries<-db.iops.avg }   # ifelse construct creates a list not a copy of the data.frame!

for (idx in c(1:(length(db.iops.avg)-2)) ) {
  polygon( c(plotseries$ct, rev(plotseries$ct)), c(plotseries[[idx+1]], rev(plotseries[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
}

# maximum max: apply() row by row, within a time period (not sum of max as was previously)
#lines(db.iops.perinst.max$ct, apply(db.iops.perinst.max[3:length(db.iops.perinst.max)],1,max), col=capacityCol.max, type="l", lty=1)

# tx is sample by sample avg, max per instance 
tx<-cbind(db.iops.avg[3:length(db.iops.avg)],db.iops.perinst.max[3:length(db.iops.perinst.max)])      # inst and max in one set for easy apply manipulation

lines(db.cpu$ct,
      apply(tx,1,function(x) { l<-length(x); hl<-l/2 ; al<-1:hl; ml<-(hl+1):l;   
      m<-max(x[ml]) ;              # max inst value
      w<-min(which(x[ml]==m)) ;    # which instance has this value, arbitarily choose 1 if >1 have same value
      sum(x[al])+m-x[[w]];         # sum(avg) +   max(max)-   avg val for max(max) - note w=offset in 'short list'
      } )
      , col=capacityCol.max, type="l", lty=1)

rm(tx)



# individual maxima for each instance
#for (idx in c(1:(length(db.iops.perinst.max)-2)) ) {
#  lines(db.iops.perinst.max$ct, db.iops.perinst.max[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=1)
#  }


#lines(db.iops.max$ct, smooth(db.iops.max[[length(db.iops.max)]],200), col=capacityCol.max, type="l", lty=1)
#lines(db.iops.max$ct, db.iops.max[[length(db.iops.max)]], col=capacityCol.max, type="l", lty=1)

#printServerCapacity(model=targetServer$model,resource="diskiops",servers=c(3,7), col=capacityCol)   # disk given in gb scale to mb for plot
#printServerCapacity(model=targetServer$model,resource="flashiops",servers=c(1,2,3,7), util=0.30,col=capacityCol)   # disk given in gb scale to mb for plot
#printServerCapacity(model="X3-2",resource="flashiops",servers=c(1), util=0.50,col=capacityCol)   # disk given in gb scale to mb for plot
#printServerCapacity(model="X3-2",resource="diskiops",servers=c(3), util=1,col=capacityCol)   # disk given in gb scale to mb for plot

#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=12500,util=1.0,scale=1,endtext = "This Years Demand - 12,500", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=35500,util=1.0,scale=1,endtext = "Next Years Demand - 35,500", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=44250,util=1.0,scale=1,endtext = "Next Years Demand + 2G Tracing- 44,250 ", autotext=FALSE)
#printServerCapacity(model="X5-2",resource="cores",servers=c(1,2,3),cur.capacity=144,util=1.0,scale=2,col=10+alpha05,endtext = " ", autotext = FALSE)
#printServerCapacity(model="X5-2",resource="cores",servers=c(4),cur.capacity=144,util=1.0,scale=2,col=10,endtext = "(Additional servers)")

legend('topright', c("highest 15sec peak sample",rev(legendlist)) , col=c("orange",rev(legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               
#legend('topright', c("sum of max 15sec samples",rev(legendlist)) , col=c("orange",rev(legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               
#legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.75, lty=c(3,1,3,1), lwd=c(1.5,3,1.5,3) )                               

if (save.pngs) { dev.off() }

# ========= Plot MB/s ============

### ======================================================================================
#   MB/s total
#   Plotting - Magnified wrt Flash
### ======================================================================================

### ======================================================================================
#   Collect DATA
#
### ======================================================================================

db.mbs.max<-cumulator.df(startdate,period)
db.cell.max<-cumulator.df(startdate,period)
db.mbs.avg<-cumulator.df(startdate,period)

db.mbs.r.max<-cumulator.df(startdate,period)
db.mbs.r.avg<-cumulator.df(startdate,period)
db.mbs.w.max<-cumulator.df(startdate,period)
db.mbs.w.avg<-cumulator.df(startdate,period)

db.mbs.perinst.max<-cumulator.df(startdate,period)


initLegend()
legendcol<-NULL
legendlist<-NULL

for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  
  #
  # TODO: 2018-07-24 see general disucssion udner CPU about unqiue instance numbers
  #
  # tempfix: unique(instlist)
  
  instances<-unique(instlist[instlist$dbname==db,"inst"])
  
instno<-1
for (instno in instances) {
  print(paste(db,"instance",instno,sep=" "))
  
  #
  # TODO: 2018-07-24: check host_name variable set is not used, then remove
  #
  
  host_name<-instlist[instlist$dbname==db & instlist$instances==instno,"host_name"]
  dbinst<-paste(db,instno,sep="_")
  
  db.cell.max<-addTotal(db.mbs.max, agg.metric("cell_io_bytes_max"), 1/mb, paste(dbinst,"r",sep="_"), TRUE)
  db.mbs.max<-addTotal(db.mbs.max, agg.metric("phyr_bytes_max"), 1/mb, paste(dbinst,"r",sep="_"), TRUE)
  db.mbs.avg<-addTotal(db.mbs.avg, agg.metric("phyr_bytes_avg"), 1/mb, paste(dbinst,"r",sep="_"), TRUE)
  db.mbs.max<-addTotal(db.mbs.max, agg.metric("phyw_bytes_max"), 1/mb, paste(dbinst,"w",sep="_"), TRUE)
  db.mbs.avg<-addTotal(db.mbs.avg, agg.metric("phyw_bytes_avg"), 1/mb, paste(dbinst,"w",sep="_"), TRUE)

  db.mbs.r.max<-addTotal(db.mbs.r.max, agg.metric("phyr_bytes_max"),  1/mb, paste(dbinst,"read",sep="-"), TRUE)
  db.mbs.r.avg<-addTotal(db.mbs.r.avg, agg.metric("phyr_bytes_avg"),  1/mb, paste(dbinst,"read",sep="-"), TRUE)
  db.mbs.w.max<-addTotal(db.mbs.w.max, agg.metric("phyw_bytes_max"),  redundancy/mb, paste(dbinst,"write",sep="-"), TRUE)
  db.mbs.w.avg<-addTotal(db.mbs.w.avg, agg.metric("phyw_bytes_avg"),  redundancy/mb, paste(dbinst,"write",sep="-"), TRUE)
  
  db.mbs.perinst.max<-addTotal(db.mbs.perinst.max, agg.metric("phyr_bytes_max"),        1/mb, paste(dbinst,"read",sep="-"), FALSE)
  db.mbs.perinst.max<-addTotal(db.mbs.perinst.max, agg.metric("phyw_bytes_max"),        1/mb, paste(dbinst,"write",sep="-"), FALSE)
  
  graphcol<-c(graphcol,colidx,colidx)  # 2 lines added per row on db.ram  #colidx<-colidx%%numcolours+1 # change colour every instance
  
} # instances loop

legendlist[idx]<-db
legendcol<-c(legendcol,colidx)
idx<-idx+1
colidx<-colidx%%numcolours+1 # change colour every DB

} # db loop

graphcol<-graphcol[-1]

### ======================================================================================
#   MB/s total cumulative (4 way plot #4)
#   Plotting - 
### ======================================================================================

filepreffix<-paste(testname,opfmt,"mbs-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

measure<-"avg"
plotTitle<-paste(testname, "MB/s Cumulative Profile - ",ifelse(measure=="max","sum of max 15s samples","1 hour averages"))
scale=1   # easy scaling
ioMax<-axes.max(max(db.mbs.max[,ncol(db.mbs.max)])) 
ioMax<-15000 # manually set

drawPlotArea(ioMax/scale,"MB/s",title=plotTitle)

plotseries<-if(measure=="max") { plotseries<-db.mbs.max} else { plotseries<-db.mbs.avg }   # ifelse construct creates a list not a copy of the data.frame!

for (idx in c(1:(length(db.mbs.avg)-2)) ) {
  polygon( c(plotseries$ct, rev(plotseries$ct)), c(plotseries[[idx+1]], rev(plotseries[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
}

# maximum max: apply() row by row, within a time period (not sum of max as was previously)
lines(db.mbs.perinst.max$ct, apply(db.mbs.perinst.max[3:length(db.mbs.perinst.max)],1,max), col=capacityCol.max, type="l", lty=1)

#lines(db.mbs.max$ct, smooth(db.mbs.max[[length(db.mbs.max)]],50), col=capacityCol.max, type="l", lty=1)
#lines(db.mbs.max$ct, db.mbs.max[[length(db.mbs.max)]], col=capacityCol.max, type="l", lty=1)

#printServerCapacity(model=targetServer$model,resource="diskgbs",servers=c(3,7),scale=1024 ,col=80)   # disk given in gb scale to mb for plot
#printServerCapacity(model=targetServer$model,resource="flashgbs",servers=c(1,2,3,7),scale=1024 ,col="slateblue1")   # disk given in gb scale to mb for plot
#printServerCapacity(model=targetServer$model,resource="Compute Server",servers=c(1,2),capacity=7000, col=capacityCol)   # disk given in gb scale to mb for plot

#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=12500,util=1.0,scale=2,endtext = "This Years Demand - 12,500", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=35500,util=1.0,scale=2,endtext = "Next Years Demand - 35,500", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=44250,util=1.0,scale=2,endtext = "Next Years Demand + 2G Tracing- 44,250 ", autotext=FALSE)

legend('topright', c("highest 15sec peak sample",rev(legendlist)) , col=c("orange",rev(legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               
#legend('topright', c("Sum of 15sec Maximums",rev(legendlist)) , col=c("orange",rev(legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }


#
# REDO
#

db.iops.redo<-cumulator.df(startdate,period)
db.mbs.redo<-cumulator.df(startdate,period)
db.mbs.redo.max<-cumulator.df(startdate,period)

initLegend()
legendcol<-NULL
legendlist<-NULL

for (db in dblist) {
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
    
    host_name<-instlist[instlist$dbname==db & instlist$instances==instno,"host_name"]
    dbinst<-paste(db,instno,sep="_")
    
    db.iops.redo<-addTotal(db.iops.redo, agg.metric("redo_iops_avg"), 1, dbinst, TRUE)
    db.mbs.redo<-addTotal(db.mbs.redo, agg.metric("redo_bytes_avg"),  1/mb, dbinst, TRUE)
    db.mbs.redo.max<-addTotal(db.mbs.redo.max, agg.metric("redo_bytes_max"),  1/mb, dbinst, TRUE)
    graphcol<-c(graphcol,colidx)  # 
    
  } # instances loop
  
  legendlist[idx]<-db
  legendcol<-c(legendcol,colidx)
  idx<-idx+1
  colidx<-colidx%%numcolours+1 # change colour every DB
  
} # db loop

graphcol<-graphcol[-1]
### ======================================================================================
#   Plotting - 
### ======================================================================================

filepreffix<-paste(testname,opfmt,"redo-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

measure<-"avg"
plotTitle<-paste(testname, "REDO MB/s Cumulative Profile - ",ifelse(measure=="max","sum of max 15s samples","1 hour averages"))
scale=1   # easy scaling
ioMax<-axes.max(max(db.mbs.redo.max[,ncol(db.mbs.redo.max)])) 

drawPlotArea(ioMax/scale,"MB/s",title=plotTitle)

plotseries<-if(measure=="max") { plotseries<-db.mbs.redo.max} else { plotseries<-db.mbs.redo }   # ifelse construct creates a list not a copy of the data.frame!

for (idx in c(1:(length(plotseries)-2)) ) {
  polygon( c(plotseries$ct, rev(plotseries$ct)), c(plotseries[[idx+1]], rev(plotseries[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
}

#lines(db.mbs.redo.max$ct, smooth(db.mbs.redo.max[[length(db.mbs.redo.max)]],50), col=capacityCol.max, type="l", lty=1)
lines(db.mbs.redo.max$ct, db.mbs.redo.max[[length(db.mbs.redo.max)]], col=capacityCol.max, type="l", lty=1)
#printServerCapacity(model=targetServer$model,resource="Redo",servers=c(1,2,3,4),capacity=400, col=capacityCol,endtext = "Exadata Redo /db instance", autotext = FALSE)   # disk given in gb scale to mb for plot

legend('topright', c("Sum of 15sec Maximums",rev(legendlist)) , col=c(capacityCol.max,rev(legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
# SQLNet
#

db.net.avg <-cumulator.df(startdate,period)
db.net.max <-cumulator.df(startdate,period)

initLegend()
legendcol<-NULL
legendlist<-NULL

for (db in dblist) {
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
    
    host_name<-instlist[instlist$dbname==db & instlist$instances==instno,"host_name"]
    dbinst<-paste(db,instno,sep="_")
    
    db.net.avg<-addTotal(db.net.avg  , agg.metric("sqlnet_avg"),  1/mb, dbinst, TRUE)
    db.net.max<-addTotal(db.net.max  , agg.metric("sqlnet_max"),  1/mb, dbinst, TRUE)
    graphcol<-c(graphcol,colidx)  # 
    
  } # instances loop
  
  legendlist[idx]<-db
  legendcol<-c(legendcol,colidx)
  idx<-idx+1
  colidx<-colidx%%numcolours+1 # change colour every DB
  
} # db loop

graphcol<-graphcol[-1]

filepreffix<-paste(testname,opfmt,"sqlnet-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

measure<-"avg"
ioMax<-axes.max(max(db.net.max[,ncol(db.net.max)])) 
#ioMax<-20
plotTitle<-paste(testname,"SQLNet (Client) Cumulative Profile - ","1 hour averages")
scale=0.1   # easy scaling, convert MB to Mb
drawPlotArea(ioMax/scale,"Mb/s",title=plotTitle)

plotseries<-if(measure=="max") { plotseries<-db.net.max  } else { plotseries<-db.net.avg }   # ifelse construct creates a list not a copy of the data.frame!

# convert MB to Mb, use x10
for (idx in c(1:(length(plotseries)-2)) ) {
  polygon( c(plotseries$ct, rev(plotseries$ct)), c(plotseries[[idx+1]], rev(plotseries[[idx+2]]))/scale,col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
}

#lines(db.net.max$ct, smooth(db.net.max[[length(db.net.max)]],50)*10, col=capacityCol.max, type="l", lty=1)
lines(db.net.max$ct, db.net.max[[length(db.net.max)]]/scale, col=capacityCol.max, type="l", lty=1)
#printServerCapacity(model=targetServer$model,resource="Client Network",servers=c(1,2,3,4),util=0.5,capacity=1000, col=capacityCol,endtext = "1Gb/s Interface")   # disk given in gb scale to mb for plot

legend('topright', c("Sum of 15sec Maximums",rev(legendlist)) , col=c(capacityCol.max,rev(legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }


#
# plot DB time ratio
#

filepreffix<-paste(testname,opfmt,"dbtime-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("dbtime","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
# plot Waits
#

waitclasses<-data.frame(title=c('DB CPU','DB CPU Wait','Scheduler','User I/O','System I/O','Concurrency'
                                ,'Application','Commit','Configuration','Administrative','Network','Queuing','Cluster','Other','Idle','DB Time')
                        ,prefix=c('db_cpu','db_cpu_wait','scheduler','user_io','system_io','concurrency','application','commit'
                                  ,'config','administrative','network','queuing','cluster','other','idle','db_time')
                        ,col=c("#00c600","#84f784","#cef7ce","#004ade","#0094e7","#8c1800","#bd2908"
                               ,"#e76600","#633908","#736b4a","#949473","#bdb5a5","#cebdad","#ef6ba5","plum1","seagreen4"))

wclasses<-c('DB CPU','DB CPU Wait','Scheduler','User I/O','System I/O','Concurrency','Application','Commit','Configuration'
            ,'Administrative','Network','Queuing','Cluster','Other')

wclass.prefix<-c('db_cpu','scheduler','user_io','system_io','concurrency','application','commit'
                 ,'config','administrative','network','queuing','cluster','other','idle','db_time')

# Do a single summary of each database and use in the ploting loop
agglist<-paste(wclass.prefix,"wait_time",sep="_")  #agglist<-c("concurrency_wait_time","user_io_waits")
allwaits<-NULL

# aggregate the waits for each of the databases into one large waits data frame
db<-dblist[1]
for (db in dblist) {
  waits<-get(paste("waits.",db,sep=""))
  waits<-filterTime(waits)
  allwaits<-rbind(allwaits,aggregate(waits[,agglist],by=list(ct=date.round.hr(waits$ct),dbname=waits$dbname,inst=waits$inst), FUN=sum, na.rm=TRUE))
#aggwaits<-aggregate(waits[,agglist],by=list(ct=date.round.hr(waits$ct),dbname=waits$dbname,inst=waits$inst), FUN=sum, na.rm=TRUE)
}


createNamedPalette('oem',FALSE)

initLegend()
legendlist<-NULL
legendcol<-NULL


filepreffix<-paste(testname,opfmt,"wait-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

plotTitle<-"Time Profile"
#drawPlotArea(cpuMax*3,"Time (s)",title=plotTitle,startdate,period)
drawPlotArea(cpuMax*2,"Time (s)",title=plotTitle,startdate)
scale<-1000000*3600 # measures are in uS/hr (hourly samples), scale for secs/sec

class.by.db<-data.frame(ct=seq(startdate,enddate,by="hour"),prev=c(0),curr=c(0))
class.by.db.save<-data.frame(ct=seq(startdate,enddate,by="hour"),prev=c(0),curr=c(0))

agglist<-agglist[!agglist %in% c("system_io_wait_time","idle_wait_time","db_time_wait_time")]
agglist<-agglist[!agglist %in% c("idle_wait_time","db_time_wait_time")]
for (wclass in agglist) {  # list of waits, but not idle time c('user_io_wait_time','system_io_wait_time')
  #for (wclass in c("db_cpu_wait_time","user_io_wait_time")) {  # list of waits c('user_io_wait_time','system_io_wait_time')

  # add db loop - 
    
for (db in dblist) {
    # all the waits are already included in the allwaits collection
  
  for (inst in instlist[instlist$dbname==db,"inst"]) {
    
    index<-class.by.db$ct %in% allwaits[allwaits$dbname==db & allwaits$inst==inst,"ct"]  # where the waits for this db/inst are found
    print(paste("len idx",length(index==TRUE),"max time",max(allwaits[index,"ct"])))
    # save old current into previous & add the delta into the curr field
    class.by.db[index,'prev']<-class.by.db[index,'curr']
    class.by.db[index,'curr']<-class.by.db[index,'prev']+allwaits[allwaits$dbname==db & allwaits$inst==inst,wclass]
    # debug CPU waits
    wsave.name<-tolower(paste(wclass,db,inst,sep="-"))
    class.by.db.save[wsave.name]<-class.by.db['curr']
    # NOTE: can use colours directly without having to create a palette and reference the palette
    colidx<-which(tolower(palette()) == waitclasses[sub("_wait_time","",wclass)==waitclasses$prefix,"col"])   # look up the colour
    #colidx<-waitclasses[sub("_wait_time","",wclass)==waitclasses$prefix,"col"]   # look up the colour
    
    polygon(c(class.by.db$ct, rev(class.by.db$ct)) , c(class.by.db$prev, rev(class.by.db$curr))/scale, col=colidx+alpha05,border=colidx+alpha05,lwd=0.2) #wclasses.col[idx-2], lwd=0.3) 
    
  }
}
  #colidx<-colidx+1   # reply on agg in colour order. set to aggregate number 
  #legendcol<-c(legendcol,colidx)
  #legendlist<-c(legendlist,waitclasses[sub("_wait_time","",wclass)==waitclasses$prefix,"title"])
  legendlist[idx]<-sub("_wait_time","",wclass)
  legendcol<-c(legendcol,colidx)
  idx<-idx+1
  
  
}

legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.75, lty=c(1), lwd=c(2) )                               


if (save.pngs) { dev.off() }


#
# Extras
#

#createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8,plotbar=FALSE)
createRampPalette(rampcols=namedCols("capacity"),ramplength=8,plotbar=FALSE)
filepreffix<-paste(testname,opfmt,"phyrd_blks-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("phyrd_blks","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
#
#

#createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8,plotbar=FALSE)
createRampPalette(rampcols=namedCols("capacity"),ramplength=8,plotbar=FALSE)
filepreffix<-paste(testname,opfmt,"cell_io_bytes-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("cell_io_bytes","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }


#
#
#
createRampPalette(rampcols=namedCols("capacity"),ramplength=8,plotbar=FALSE)
filepreffix<-paste(testname,opfmt,"ltss-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("ltss","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
#
#
createRampPalette(rampcols=namedCols("capacity"),ramplength=8,plotbar=FALSE)
filepreffix<-paste(testname,opfmt,"pxops-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("pxops","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
#
#
createRampPalette(rampcols=namedCols("capacity"),ramplength=8,plotbar=FALSE)
filepreffix<-paste(testname,opfmt,"aps-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("aps","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
#
#
createRampPalette(rampcols=namedCols("capacity"),ramplength=8,plotbar=FALSE)
filepreffix<-paste(testname,opfmt,"ass-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("ass","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }



#
#
#

filepreffix<-paste(testname,opfmt,"phyr_blks-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("phyr_blks","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
#
#

filepreffix<-paste(testname,opfmt,"phyr_bytes-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("phyr_bytes","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
#
#

filepreffix<-paste(testname,opfmt,"ltss-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("ltss","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
#
#
filepreffix<-paste(testname,opfmt,"pga-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("pga_bytes","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
#
#
filepreffix<-paste(testname,opfmt,"exe-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("exe","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
#
#

#
#
#
filepreffix<-paste(testname,opfmt,"sqlsrv-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

lgd<-metric.plot("sqlsrv","avg",save.pngs = FALSE,p.legend=FALSE)
legend('topright', rev(as.character(lgd$legendlist)), col=rev(as.character(lgd$legendcol)), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

#
#
#


nf <- layout(matrix(c(1,2),2,1,byrow=TRUE), c(3,3), c(1,1), TRUE)
layout.show(nf)

axes.max(metrics.ORBIP$ass_max)
createRampPalette(rampcols=c("cornflower blue","orange","springgreen3","orange3","firebrick2"),ramplength=7)
createRampPalette(rampcols=c("cornflower blue","springgreen3","orange","firebrick2"),ramplength=8,plotbar=FALSE)

numcolours<-length(dblist)+2
createRampPalette(namedCols("capacity"),ramplength=numcolours)


metric.plot("phyr_blks","avg", p.dblist=c("PRBRM","PRCRM"), save.pngs = FALSE)
#,p.dblist=c("NLOLEP01","BP0")

# list exclusoin technique
dblist[!dblist %in% c("BTPRCAT","CUSDPP")]

numcolours<-length(dblist)+2
createRampPalette(namedCols("capacity"),ramplength=7)
createRampPalette(namedCols("capacity"),ramplength=numcolours)
createRampPalette(rev(coltheory(160,"analogous",w=40)),ramplength=22 )

metric.plot("pga_bytes","avg", save.pngs = FALSE,p.img=img)
metric.plot("pga_bytes","avg", save.pngs = FALSE,p.img=img,p.dblist=c("NLOLEP01"))
metric.plot("pga_bytes","avg", save.pngs = FALSE,p.img=img,p.dblist=dblist[dblist!="NLOLEP01"])

smalldb<-c("BTPRCAT","CUSDPP","DMORT1B","DQORT1B","DQPRD1B","ICTORT1B"
           ,"ICTPRD1B","LNDCUCSC","LNDCVCTR","LNDCVSRM","LNDCVSSO","LNDCVVUM"
           ,"OBDCVCTR","OBDCVSRM","OBDCVSSO","OBDCVVUM","POFDBP","PPIP"
           ,"RCATL1","SISP","SMBDB","SSPDBP")


metric.plot("cpu","avg", save.pngs = FALSE,p.img=img,p.dblist=dblist[!dblist %in% smalldb])
metric.plot("cpu","avg", save.pngs = FALSE,p.img=img,p.dblist=dblist[ dblist %in% smalldb])

metric.plot("io_mb","avg", save.pngs = TRUE,p.img=img,p.dblist=dblist[!dblist %in% smalldb])
metric.plot("io_mb","avg", save.pngs = TRUE,p.img=img,p.dblist=dblist[ dblist %in% smalldb])

metric.plot("cpu","avg", save.pngs = TRUE,p.img=img,p.dblist=c("NLOLEP01"))
metric.plot("cpu","avg", save.pngs = TRUE,p.img=img,p.dblist=dblist[dblist!="NLOLEP01"])

metric.plot("exe","avg", save.pngs = TRUE,p.img=img,p.dblist=c("NLOLEP01"))
metric.plot("calls","avg", save.pngs = TRUE,p.img=img,p.dblist=c("NLOLEP01"))
metric.plot("txn","avg", save.pngs = TRUE,p.img=img,p.dblist=c("NLOLEP01"))
metric.plot("aas","avg", save.pngs = TRUE,p.img=img,p.dblist=c("NLOLEP01"))

metric.plot("iops","avg", save.pngs = FALSE)
metric.plot("ltss","avg", save.pngs = FALSE)
metric.plot("phyr_iops","avg", save.pngs = FALSE)
metric.plot("phyrd_blks","avg", save.pngs = FALSE)
metric.plot("phyr_blks","avg", save.pngs = FALSE)
metric.plot("phyw_iops","avg", save.pngs = FALSE)

#metric.plot("blkc","avg", save.pngs = FALSE)
#metric.plot("blkg","avg", save.pngs = FALSE)

metric.plot("phyr_blks","avg", p.dblist=c("PRBRM","PRCRM"), save.pngs = FALSE)
metric.plot("phyr_iops","avg", p.dblist=c("PRBRM","PRCRM"), save.pngs = FALSE)

metric.plot("blkw","avg", p.dblist=c("PRBRM","PRCRM"), save.pngs = FALSE)
metric.plot("phyw_blks","avg", p.dblist=c("PRBRM","PRCRM"), save.pngs = FALSE)

#metric.plot("phyw_iops","avg", p.dblist=c("PRBRM","PRCRM"), save.pngs = FALSE)

metric.plot("cpu","avg", p.dblist=c("BICRP1"), save.pngs = FALSE, p.img=imageSize(ratio.name="root3"))
metric.plot("cpu","avg", p.dblist=c("BIDWP1"), save.pngs = FALSE)
metric.plot("cpu","avg", p.dblist=c("BIEDP1"), save.pngs = FALSE)
metric.plot("cpu","avg", p.dblist=c("BIMTP1"), save.pngs = FALSE)
metric.plot("cpu","avg", p.dblist=c("BIODP1"), save.pngs = FALSE)
metric.plot("txn","max", p.dblist=c("BIODP1"), save.pngs = FALSE)
metric.plot("cpu","avg", p.dblist=c("BIVGP1"), save.pngs = FALSE)
metric.plot("cpu","avg", save.pngs = FALSE)

metric.plot("iops","avg", p.dblist=c("PRBRM","PRCRM"), save.pngs = FALSE)
metric.plot("ltss","avg", p.dblist=c("PRBRM","PRCRM"), save.pngs = FALSE)

metric.plot("ltss","avg", save.pngs = FALSE)

metric.plot("cell_io_mbs","avg", save.pngs = TRUE)


metric.plot("ltss","avg",p.dblist=c("PRCRM"), save.pngs = TRUE)
metric.plot("ltss","avg",p.dblist=c("PRBRM"), save.pngs = TRUE)
metric.plot("ltss","max", save.pngs = FALSE)
metric.plot("iops","avg", save.pngs = FALSE)
metric.plot("dbtime","avg",save.pngs = FALSE)
metric.plot("time_ratio","avg",save.pngs = FALSE,p.stack=FALSE)
metric.plot("wait_ratio","avg",save.pngs = FALSE,p.stack=FALSE)
metric.plot("host_cpuutil","avg",save.pngs = FALSE,p.stack=FALSE)

metric.plot("txn","avg",save.pngs = TRUE)
metric.plot("exe","avg", p.dblist=c("BP0"),save.pngs = FALSE)
metric.plot("aas","avg", p.dblist=c("NLOLEP01"),save.pngs = FALSE)
metric.plot("dbtime","avg",p.dblist=c("PRBRM","PRCRM"),save.pngs = FALSE)
metric.plot("io_mb","avg",p.dblist=c("PRBRM","PRCRM"),save.pngs = FALSE)
metric.plot("iops","avg",save.pngs = FALSE)
metric.plot("io_mb","avg",save.pngs = FALSE)
metric.plot("io_mb","max",ymax=3000,save.pngs = FALSE,p.stack = FALSE)
metric.plot("iops","avg",p.dblist=c("PRBRM","PRCRM"),save.pngs = FALSE)
metric.plot("cell_io_bytes","avg",p.dblist=c("PRBRM","PRCRM"))
metric.plot("sqlsrv","avg",ymax = 1000)

metric.plot("phyw_blks","avg",p.dblist=c("PRBRM"))

metric.plot("bhr","avg",ymax=120,p.dblist=c("PRBRM","PRCRM","PROSM724"),p.stack=FALSE,save.pngs = FALSE)
metric.plot("bhr","avg",ymax=120,p.dblist=c("PROSM724"),p.stack=FALSE,save.pngs = FALSE)
metric.plot("bhr","avg",ymax=120,p.dblist=c("PRBRM","PRCRM"),p.stack=FALSE,save.pngs = FALSE)

metric.plot("blk_ms","avg",ymax=30,p.dblist=c("PRBRM","PROSM724"),save.pngs = FALSE,p.stack=FALSE)
metric.plot("blk_ms","avg",ymax=100,p.dblist=c("PROSM724"),p.stack=FALSE)

metric.plot("blk_ms","avg",ymax=10,p.stack=FALSE)

metric.plot("ltss","avg",save.pngs = TRUE)
metric.plot("exe","avg",save.pngs = FALSE)
metric.plot("io_mb","avg",save.pngs = FALSE)

metric.plot("ltss","avg",ymax=NULL,p.dblist=c("PRBRM"),p.stack=TRUE,save.pngs = FALSE)
metric.plot("exe","avg",ymax=NULL,p.dblist=c("PRBRM"),p.stack=TRUE,save.pngs = FALSE)
metric.plot("exe","avg",ymax=NULL,p.stack=TRUE,save.pngs = FALSE)

metric.plot("ltss","avg",ymax=NULL,p.dblist=c("PROSM724"),p.stack=TRUE,save.pngs = TRUE)
metric.plot("blk_ms","avg",ymax=100,p.dblist=c("PROSM724"),p.stack=FALSE,save.pngs = TRUE)

metric.plot("time_ratio","avg",ymax=120,p.dblist=c("PROSM724"),p.stack=FALSE,save.pngs = FALSE)
metric.plot("time_ratio","avg",ymax=120,p.dblist=c("PRBRM"),p.stack=FALSE,save.pngs = FALSE)
metric.plot("time_ratio","avg",ymax=120,p.dblist=c("PRCRM"),p.stack=FALSE,save.pngs = FALSE)
metric.plot("wait_ratio","avg",ymax=120,p.dblist=c("PRCRM"),p.stack=FALSE,save.pngs = FALSE)
metric.plot("dbtime","avg",ymax=NULL,p.dblist=c("PRCRM"),p.stack=TRUE,save.pngs = FALSE)

metric.plot("time_ratio","avg",ymax=120,p.dblist=dblist,p.stack=FALSE,save.pngs = FALSE)

metric.plot("txn","avg")
metric.plot("txn","avg")
metric.plot("phyr_bytes","avg")
metric.plot("phyw_bytes","avg")

metric.plot("txn","avg")
metric.plot("calls","avg")
metric.plot("exe","avg")
metric.plot("sqlnet","avg")
metric.plot("dbtime","avg")
metric.plot("iops","avg",p.dblist=dblist)
metric.plot("io_mb","avg")
metric.plot("dbtime","avg")
metric.plot("cell_io_bytes","avg")
metric.plot("logons","avg")
metric.plot("aas","max")
metric.plot("blk_ms","avg",FALSE,200)

createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8)

metric.plot("logons","avg",FALSE,p.dblist=c("ORBIP","PRBRM","PROAM"))
metric.plot("logons","max")


# =============================================================================================
#
# GRAPHS GOOD TO HERE
#
#
# =============================================================================================



#
# Generic Metric Plot
#



# **********************************************************************************************
# 
# DEVLOPMENT IDEAS
#
# **********************************************************************************************

# =============================================================
#  OS CPU breakdown - waits analysis, IO exhaustion, CPU spent on IO (proxy with sys)
#


createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8)
capacityCol.max<-rgb(255,165,0,125,maxColorValue = 255)   # orange 50% alpha
#capacityCol="goldenrod4"
capacityCol="steelblue4"

img<-imageSize()                                         # Original (default)
img<-imageSize(ratio.name="1x3",width=1200,res=100)    # Wide
img<-imageSize(ratio.name="3x4",width=1200,res=140)    # PPT - higher res increases size of fonts
img<-imageSize(ratio.name="root3",width=1200,res=100)  # Wider Ratio for reports (save vertical space) 
#res<-100   #  default   (width=1200)
#res<-140   # use for PPT images (readable on a page on) on width=1200

opfmt<-img$name

filepreffix<-paste(testname,serverModel,"host-cpu-breakdown-",sep="-")
pngfile=paste(outputdir,filepreffix,"profile.png",sep="")
if (save.pngs) { png(file=pngfile,width=2000,height=1500, res=100) }

measure<-"avg"
plotTitle<-paste(testname, "Host CPU breakdown")
scale=1   # easy scaling

hostMax<-120   #  calculate as a percentage
drawPlotArea(hostMax/scale,paste("% CPU (",os$num_cpus[1]," threads)",sep=""),title=plotTitle)

with(os,lines(ct,d.usr/(3600*num_cpus), col=3, type='l', lty=1))
with(os,lines(ct,d.sys/(3600*num_cpus), col=8+alpha05, type='l', lty=1))
with(os,lines(ct,d.busy/(3600*num_cpus), col=7+alpha05, type='l', lty=1))
with(os,lines(ct,d.idle/(3600*num_cpus), col=1+alpha05, type='l', lty=1))
#with(os,lines(ct,d.iowait/(3600*num_cpus), col=5, type='l', lty=1))

legend('topright', c("usr","sys","busy","idle") , col=c(4,8+alpha05,7+alpha05,1+alpha05), cex=0.75, lty=c(1), lwd=c(2) )                               

if (save.pngs) { dev.off() }

# =============================================================
#  IO breakdown graphs
#

### ======================================================================================
#   IO Breakdown
#   Plotting - Magnified wrt Flash
### ======================================================================================

createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=16)
#createRampPalette(rampcols=c("blue","green"),ramplength=8)

filepreffix<-paste(testname,serverModel,"io-breakdown-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=2000,height=1500, res=100) }

nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
#par(oma=c(5,4,4,2)) # default
par(oma=c(1,1,1,1)) # default
par(mar=c(5,6,6,5))


db.iops.max<-cumulator.df(startdate)
db.iops.avg<-cumulator.df(startdate)
db.mbps.max<-cumulator.df(startdate)
db.mbps.avg<-cumulator.df(startdate)

initLegend()
legendcol<-NULL
legendlist<-NULL

for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  os<-get(paste("os.",db,sep=""))
  sga<-get(paste("sga.",db,sep=""))
  
  # file will be for one db only (source AWR repository)
  db_name<-as.character(unique(metrics$dbname))
  instances<-instlist[instlist$dbname==db_name,"inst"]
  
  # writes
  for (instno in instances) {
    print(paste("instance",instno,sep=" "))
    host_name<-instlist[instlist$dbname==db_name & instlist$inst==instno,"host_name"]
    dbinst<-paste(db_name,instno,sep="_")
    
    db.iops.max<-addTotal(db.iops.max, agg.metric("phyw_iops_max"), 1, paste(dbinst,"write",sep="-"), TRUE)
    db.iops.avg<-addTotal(db.iops.avg, agg.metric("phyw_iops_avg"), 1, paste(dbinst,"write",sep="-"), TRUE)
    db.mbps.max<-addTotal(db.mbps.max, agg.metric("phyw_bytes_max"), 1/mb, paste(dbinst,"write",sep="-"), TRUE)
    db.mbps.avg<-addTotal(db.mbps.avg, agg.metric("phyw_bytes_avg"), 1/mb, paste(dbinst,"write",sep="-"), TRUE)
    
    graphcol<-c(graphcol,colidx)  # colour per instance
    #colidx<-colidx%%numcolours+1
    
  } # instances loop

  legendlist[idx]<-paste(db_name,"- DB Write max")
  idx<-idx+1
  legendlist[idx]<-paste(db_name,"- DB Write avg")
  idx<-idx+1
  legendcol<-c(legendcol,colidx,colidx) # 2 titles
  #graphcol<-c(graphcol,colidx,colidx)  # 2 metrics
  
  colidx<-colidx%%numcolours+1  #  change graph colour read/write
  
  # reads
  for (instno in instances) {
    print(paste("instance",instno,sep=" "))
    host_name<-instlist[instlist$dbname==db_name & instlist$inst==instno,"host_name"]
    dbinst<-paste(db_name,instno,sep="_")
    
    db.iops.max<-addTotal(db.iops.max, agg.metric("phyr_iops_max"), 1, paste(dbinst,"read",sep="-"), TRUE)
    db.iops.avg<-addTotal(db.iops.avg, agg.metric("phyr_iops_avg"), 1, paste(dbinst,"read",sep="-"), TRUE)
    db.mbps.max<-addTotal(db.mbps.max, agg.metric("phyr_bytes_max"), 1/mb, paste(dbinst,"read",sep="-"), TRUE)
    db.mbps.avg<-addTotal(db.mbps.avg, agg.metric("phyr_bytes_avg"), 1/mb, paste(dbinst,"read",sep="-"), TRUE)
    
    graphcol<-c(graphcol,colidx)  # colour per instance
    
  } # instances loop
  
  legendlist[idx]<-paste(db_name,"- DB Read max")
  idx<-idx+1
  legendlist[idx]<-paste(db_name,"- DB Read avg")
  idx<-idx+1
  legendcol<-c(legendcol,colidx,colidx)
  #graphcol<-c(graphcol,colidx,colidx)
  #colidx<-colidx%%numcolours+1
  colidx<-colidx%%numcolours+1  #  change graph colour read/write
  
} # db loop


# ===================================================
# IOPS read/write wrt FLASH
#

measure<-"avg"
plotTitle<-paste(testname, " IOPS (",measure,") Read/Write Profile - wrt Flash",sep="")
scale=1   # easy scaling

ioMax<-axes.max(max(db.iops.max[,ncol(db.iops.max)])) 

drawPlotArea(ioMax/scale,"IOPS",plotTitle)

#for (idx in c(1:(length(db.iops.max)-2)) ) {
#  lines(db.iops.max$ct, db.iops.max[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
#}

plotseries<-if(measure=="max") { plotseries<-db.iops.max  } else { plotseries<-db.iops.avg }   # ifelse construct creates a list not a copy of the data.frame!
for (idx in c(3:(length(plotseries))) ) {
  polygon( c(plotseries$ct, rev(plotseries$ct)), c(plotseries[[idx-1]], rev(plotseries[[idx]])),col=graphcol[idx-2]+alpha05,border=graphcol[idx]+alpha05)
}

printServerCapacity(model=targetServer$model,resource="flashiops",util=0.2,servers=c(1,3,7),col=capacityCol )
#printServerCapacity(model=targetServer$model,resource="diskiops",servers=c(14),col=capacityCol )
legend('topright', rev(legendlist[c(TRUE,FALSE)]) , col=rev(legendcol[c(TRUE,FALSE)]), cex=0.75, lty=c(1), lwd=c(3) )                               

# ================================================
# Plot wrt Flash
#

measure<-"avg"
plotTitle<-paste(testname, " MB/s (",measure,") Read/Write Profile ",sep="")
scale=1   # easy scaling

ioMax<-axes.max(max(db.iops.max[,ncol(db.iops.max)])) 

ioMax<-axes.max(db.mbs.r.avg[,ncol(db.mbs.r.avg)]+db.mbs.w.avg[,ncol(db.mbs.w.avg)])


drawPlotArea(ioMax/scale,"MB/s",plotTitle)

#for (idx in c(1:(length(db.iops.max)-2)) ) {
#  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
#  lines(db.iops.max$ct, db.iops.max[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
#}


#
# writes then reads
#


if(measure=="max") { plotseries.r<-db.mbs.r.max  } else { plotseries.r<-db.mbs.r.avg }   # ifelse construct creates a list not a copy of the data.frame!
if(measure=="max") { plotseries.w<-db.mbs.w.max  } else { plotseries.w<-db.mbs.w.avg }   # ifelse construct creates a list not a copy of the data.frame!

polygon( c(plotseries.r$ct, rev(plotseries.r$ct)), c(plotseries.r$base, rev(plotseries.r[,ncol(plotseries.r)])),col=1+alpha05,border=1+alpha05)
polygon(  c(plotseries.w$ct, rev(plotseries.w$ct))
        , c(plotseries.r[,ncol(plotseries.r)], rev(plotseries.r[,ncol(plotseries.r)] + plotseries.w[,ncol(plotseries.w)]))
        ,col=3+alpha05,border=3+alpha05)


for (idx in c(1:(length(plotseries.r)-2)) ) {
  polygon( c(plotseries$ct, rev(plotseries.r$ct)), c(plotseries.r[[idx+1]], rev(plotseries.r[[idx+2]])),col=1+alpha05,border=1+alpha05)
}

for (idx in c(1:(length(plotseries)-2)) ) {
  polygon( c(plotseries.w$ct, rev(plotseries.w$ct)), c(plotseries.w[[idx+1]], rev(plotseries.w[[idx+2]])),col=1+alpha05,border=1+alpha05)
}

printServerCapacity(model=targetServer$model,resource="server IO",capacity=6000,servers=c(2,3,4),col=capacityCol )
#printServerCapacity(model=targetServer$model,resource="diskgbs",scale=1024,servers=c(3,7,14),col=capacityCol )
printServerCapacity(model=targetServer$model,resource="flashgbs",scale=1024,servers=c(3),col=capacityCol )
legend('topright', rev(legendlist[c(TRUE,FALSE)]) , col=rev(legendcol[c(TRUE,FALSE)]), cex=0.75, lty=c(1), lwd=c(3) )                               

# ====================================================
# Plot GB/s wrt DISK
# 

measure<-"avg"
plotTitle<-paste(testname, "MB/s Cumulative Profile")
scale=1   # easy scaling
drawPlotArea(12000/scale,"MB/s")

plotseries<-if(measure=="max") { plotseries<-db.mbps.avg  } else { plotseries<-db.mbps.avg }   # ifelse construct creates a list not a copy of the data.frame!
for (idx in c(1:(length(plotseries)-2)) ) {
  polygon( c(plotseries$ct, rev(plotseries$ct)), c(plotseries[[idx+1]], rev(plotseries[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
}

printServerCapacity(model=serverModel,resource="diskiops",servers=c(3,7,14),col="#4309F6" )
printServerCapacity(model=serverModel,resource="flashiops",servers=c(1,2,3,7),col="#4309F6" )
legend('topright', legendlist , col=legendcol, cex=0.65, lty=c(3,1,3,1), lwd=c(1.5,3,1.5,3) )                               

# =============================================================
#
# read write scatter profile
# =============================================================

# don't need to do this everytime, include it here for encapsulation and later flexibility to
# change the drawPlotArea call for different date ranges
# dummy is used outside this
# x=read, y=write
ymax<-1000
xmax<-20000
#xmax<-ymax

dummy<<-data.frame(x=c(0,xmax),y=c(0,ymax)) 

createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8)

filepreffix<-paste(testname,opfmt,"io-rw-profile",sep="-")
pngfile=paste(outputdir,filepreffix,".png",sep="")
if (save.pngs) { png(file=pngfile,width=img$width,height=img$height, res=img$res) }

plotTitle<-paste(testname, "Avg IO Size Profile (1 hour averages)")
plot(dummy , col=1,type="n",ylim=c(0,ymax), xlim=c(0,xmax)
     , xlab="IOPS", ylab="MB/s", main=plotTitle, cex=0.5, cex.lab=0.8, cex.axis=0.8)

# set up the date range for use in the axis
grid( NA,NULL, col = "lightgray", lty = "dotted", lwd = par("lwd"))

readcol<-3+alpha05
writecol<-7+alpha05

#readcol<-9+alpha02
#writecol<-3+alpha02

# WATCH OUT, write idx offset is incremented by the number of instances

idx<-4
for (idx in c(1:((length(db.iops.max)-2)/2)) ) {
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
  lines(db.iops.avg[[idx+2]], db.mbs.avg[[idx+2]], col=readcol, type="p", lty=1, pch=1, cex=0.6)
  lines(db.iops.avg[[idx+3]], db.mbs.avg[[idx+3]], col=writecol, type="p", lty=1, pch=1, cex=0.6)
  #  lines(db.iops.max[[idx+6]], db.iops.max[[idx+2]], col=idx+alpha02, type="p", lty=1, pch=2)
  #  lines(db.wait.ratio$ct, db.wait.ratio[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
  #  lines(db.time$ct, db.time[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
}


lines(c(0,xmax),c(0,xmax*8*1024/mb), col=idx, type="l", lty=2)
lines(c(0,xmax),c(0,xmax*32*1024/mb), col=idx, type="l", lty=2)
lines(c(0,xmax),c(0,xmax*512*1024/mb), col=idx, type="l", lty=2)
lines(c(0,xmax),c(0,xmax*1024*1024/mb), col=idx, type="l", lty=2)

txtrot<-function(iosize,scale=360/(2*pi)) { return ( atan( (xmax*iosize*1024/mb)/ymax)*scale  ) }
#txtrot<-function(iosize) { return ( atan( (xmax*iosize*1024/mb)/xmax)*360/(2*pi)  ) }
#txtpos<-function(iosize) { return ( list(x=0.8*xmax*cos(txtrot(iosize=iosize,1)),y=0.8*ymax*iosize*1024/mb)) }
txtpos<-function(iosize) { return ( list(x=0.8*xmax*cos(txtrot(iosize=iosize,1)),y=0.8*ymax*sin(txtrot(iosize=iosize,1)))) }
#txtrot<-function(iosize) { return ( atan( (1.5*ymax*iosize*1024/mb)/xmax)*360/(2*pi)  ) }

text(txtpos(8), "8k IOs", cex=0.7,adj=c(0,-0.5),col=idx, srt=txtrot(8))
text(txtpos(32), "32k IOs", cex=0.7,adj=c(0,-0.5),col=idx, srt=txtrot(32))
text(txtpos(512), "512k IOs", cex=0.7,adj=c(0,-0.5),col=idx, srt=txtrot(512))
text(txtpos(1024), "1MB IOs", cex=0.7,adj=c(0,-0.5),col=idx, srt=txtrot(1024))

legend('topright', c("Read","Write") , col=c(readcol,writecol), cex=0.65, lty=c(0), lwd=c(1.5), pch=c(1) )                               

if (save.pngs) {dev.off()}


# =============================================================
# IOPS/Size 
# 
# =============================================================

db.io.read.range<-1024^3/numcolours/100
db.io.write.range<-1024^3/numcolours/100

createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=12,plotbar = FALSE)
createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=24)
createBrewerPalette("RdYlBu",18)
createBrewerPalette("RdYlBu")

save.pngs<-TRUE
filepreffix<-paste(testname,"read-size-profile-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
if (save.pngs) { png(file=pngfile,width=1200,height=900, res=140) }

plotTitle<-paste(testname, "CRM Read IOPS 1 hour Samples - Colour coded for Size")
scale=1   # easy scaling
drawPlotArea(12000/scale,"IOPS",title = plotTitle)
# colour items by IO range size

#colrng<-data.frame(col=c(10,9,8,5,4,3,2),r.start=c(0,8,32,128,256,512,1024),r.end=c(8,32,128,256,512,1024,10240),name=c("8k","32k","128k","256k","512k","1M",">1M"))
colrng<-data.frame(col=c(2,3,4,5,8,9,10),r.start=c(0,8,32,128,256,512,1024),r.end=c(8,32,128,256,512,1024,10240),name=c("8k","32k","128k","256k","512k","1M",">1M"))
colrng.r<-data.frame(col=c(12:18),r.start=c(0,8,32,128,256,512,1024),r.end=c(8,32,128,256,512,1024,10240),name=c("8k","32k","128k","256k","512k","1M",">1M"))
colrng.w<-data.frame(col=c(7:1),r.start=c(0,8,32,128,256,512,1024),r.end=c(8,32,128,256,512,1024,10240),name=c("8k","32k","128k","256k","512k","1M",">1M"))

idx<-3
# write , 1,2,3,4, read = 5,6,7,8
for (idx in c(3:(length(db.iops.max)))) {
#for (idx in grep('PRCRM',colnames(db.iops.max)))  { # find all the columns matching a name
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
#  lines(db.iops.max$ct, db.iops.max[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
#  lines(db.iops.max$ct, db.iops.max[[idx+2]], col=100+alpha05, type="l", pch=1, lty=1)
#  lines(db.iops.max$ct, db.iops.max[[2*idx+2]], col=1+alpha05, type="l", pch=1, lty=1)
  #  MBs/IOPS = decimal mb/io, will be typcially <1;  mb/io * 1024 = K/io.  range 8-512
  #  set colour range for 8-512 -  best with a log scale - heavy processing!
  if (grepl('read',colnames(db.iops.max)[idx])) {     # read data
      rw<-TRUE
      #colrng<-colrng.r
      
      s.filter<-(db.iops.avg[[idx]] > 0 & db.mbs.avg[[idx]] > 0)   # miss out 0's
      t.col<-vapply(db.mbs.avg[s.filter,idx]/db.iops.avg[s.filter,idx]*1024,function(x) { colrng$col[(colrng$r.start < x) & (colrng$r.end >=x)] }, FUN.VALUE = numeric(1))
      lines(db.iops.avg$ct, db.iops.avg[[idx]], col=t.col+alpha02, type="p", pch=1, lty=1, cex=0.8)
      
    } else {      # write data
      rw<-FALSE
      #colrng<-colrng.w
      
      #s.filter<-(db.iops.avg[[idx]] > 0 & db.mbps.avg[[idx]] > 0)   # miss out 0's
      #t.col<-vapply(db.mbps.avg[s.filter,idx]/db.iops.avg[s.filter,idx]*1024,function(x) { colrng$col[(colrng$r.start < x) & (colrng$r.end >=x)] }, FUN.VALUE = numeric(1))
      #lines(db.iops.avg$ct, db.iops.avg[[idx]], col=t.col, type="p", pch=1, lty=1, cex=0.8)
      
    }
  
  }


#for (idx in c(1:(length(db.iops.avg)-2)) ) {
#  # polygon( c(db.iops.avg$ct, rev(db.iops.avg$ct)), c(db.iops.avg[[idx+1]], rev(db.iops.avg[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
#  polygon( c(db.iops.avg$ct, rev(db.iops.avg$ct)), c(db.iops.avg[[idx+1]], rev(db.iops.avg[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx])
#}

#printServerCapacity(model=serverModel,resource="diskiops",servers=c(7,14),col="#4309F6" )
legend('topright', legend=colrng$name , col=colrng$col, cex=0.8, lty=c(0), lwd=c(1), pch=c(1) )                 


if (save.pngs) { dev.off() }


### ======================================================================================
#   IO ms Histogram
#
### ======================================================================================

# TODO IOPS-ms
# TODO MB-ms

allIOms<-NULL

# aggregate the waits for each of the databases into one large waits data frame
db<-dblist[1]
for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  metrics<-filterTime(metrics)
  allIOms<-c(allIOms,metrics$blk_ms_avg)
  #allwaits<-rbind(allwaits,aggregate(waits[,agglist],by=list(ct=date.round.hr(waits$ct),dbname=waits$dbname,inst=waits$inst), FUN=sum, na.rm=TRUE))
  #aggwaits<-aggregate(waits[,agglist],by=list(ct=date.round.hr(waits$ct),dbname=waits$dbname,inst=waits$inst), FUN=sum, na.rm=TRUE)
}

hist(allIOms[allIOms<1],breaks=40,col=1)
hist(allIOms[allIOms<2],breaks=40,col=1)
hist(allIOms[allIOms<10],breaks=40,col=1)
hist(allIOms[allIOms<20],breaks=40,col=1+alpha05,border="#FFFFFF",fg=1,col.axis=1,col.lab=6,col.main=6,main="IO mS < 20mS")
hist(allIOms[allIOms<10],breaks=40,col=1+alpha05,border="#FFFFFF",fg=1,col.axis=1,col.lab=6,col.main=6,main="IO mS < 10mS")
hist(allIOms[allIOms<1],breaks=40,col=1+alpha05,border="#FFFFFF",fg=1,col.axis=1,col.lab=6,col.main=6,main="IO mS < 1mS")
hist(allIOms[allIOms<2],breaks=40,col=1+alpha05,border="#FFFFFF",fg=1,col.axis=1,col.lab=6,col.main=6,main="IO mS < 2mS")

### ======================================================================================
#   CPU/DBTime
#
### ======================================================================================


db.cpu.ratio<-data.frame(ct=startdate+(seq(from=0,to=3600*24*14,by=3600)),base=c(0))
db.wait.ratio<-data.frame(ct=startdate+(seq(from=0,to=3600*24*14,by=3600)),base=c(0))
db.time<-data.frame(ct=startdate+(seq(from=0,to=3600*24*14,by=3600)),base=c(0))

initLegend()

for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  os<-get(paste("os.",db,sep=""))
  sga<-get(paste("sga.",db,sep=""))
  
  # file will be for one db only (source AWR repository)
  db_name<-as.character(unique(metrics$dbname))
  instances<-instlist[instlist$dbname==db_name,"inst"]
  
  # writes
  for (instno in instances) {
    print(paste("instance",instno,sep=" "))
    host_name<-instlist[instlist$dbname==db_name & instlist$inst==instno,"host_name"]
    dbinst<-paste(db_name,instno,sep="_")
    
    db.cpu.ratio<-addTotal(db.cpu.ratio, agg.metric("time_ratio_avg"), 1, paste(dbinst,"cpu-ratio",sep="-"), FALSE)
    db.wait.ratio<-addTotal(db.wait.ratio, agg.metric("wait_ratio_avg"), 1, paste(dbinst,"wait-ratio",sep="-"), FALSE)
    db.time<-addTotal(db.time, agg.metric("dbtime_avg"), 1, paste(dbinst,"wait-ratio",sep="-"), FALSE)
    
    legendlist[idx]<-paste(db_name," (",instno,") ",host_name)
    idx<-idx+1
    legendcol<-c(legendcol,colidx) # 2  change colour per instance
    
    graphcol<-c(graphcol,colidx)  # change colour per instance
    colidx<-colidx%%numcolours+1
    
  } # instances loop
  
} # db loop

legendcol<-legendcol[-2]
graphcol<-graphcol[-2]

plotTitle<-paste(testname, "DB Time:CPU Ratio")
scale=1   # easy scaling
drawPlotArea(150/scale,"Time Ratio")
idx<-1
for (idx in c(1:(length(db.cpu.ratio)-2)) ) {
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
#  lines(db.cpu.ratio$ct, smooth(db.cpu.ratio[[idx+2]],70), col=graphcol[idx]+alpha05, type="l", lty=1)
  lines(db.cpu.ratio$ct, smooth(db.cpu.ratio[[idx+2]],70), col=1+alpha02, type="l", lty=1)
  #  lines(db.wait.ratio$ct, db.wait.ratio[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
#  lines(db.time$ct, db.time[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
}

printServerCapacity(model="DBTime 100% CPU",resource="dbtime",capacity=100, servers=c(1),col="#4309F6" )
legend('topright', legendlist , col=legendcol, cex=0.65, lty=c(1,1,1,1), lwd=c(1.5,1.5,1.5,1.5) )                               

plotTitle<-paste(testname, "DB Time")
scale=1   # easy scaling
drawPlotArea(3000/scale,"Time")
idx<-1
for (idx in c(1:(length(db.cpu.ratio)-2)) ) {
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
#  lines(db.cpu.ratio$ct, db.cpu.ratio[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=1)
  #  lines(db.wait.ratio$ct, db.wait.ratio[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
    lines(db.time$ct, db.time[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=1)
}

printServerCapacity(model="Max CPU",resource="dbtime",capacity=cpuMax, servers=c(1),col="#4309F6" )
legend('topright', legendlist , col=legendcol, cex=0.65, lty=c(1,1,1,1), lwd=c(1.5,1.5,1.5,1.5) )                               

dev.off()

plotTitle<-paste(testname, "DB Time: Wait Ratio")
scale=1   # easy scaling
drawPlotArea(150/scale,"Time Ratio")
idx<-1
for (idx in c(1:(length(db.wait.ratio)-2)) ) {
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
  lines(db.wait.ratio$ct, smooth(db.wait.ratio[[idx+2]],70), col=graphcol[idx]+alpha05, type="l", lty=1)
  #  lines(db.wait.ratio$ct, db.wait.ratio[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
  #  lines(db.time$ct, db.time[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
}

printServerCapacity(model="DBTime 100% CPU",resource="dbtime",capacity=100, servers=c(1),col="#4309F6" )
legend('topright', legendlist , col=legendcol, cex=0.65, lty=c(1,1,1,1), lwd=c(1.5,1.5,1.5,1.5) )                               

# ================================================
# Invetigate IOPS and MB/s differences
# ================================================

#db.cpu.ratio<-data.frame(ct=startdate+(seq(from=0,to=3600*24*14,by=3600)),base=c(0))
#db.wait.ratio<-data.frame(ct=startdate+(seq(from=0,to=3600*24*14,by=3600)),base=c(0))
#db.time<-data.frame(ct=startdate+(seq(from=0,to=3600*24*14,by=3600)),base=c(0))

initLegend()

for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  os<-get(paste("os.",db,sep=""))
  sga<-get(paste("sga.",db,sep=""))
  
  # file will be for one db only (source AWR repository)
  db_name<-as.character(unique(metrics$dbname))
  instances<-instlist[instlist$dbname==db_name,"inst"]
  
  plotTitle<-paste(testname, "IOPS")
  scaleMax<-max(metrics.RANOPDE$iops_avg,metrics.RANOPDE$iops_read_avg,metrics.RANOPDE$iops_write_avg)
  scale=1   # easy scaling
  drawPlotArea(scaleMax/scale,"IOPS")
  
  # writes
  instno<-3
  for (instno in instances) {
    print(paste("instance",instno,sep=" "))
    host_name<-instlist[instlist$dbname==db_name & instlist$inst==instno,"host_name"]
    dbinst<-paste(db_name,instno,sep="_")
    
    metrics.1<-metrics[metrics$inst==1,]
    metrics.2<-metrics[metrics$inst==2,]
    metrics.3<-metrics[metrics$inst==3,]
    metrics.4<-metrics[metrics$inst==4,]

    colidx<-1
    with(metrics.1, lines(ct,smooth(iops_read_avg,200), col=1+alpha05, type="l", lty=1))
    with(metrics.2, lines(ct,smooth(iops_read_avg,100), col=2+alpha05, type="l", lty=1))
    with(metrics.3, lines(ct,smooth(iops_read_avg,100), col=3+alpha05, type="l", lty=1))
    with(metrics.4, lines(ct,smooth(iops_read_avg,100), col=4+alpha05, type="l", lty=1))
    
    with(metrics.1, lines(ct,smooth(iops_write_avg,1000), col=2+alpha05, type="l", lty=1))
    with(metrics.2, lines(ct,smooth(iops_write_avg,100), col=2+alpha05, type="l", lty=1))
    with(metrics.3, lines(ct,smooth(iops_write_avg,100), col=3+alpha05, type="l", lty=1))
    with(metrics.4, lines(ct,smooth(iops_write_avg,100), col=4+alpha05, type="l", lty=1))

    with(metrics.1, lines(ct,iops_read_avg, col=1+alpha05, type="l", lty=1))
    with(metrics.1, lines(ct,iops_write_avg, col=2+alpha05, type="l", lty=1))
    with(metrics.1, lines(ct,iops_read_avg+iops_write_avg, col=3+alpha05, type="l", lty=1))
    with(metrics.1, lines(ct,smooth(iops_read_avg+iops_write_avg,200), col=3+alpha05, type="l", lty=1))
    with(metrics.2, lines(ct,smooth(iops_read_avg+iops_write_avg,100), col=2+alpha05, type="l", lty=1))
    with(metrics.3, lines(ct,smooth(iops_read_avg+iops_write_avg,100), col=3+alpha05, type="l", lty=1))
    with(metrics.4, lines(ct,smooth(iops_read_avg+iops_write_avg,100), col=4+alpha05, type="l", lty=1))
    
    smooth(metrics.3$iops_avg,100)
    head(metrics$iops_avg)
    with(metrics.1, lines(ct,(iops_read_max + iops_write_max) - iops_max , col=3+alpha05, type="l", lty=1))
    with(metrics.1, lines(ct,iops_redo_avg, col=2+alpha05, type="l", lty=1))
    with(metrics.1, lines(ct,smooth(iops_avg,200), col=4+alpha05, type="l", lty=1))
    with(metrics.2, lines(ct,smooth(iops_avg,100), col=2+alpha05, type="l", lty=1))
    with(metrics.3, lines(ct,smooth(iops_avg,100), col=3+alpha05, type="l", lty=1))
    with(metrics.4, lines(ct,smooth(iops_avg,100), col=4+alpha05, type="l", lty=1))
    
    with(metrics.1, lines(ct,smooth(iops_redo_avg,200), col=1+alpha05, type="l", lty=1))
    with(metrics.2, lines(ct,smooth(iops_redo_avg,100), col=2+alpha05, type="l", lty=1))
    with(metrics.3, lines(ct,smooth(iops_redo_avg,100), col=3+alpha05, type="l", lty=1))
    with(metrics.4, lines(ct,smooth(iops_redo_avg,100), col=4+alpha05, type="l", lty=1))
    
    lines(metrics.2$ct,smooth(metrics.2$iops_read_avg,100), col=1+alpha05, type="l", lty=1)
    lines(metrics.3$ct,smooth(metrics.3$iops_read_avg,100), col=1+alpha05, type="l", lty=1)
    lines(metrics.4$ct,smooth(metrics.4$iops_read_avg,100), col=1+alpha05, type="l", lty=1)
    
    colidx<-colidx%%numcolours+1
    lines(metrics[metrics$inst==instno,c("ct","iops_write_avg")], col=2+alpha05, type="l", lty=1)
    lines(metrics[metrics$inst==instno,c("ct","iops_write_avg")], col=colidx+alpha05, type="l", lty=1)
    
    
    with(metrics[metrics$inst==instno,c("ct","iops_read_avg","iops_write_avg")]
         ,   lines(ct,iops_read_avg+iops_write_avg,col=3+alpha05, type="l", lty=1)
    )
    
    lines(metrics[metrics$inst==instno,c("ct","iops_read_avg")], col=colidx+alpha05, type="l", lty=1)
    lines(metrics[metrics$inst==instno,c("ct","iops_read_avg")], col=colidx+alpha05, type="l", lty=1)
    
    lines(metrics$ct, db.cpu.ratio[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=1)
    
#    db.cpu.ratio<-addTotal(db.cpu.ratio, agg.metric("dbtime_cpu_ratio_avg"), 1, paste(dbinst,"cpu-ratio",sep="-"), FALSE)
#    db.wait.ratio<-addTotal(db.wait.ratio, agg.metric("dbtime_wait_ratio_avg"), 1, paste(dbinst,"wait-ratio",sep="-"), FALSE)
#    db.time<-addTotal(db.time, agg.metric("dbtime_avg"), 1, paste(dbinst,"wait-ratio",sep="-"), FALSE)
    
    legendlist[idx]<-paste(db_name," (",instno,") ",host_name)
    idx<-idx+1
    legendcol<-c(legendcol,colidx) # 2  change colour per instance
    
    graphcol<-c(graphcol,colidx)  # change colour per instance
    colidx<-colidx%%numcolours+1
    
  } # instances loop
  
} # db loop

legendcol<-legendcol[-2]
graphcol<-graphcol[-2]


plotTitle<-paste(testname, "CPU:DB Time")
scale=1   # easy scaling
drawPlotArea(150/scale,"Time Ratio")
idx<-1
for (idx in c(1:(length(db.cpu.ratio)-2)) ) {
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
  lines(db.cpu.ratio$ct, smooth(db.cpu.ratio[[idx+2]],100), col=graphcol[idx], type="l", lty=1)
  lines(db.cpu.ratio$ct, db.cpu.ratio[[idx+2]], col=graphcol[idx]+alpha02, type="l", lty=1)
  #  lines(db.wait.ratio$ct, db.wait.ratio[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
  #  lines(db.time$ct, db.time[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
}

printServerCapacity(model="DBTime 100% CPU",resource="dbtime",capacity=100, servers=c(1),col="#4309F6" )
legend('topright', legendlist , col=legendcol, cex=0.65, lty=c(1,1,1,1), lwd=c(1.5,1.5,1.5,1.5) )                               


hist(metrics.GORI1P$cell_io_mbs_avg, col=c(1)+alpha05, border=1, fg=6, col.lab=6, col.axis=6, col.main=6, bg=6)