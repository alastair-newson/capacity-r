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

serverCapacities<-read.csv(paste(refdir,"server_models.csv",sep=""),header=TRUE)

db<-'DBM'
inst<-1

### ============================================================================
#   4 plot layout
### ============================================================================

nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
#par(oma=c(5,4,4,2)) # default
par(oma=c(1,1,1,1)) # default
par(mar=c(5,6,6,5))
layout.show(nf)

# ============================================================
# PRINT 4 plot pages cumulating values over all instances
# ============================================================
dblist

db<-dblist[1]
instlist[instlist$dbname==db,"host_name"]

server<-getDbServerModel(db)
serverModel<-server$model

#targetServer<-serverType("X5-2")
targetServer<-serverType("Oracle Cloud")


# =============== PLOTTING SUMMARY PLOT ============================
filepreffix<-paste(testname,serverModel,"summary-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
png(file=pngfile,width=2000,height=1500, res=100) 

nf <- layout(matrix(c(1),1,1,byrow=TRUE), c(1), c(1), TRUE)
nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
#par(oma=c(5,4,4,2)) # default
par(oma=c(1,1,1,1)) # default
par(mar=c(5,6,6,5))
#svg(filename=paste(outputdir,filepreffix,"summary.svg",sep=""), width=16, height=12, pointsize=12)

capacityCol<-"slateblue3"
# ========================================================
# Process and collect DATA
# ========================================================

# ========= CPU  ==========

# Set the colour palette() standardised for this customer
#createRampPalette(rampcols=c("blue","orange","red"),ramplength=100)
createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8)
#createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=30)
#createRampPalette(rampcols=c("blue","lightblue","darkgreen","lightgreen"),ramplength=30)

# smoothing filter paramters
sw<-400
swbase<-400
#period<-enddate-startdate
period<-14
# Collect by server data



### ======================================================================================
#   CUMULATIVE Plot offset by server
#   DATA Preparation  CPU and RAM
### ======================================================================================

#createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=30)

db.cpu<-cumulator.df(startdate)
db.cpu.max<-cumulator.df(startdate)
os.cpu<-cumulator.df(startdate)
host.cpu<-cumulator.df(startdate)
host.capacity<-cumulator.df(startdate)
db.ram<-cumulator.df(startdate)
host.ram<-cumulator.df(startdate)
host.ram.capacity<-cumulator.df(startdate)

os.cpu.test<-cumulator.df(startdate)

hostnames<-c("z","z") # keep an ordered list of hostnames for later plotting
dbnames<-c("z","z")   # keep and ordered list of dbnames for later plotting
initLegend()

unique.host<-unique(instlist$host_name)
#db.per.server<-lapply(unique(instlist$hosts), function(host) { instlist[instlist$hosts==host,c("dbname")][1]  }  )
#instlist[instlist$hosts==unique.host[1],c("dbname")]
#db<-db.per.server[1]
instno<-1

host_name<-unique.host[2]
for (host_name in unique.host) {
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
  
  #  os.cpu<-addTotal(os.cpu, agg.metric.sd("os_cpu",0.5),cpu.scaling*(num_cpus/100),host_name,FALSE)   # add in os cpu here as still have valid scaling calculation
  os.cpu<-addTotal(os.cpu, agg.metric("host_cpuutil_avg"),cpu.scaling*(num_cpus/100),host_name,FALSE)   # add in os cpu here as still have valid scaling calculation
  host.capacity<-addTotal(host.capacity, data.frame(ct=host.capacity$ct,cpu=c(1)), cpu.scaling*num_cpus,host_name,TRUE)   # add in the capacity for this host on first DB, data frame is 1s or 0s * scaled CPUs
  host.ram.capacity<-addTotal(host.ram.capacity, agg.os("ram"), 1/gb,host_name,TRUE)   # add in the capacity for this host on first DB, data frame is 1s or 0s * scaled CPUs
  
  firstDB<-TRUE
  db<-db.on.host[1]
  for (db in db.on.host)  {
    metrics<-get(paste("metrics.",db,sep=""))
    sga<-get(paste("sga.",db,sep=""))
    
    # missing instance number (load on this host)
    # naming columns differently
    instno<-instlist[instlist$dbname==db & instlist$host_name==host_name, 'inst']
    dbinst<-paste(db,instno,host_name,sep='_')
    print(paste("processing:",dbinst))
    
    hostnames<-c(hostnames,host_name)  # add in the hostname for this databse instance
    dbnames<-dbnames<-c(dbnames,db)    # add in the dbname for this instance
    
    #db.cpu is in centi-seconds, must divide by 100
    db.cpu<-addTotal(db.cpu, agg.metric("cpu_avg"), cpu.scaling/100, dbinst, !firstDB)  # accumulate if not first db
    db.cpu.max<-addTotal(db.cpu.max, agg.metric("cpu_max"), cpu.scaling/100, dbinst, !firstDB)  # accumulate if not first db
    host.cpu<-addTotal(host.cpu, data.frame(ct=host.cpu$ct,cpu=c(firstDB)) ,cpu.scaling*num_cpus,dbinst,TRUE)   # add in the capacity for this host on first DB, data frame is 1s or 0s * scaled CPUs

    
    db.ram<-addTotal(db.ram, agg.sga("total"), 1, paste(dbinst,"sga",sep="_"), !firstDB)             # aumulate if its not the first DB
    db.ram<-addTotal(db.ram, agg.metric("pga_bytes_max"), 1/gb, paste(dbinst,"pga",sep="_"), TRUE)
    host.ram<-addTotal(host.cpu, data.frame(ct=host.cpu$ct,ram=c(firstDB)) ,ram.on.host,dbinst,TRUE)   # add in the capacity for this host on first DB, data frame is 1s or 0s * scaled CPUs
    
    #addTotal<-function(t=total-list, v=source-vector,v,f=factor/scaling,vname=name for vector,cumulate)
    
    firstDB<-FALSE
  
    legendlist[idx]<-paste(db," - ",instno,"",host_name)
    # palette has 3 colours, each DB starts at each new colour and increments along by instance
    #colidx<-which(dblist==db)*numcolours/3+inst-(numcolours/3)    # last element is correction because db index starts from 1 not 0
    colidx<-which(dblist==db)+instno*numcolours/4-(numcolours/4)    # last element is correction because inst index starts from 1 not 0
    legendcol<-c(legendcol,colidx)
    graphcol<-c(graphcol,colidx)  # 1 line added per row on db.cpu
    idx<-idx+1
    #colidx<-colidx%%numcolours+1  # change graph col by instance not database
    
  }
  
}

#
# cpu utilisation xfer function
#

#
# on intel (assume all intel until need different)
#
# Work on Oracle loads at 50% = 80% utilised
# reported utility < 50% of server, = %*0.8/0.5, > 50%, 80% +(1-%)*0.2
#
# =================================================================================
cpu.xfer<-function(threadsec,threads=num_cpus,breakpoint=0.5,breakutil=0.8) {
  util<-threadsec/threads
  return ( (ifelse(util<breakpoint,util*breakutil/breakpoint,breakutil+(util-breakpoint)*(1-breakutil)/breakpoint))*threads )
}

cpu.xfer.agg<-function(df,threads=num_cpus,breakpoint=0.5,breakutil=0.8) {
  util<-df$cpu/threads
  df$cpu<-ifelse(util<breakpoint,util*breakutil/breakpoint,breakutil+(util-breakpoint)*(1-breakutil)/breakpoint)*threads
  return ( df )
}

# =================================================================================

util<-seq(0,1000,100)  # xfer across 10 cpus 10 cpus = 10*100 = 1000 
plot(util,cpu.xfer(util,10*100))
cpu.xfer(metrics$cpu_avg,64*100)
cpu.xfer.agg(agg.metric("cpu_avg"),num_cpus*100)

# ===========================================


head(db.cpu)
head(host.cpu)
head(os.cpu)
hostnames
dbnames

legendcol<-legendcol[-1]  # remove the first item from the list
graphcol<-graphcol[-1]    # remove the first item from the list

### ======================================================================================
#   CUMULATIVE Plot offset by server
#   Plotting
### ======================================================================================

#createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=16)

filepreffix<-paste(testname,"cpu-2-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
png(file=pngfile,width=1200,height=900, res=100) 

plotTitle<-paste(testname, "CPU Cumulative Profile")

cpuMax<-800
drawPlotArea(cpuMax,"CPU Thread Secs/sec",plotTitle)

db.cols<-colnames(db.cpu)
host.cols<-colnames(host.capacity)

#idx<-3
# Draw database ram (from metrics) cumulated by instance on each server.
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
for (idx in c(3:(length(os.cpu)))) {
    print(idx)
 # lines(db.cpu.max$ct,db.cpu.max[[idx]]+host.capacity[[idx-1]],col=graphcol[idx*3-6], type="l", lty=1, lwd=0.8 )
  lines(db.cpu.max$ct,db.cpu.max[[idx]]+host.capacity[[idx-1]],col=graphcol[idx], type="l", lty=1, lwd=0.8 )
}


# draw OS reported CPU as line on each server
for (idx in c(3:(length(os.cpu)))) {
  print(idx)
  #lines(os.cpu$ct,os.cpu[[idx]]+host.capacity[[idx-1]],col=graphcol[idx*3-8], type="l", lty=5, lwd=0.6 )
  lines(os.cpu$ct,os.cpu[[idx]]+host.capacity[[idx-1]],col=numcolours, type="l", lty=1, lwd=0.8 )
}

# Draw a line separating each of the hosts
for (idx in c(2:(length(host.ram.capacity))) ) {
  lines(host.ram.capacity$ct, host.ram.capacity[[idx]], col=graphcol[idx], type="l", lty=1)
}

#printServerCapacity(model="X5-2",resource="threads",servers=c(1),util=0.50,col="darkgrey",endtext="(Eighth Rack Capacity)") 
#printServerCapacity(model="X5-2",resource="threads",servers=c(2),util=0.50,col="darkgrey",endtext="(Quarter Rack Capacity)") 
legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.75, lty=c(1), lwd=c(1.5) )                           

dev.off()

### ======================================================================================
#   CUMULATIVE Plot offset by server
#   Plotting RAM
### ======================================================================================

#createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=16)

filepreffix<-paste(testname,"ram-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
png(file=pngfile,width=1200,height=900, res=100) 

plotTitle<-paste(testname, "RAM Cumulative Profile")

ramMax<-1024
drawPlotArea(ramMax,"GB RAM")

db.cols<-colnames(db.cpu)
host.cols<-colnames(host.capacity)

idx<-6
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
  lines(host.ram.capacity$ct, host.ram.capacity[[idx]], col=graphcol[idx], type="l", lty=1)
}

#printServerCapacity(model="X5-2",resource="threads",servers=c(1),util=0.50,col="darkgrey",endtext="(Eighth Rack Capacity)") 
#printServerCapacity(model="X5-2",resource="threads",servers=c(2),util=0.50,col="darkgrey",endtext="(Quarter Rack Capacity)") 
legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.75, lty=c(1), lwd=c(1.5) )                           

dev.off()


### =============================== Create 4 way plot ====================================

filepreffix<-paste(testname,serverModel,"summary-1-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
png(file=pngfile,width=2000,height=1500, res=100) 

nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
nf <- layout(matrix(c(1,2),1,2,byrow=TRUE), c(1.4,0.8), c(1,1), TRUE)
layout.show(nf)
#par(oma=c(5,4,4,2)) # default
par(oma=c(1,1,1,1)) # default

### ======================================================================================
#   CUMULATIVE Plot (no /server offset)
#   DATA Preparation
### ======================================================================================

# create 4 way plot 
par(mar=c(5,6,6,5))

db.cpu<-cumulator.df(startdate)
db.cpu.cum<-cumulator.df(startdate)
db.cpu.sd<-cumulator.df(startdate)
db.aas<-cumulator.df(startdate)


initLegend()

db<-dblist[1]

# do it for all databases on the server of the first database

for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  instances<-instlist[instlist$dbname==db,"inst"]
  
  instno<-2
  for (instno in instances) {
    print(paste(db,"instance",instno,sep=" "))
    host_name<-instlist[instlist$dbname==db & instlist$inst==instno,"host_name"]
    dbinst<-paste(db,instno,sep="_")
    
    # need to scale cpu to specint ration between server and target, Oracle sees threads as CPUs in AWR (has TM already scaled the CS? )    
    
    server<-getDbServerModel(db)
    serverModel<-server$model
    cpu.scaling<-server$specint_thread/targetServer$specint_thread
    
    # cpu_avag in CS, need to divide by 100
    # cpu transfer function for 2 threaded intel cpu.xfer(metrics.ORBIP$cpu_avg,num_cpus*100)  cpu_avg is in cpu*100 (a percentage), num_cpus*100 gives correct divisor
    # TODO add code for handling single threads, AIX
    # Generalised agg.metric output is a dataframe of ct=dates,cpu=aggregate
    # cpu.xfer.agg to handle the data frame, think later about how to decouple dates from cpu and recreate frame
    
    db.cpu<-addTotal(db.cpu, cpu.xfer.agg(agg.metric("cpu_avg"),num_cpus*100) ,        1*cpu.scaling/100, paste(dbinst,"cpu_avg",sep="_"), FALSE)
    db.cpu.cum<-addTotal(db.cpu.cum, cpu.xfer.agg(agg.metric("cpu_avg"),num_cpus*100), 1*cpu.scaling/100, paste(dbinst,"cpu_avg","cum",sep="_"), TRUE)
    #db.cpu.sd<-addTotal(db.cpu.sd, agg.metric.sd("cpu_per_s",0.5),    1*cpu.scaling, paste(dbinst,"cpu_per_sd","cum",sep="_"), TRUE)
    
    legendlist[idx]<-paste(db," (",instno,") ",host_name)
    # db/instance aligned colouring
    #colidx<-which(dblist==db)*numcolours/3+inst-(numcolours/3)    # last element is correction because db index starts from 1 not 0
    #colidx<-which(dblist==db)+inst*numcolours/4-(numcolours/4)    # last element is correction because inst index starts from 1 not 0
    
    # use with long colour ramps
    #colskip<-numcolours/length(dblist)
    #colidx<-(which(dblist==db)-1)*colskip+1
    
    # use with short colour ramps and long db lists
    colidx<-(which(dblist==db)-1) %% numcolours + 1
    
    legendcol<-c(legendcol,colidx)
    graphcol<-c(graphcol,colidx)  # 1 lines added per row on db.cpu
    idx<-idx+1
    
    # alternative to consider: keep a list of the totals I want to draw  drawTotal=c(3,5,7,9)
    # keeps the list of what to draw separate from convenient subtotals
    #colidx<-colidx%%numcolours+1  # change graph col by instance not database
    
  }  # instance loop
  
  #colidx<-colidx%%numcolours+1  # change graph col by database not instance
  
  head(db.cpu.cum)
  
} # db loop

### ======================================================================================
#   CUMULATIVE CPU Plot (4 way plot #1)
#   Plotting
### ======================================================================================

#filepreffix<-paste(testname,"cpu-",sep="-")
#pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
#png(file=pngfile,width=1200,height=900, res=100) 
#dev.off()
#drawPlotArea(cpuMax,"CPU Thread Secs/sec",period=32)

capacityCol="goldenrod4"
cpuMax<-250
plotTitle<-paste(testname, "CPU Cumulative Profile")
drawPlotArea(cpuMax,"CPU Thread Secs/sec",plotTitle)


# draw the db cpu data
for (idx in c(1:(length(db.cpu.cum)-2)) ) {
  polygon( c(db.cpu.cum$ct, rev(db.cpu.cum$ct)), c(db.cpu.cum[[idx+1]], rev(db.cpu.cum[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
  #  lines(db.aas$ct, db.aas[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
}

# draw the OS data
#for (idx in c(1:(length(os.cpu)-2)) ) {
#  lines(os.cpu$ct, os.cpu[[idx+2]], col=legendcol[idx]+2, type="l")
#}

# Draw the server capacity
#printServerCapacity(model=serverModel,resource="threads",servers=c(4),util=1.0, col=capacityCol, endtext=" (Current Capacity)") 
#printServerCapacity(model=serverModel,resource="threads",servers=c(4),util=0.7, col=capacityCol) 
#printServerCapacity(model=serverModel,resource="threads",servers=c(4),util=0.7, col=capacityCol) 
printServerCapacity(model="X6-2",resource="threads",servers=c(2:4),util=0.7, col=capacityCol) 

#printServerCapacity(model=serverModel,resource="cores",servers=c(1),capacity=50,util=1.0,scale=2,endtext = "This Years Demand - 50 X3-2 cores", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="cores",servers=c(1),capacity=142,util=1.0,scale=2,endtext = "Next Years Demand - 142 X3-2 cores", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="cores",servers=c(1),capacity=177,util=1.0,scale=2,endtext = "Next Years Demand + 2G Tracing- 177 X3-2 cores ", autotext=FALSE)
#printServerCapacity(model="X5-2",resource="cores",servers=c(1,2,3),cur.capacity=144,util=1.0,scale=2,col=10+alpha05,endtext = " ", autotext = FALSE)
#printServerCapacity(model="X5-2",resource="cores",servers=c(4),cur.capacity=144,util=1.0,scale=2,col=10,endtext = "(Additional servers)")

# dummy empty plot holding legend
#plot( NULL, type='n', ylim=c(0,10), xlim=c(0,10)
#      , xlab="", ylab="", main="", xaxt="n", yaxt="n"
#      , cex=0.8, cex.lab=0.8, cex.axis=0.8,fg="white")

legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.6, lty=c(1), lwd=c(1.5) )                               

dev.off()
### ======================================================================================
#   Memory Plot  (4 way plot #2)
#   Plotting
### ======================================================================================

db.ram.cum<-cumulator.df(startdate) 
db.ram.ins<-cumulator.df(startdate) 
initLegend()

for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  os<-get(paste("os.",db,sep=""))
  sga<-get(paste("sga.",db,sep=""))
  
  # file will be for one db only (source AWR repository)
  db_name<-db #as.character(unique(metrics$dbname))
  instances<-instlist[instlist$dbname==db_name,"inst"]
  
  for (instno in instances) {
    # Get the means over the hr (AWR may be 15 or 30 min collections)
    
    print(paste(db,"instance",instno,sep=" "))
    host_name<-instlist[instlist$dbname==db_name & instlist$inst==instno,"host_name"]
    dbinst<-paste(db_name,instno,sep="_")
    
    db.ram.cum<-addTotal(db.ram.cum, agg.sga("total"), 1, paste(dbinst,"sga",sep="_"), TRUE)
    db.ram.cum<-addTotal(db.ram.cum, agg.metric("pga_bytes_max"), 1/gb, paste(dbinst,"pga",sep="_"), TRUE)
    db.ram.ins<-addTotal(db.ram.ins, agg.sga("total"), 1, paste(dbinst,"sga",sep="_"), FALSE)        # each sga is not cumulated
    db.ram.ins<-addTotal(db.ram.ins, agg.metric("pga_bytes_max"), 1/gb, paste(dbinst,"pga",sep="_"), TRUE) # add pga onto sga
    
    legendlist[idx]<-paste(db_name," (",instno,") ",host_name,"- RAM")
    # db/instance aligned colouring
    
    #colskip<-numcolours/length(dblist)
    #colidx<-(which(dblist==db)-1)*colskip+1
    
    legendcol<-c(legendcol,colidx)
    graphcol<-c(graphcol,colidx,colidx)  # 2 lines added per row on db.ram
    idx<-idx+1
    #colidx<-colidx%%numcolours+1    # change graph colour per instance not database
    
  } # instance loop

colidx<-colidx%%numcolours+1    # change graph colour per database not instance

} # dbloop

legendcol<-legendcol[-1]
graphcol<-graphcol[-1]

filepreffix<-paste(testname,"ram-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
png(file=pngfile,width=1200,height=900, res=100) 

plotTitle<-paste(testname, "Memory (SGA+PGA) Instance Profile")
scale=1   # data is already in GB

ram<-instlist$ram[1]/gb
ramMax<-ram*nrow(instlist)

ramMax<-3000
drawPlotArea(ramMax*1.2/scale,"SGA + PGA (GB)",title = plotTitle)

for (idx in c(1:(length(db.ram.cum)-2)) ) {
  polygon( c(db.ram.cum$ct, rev(db.ram.cum$ct)), c(db.ram.cum[[idx+1]], rev(db.ram.cum[[idx+2]])) ,col=graphcol[idx]+alpha05,border=graphcol[idx])
}

#printServerCapacity(model="Current Server",resource="ram",capacity=ram,servers=c(4),col=capacityCol) 
printServerCapacity(model="X5-2",resource="ram",capacity=768,servers=c(2:4),col=capacityCol) 

#printServerCapacity(model=serverModel,resource="ram",servers=c(1),capacity=944,util=1.0,scale=1,endtext = "This Years Demand - 944 GB", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="ram",servers=c(1),capacity=2400,util=1.0,scale=1,endtext = "Next Years Demand - 2400 GB", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="ram",servers=c(1),capacity=2960,util=1.0,scale=1,endtext = "Next Years Demand + 2960 GB", autotext=FALSE)

legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.75, lty=c(1), lwd=c(1.5) )                               
dev.off()


### ======================================================================================
#   IOPS
#   Plotting
### ======================================================================================

db.iops.max<-cumulator.df(startdate)
db.iops.avg<-cumulator.df(startdate)
db.iops.r.max<-cumulator.df(startdate)
db.iops.r.avg<-cumulator.df(startdate)
db.iops.w.max<-cumulator.df(startdate)
db.iops.w.avg<-cumulator.df(startdate)

initLegend()
 
for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  instances<-instlist[instlist$dbname==db,"inst"]

for (instno in instances) {
  print(paste(db,"instance",instno,sep=" "))
  host_name<-instlist[instlist$dbname==db & instlist$inst==instno,"host_name"]
  dbinst<-paste(db,instno,sep="_")
  
  redundancy=2 # inflate writes by the redudancy
  #addTotal<-function(t=total-list, v=source-vector,v,f=factor/scaling,vname=name for vector,cumulate)

  db.iops.max<-addTotal(db.iops.max, agg.metric("phyr_iops_max"),           1, paste(dbinst,"read",sep="-"), TRUE)
  db.iops.max<-addTotal(db.iops.max, agg.metric("phyw_iops_max"), redundancy, paste(dbinst,"write",sep="-"), TRUE)
  db.iops.avg<-addTotal(db.iops.avg, agg.metric("phyr_iops_avg"),               1, paste(dbinst,"read",sep="-"), TRUE)
  db.iops.avg<-addTotal(db.iops.avg, agg.metric("phyw_iops_avg")    , redundancy, paste(dbinst,"write",sep="-"), TRUE)
  
  db.iops.r.max<-addTotal(db.iops.r.max, agg.metric("phyr_iops_max"),           1, paste(dbinst,"read",sep="-"), TRUE)
  db.iops.r.avg<-addTotal(db.iops.r.avg, agg.metric("phyr_iops_avg"),               1, paste(dbinst,"read",sep="-"), TRUE)
  db.iops.w.max<-addTotal(db.iops.w.max, agg.metric("phyw_iops_max"), redundancy, paste(dbinst,"write",sep="-"), TRUE)
  db.iops.w.avg<-addTotal(db.iops.w.avg, agg.metric("phyw_iops_avg")    , redundancy, paste(dbinst,"write",sep="-"), TRUE)
  
  
  #colskip<-numcolours/length(dblist)
  #colidx<-(which(dblist==db)-1)*colskip+1
  
  legendlist[idx]<-paste(db," (",instno,") ",host_name,"- DB IOPS max")
  idx<-idx+1
  legendlist[idx]<-paste(db," (",instno,") ",host_name,"- DB IOPS avg")
  idx<-idx+1
  legendcol<-c(legendcol,colidx,colidx)
  graphcol<-c(graphcol,colidx,colidx)  # 2 lines added per row on db.iops

  #colidx<-colidx%%numcolours+1  #  change graph colour per instance
  
  } # instances loop

colidx<-colidx%%numcolours+1  #  change graph colour per database

} # db loop

legendcol<-legendcol[-1]
graphcol<-graphcol[-1]


### ======================================================================================
#   IOPS total (4 way plot #3)
#   Plotting - Magnified wrt Disk
### ======================================================================================

#plotTitle<-paste(testname, "IOPS Cumulative Profile - magnified wrt disk capacity")
#
#for (idx in c(1:(length(db.iops.avg)-2)) ) {
#  polygon( c(db.iops.max$ct, rev(db.iops.max$ct)), c(db.iops.max[[idx+1]], rev(db.iops.max[[idx+2]])),col=graphcol[idx]+alpha02,border=graphcol[idx]+alpha05)
#}

#printServerCapacity(model=targetServer$model,resource="diskiops",servers=c(3,7),col=capacityCol )
#printServerCapacity(model=targetServer$model,resource="flashiops",servers=c(1,2,3),col=capacityCol )
#legend('topright', rev(legendlist[c(TRUE,FALSE)]) , col=rev(legendcol[c(TRUE,FALSE)]), cex=0.75, lty=c(1), lwd=c(2) )                               

#dev.off()

filepreffix<-paste(testname,"iops-",sep="-")
pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
png(file=pngfile,width=1200,height=900, res=100) 

measure<-"avg"
plotTitle<-paste(testname, "IOPS Cumulative Profile - ",ifelse(measure=="max","sum of max 15s samples","1 hour averages"))
scale=1   # easy scaling
drawPlotArea(300000/scale,"IOPS",plotTitle)

for (idx in c(1:(length(db.iops.avg)-2)) ) {
  plotseries<-if(measure=="max") { plotseries<-db.iops.max} else { plotseries<-db.iops.avg }   # ifelse construct creates a list not a copy of the data.frame!
  polygon( c(plotseries$ct, rev(plotseries$ct)), c(plotseries[[idx+1]], rev(plotseries[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
}

#lines(db.iops.max$ct, db.iops.max[[length(db.iops.max)]], col=graphcol[length(db.iops.max)]+alpha05, type="l", lty=1)

lines(db.iops.max$ct, db.iops.max[[length(db.iops.max)]], col="orange", type="l", lty=1)

#for (idx in c(1:(length(db.iops.max)-2)) ) {
#  lines(db.iops.max$ct, db.iops.max[[idx+2]], col=graphcol[idx]+alpha02, type="l", lty=1)
#}

#printServerCapacity(model=targetServer$model,resource="diskiops",servers=c(3,7), col=capacityCol)   # disk given in gb scale to mb for plot
printServerCapacity(model=targetServer$model,resource="flashiops",servers=c(1,3,7), util=0.7,col=capacityCol)   # disk given in gb scale to mb for plot

#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=12500,util=1.0,scale=1,endtext = "This Years Demand - 12,500", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=35500,util=1.0,scale=1,endtext = "Next Years Demand - 35,500", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=44250,util=1.0,scale=1,endtext = "Next Years Demand + 2G Tracing- 44,250 ", autotext=FALSE)

#printServerCapacity(model="X5-2",resource="cores",servers=c(1,2,3),cur.capacity=144,util=1.0,scale=2,col=10+alpha05,endtext = " ", autotext = FALSE)
#printServerCapacity(model="X5-2",resource="cores",servers=c(4),cur.capacity=144,util=1.0,scale=2,col=10,endtext = "(Additional servers)")


legend('topright', c("sum of max 15sec samples",rev(legendlist[c(TRUE,FALSE)])) , col=c("orange",rev(legendcol[c(TRUE,FALSE)])), cex=0.75, lty=c(1), lwd=c(2) )                               
#legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.75, lty=c(3,1,3,1), lwd=c(1.5,3,1.5,3) )                               

dev.off()

# ========= Plot MB/s ============

### ======================================================================================
#   MB/s total
#   Plotting - Magnified wrt Flash
### ======================================================================================

### ======================================================================================
#   Collect DATA
#
### ======================================================================================
#filepreffix<-paste(testname,serverModel,"mbs-prediction-",sep="-")
#pngfile=paste(outputdir,filepreffix,"totals.png",sep="")
#png(file=pngfile,width=1200,height=900, res=100) 

db.mbs.max<-cumulator.df(startdate)
db.ioc.max<-cumulator.df(startdate)
db.mbs.avg<-cumulator.df(startdate)

initLegend()

for (db in dblist) {
  metrics<-get(paste("metrics.",db,sep=""))
  instances<-instlist[instlist$dbname==db,"inst"]
  
instno<-1
for (instno in instances) {
  print(paste(db,"instance",instno,sep=" "))
  host_name<-instlist[instlist$dbname==db & instlist$instances==instno,"host_name"]
  dbinst<-paste(db,instno,sep="_")
  
  db.cell.max<-addTotal(db.mbs.max, agg.metric("cell_io_bytes_max"), 1/mb, paste(dbinst,"r",sep="_"), TRUE)
  db.mbs.max<-addTotal(db.mbs.max, agg.metric("phyr_bytes_max"), 1/mb, paste(dbinst,"r",sep="_"), TRUE)
  db.mbs.avg<-addTotal(db.mbs.avg, agg.metric("phyr_bytes_avg"), 1/mb, paste(dbinst,"r",sep="_"), TRUE)
  db.mbs.max<-addTotal(db.mbs.max, agg.metric("phyw_bytes_max"), 1/mb, paste(dbinst,"w",sep="_"), TRUE)
  db.mbs.avg<-addTotal(db.mbs.avg, agg.metric("phyw_bytes_avg"), 1/mb, paste(dbinst,"w",sep="_"), TRUE)
  
  colskip<-numcolours/length(dblist)
  colidx<-(which(dblist==db)-1)*colskip+1
  
  legendlist[idx]<-paste(db," (",instno,") ",host_name,"- DB MB/s max")
  idx<-idx+1
  legendlist[idx]<-paste(db," (",instno,") ",host_name,"- DB MB/s avg")
  idx<-idx+1
  legendcol<-c(legendcol,colidx,colidx)
  graphcol<-c(graphcol,colidx)  # 2 lines added per row on db.ram
  #colidx<-colidx%%numcolours+1 # change colour every instance
  
} # instances loop

#colidx<-colidx%%numcolours+1 # change colour every DB

} # db loop

legendcol<-legendcol[-2]
graphcol<-graphcol[-2]

### ======================================================================================
#   MB/s total cumulative (4 way plot #4)
#   Plotting - 
### ======================================================================================
measure<-"avg"

filepreffix<-paste(testname,"mbs",measure,sep="-")
pngfile=paste(outputdir,filepreffix,"-totals.png",sep="")
png(file=pngfile,width=1200,height=900, res=100) 

plotTitle<-paste(testname, "MB/s Cumulative Profile - ",ifelse(measure=="max","sum of max 15s samples","1 hour averages"))
scale=1   # easy scaling
drawPlotArea(20000/scale,"MB/s",title=plotTitle)

#for (idx in c(1:(length(db.cell.max)-2)) ) {
#  #polygon( c(db.cell.max$ct, rev(db.cell.max$ct)), c(db.cell.max[[idx+1]], rev(db.cell.max[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
#  lines(db.cell.max$ct, db.cell.max[[idx+2]],col=graphcol[idx]+alpha05)
#}

for (idx in c(1:(length(db.mbs.avg)-2)) ) {
  plotseries<-if(measure=="max") { plotseries<-db.mbs.max} else { plotseries<-db.mbs.avg }   # ifelse construct creates a list not a copy of the data.frame!
  polygon( c(plotseries$ct, rev(plotseries$ct)), c(plotseries[[idx+1]], rev(plotseries[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
}

#lines(db.mbs.max$ct, db.mbs.max[[length(db.mbs.max)]], col="orange", type="l", lty=1)

#for (idx in c(1:(length(db.mbs.max)-2)) ) {
#  lines(db.mbs.max$ct, db.mbs.max[[idx+2]], col=graphcol[idx]+alpha02, type="l", lty=1)
#}

#printServerCapacity(model=targetServer$model,resource="diskgbs",servers=c(3,7),scale=1024 ,col=80)   # disk given in gb scale to mb for plot
#printServerCapacity(model=targetServer$model,resource="flashgbs",servers=c(1,2,3,7),scale=1024 ,col="slateblue1")   # disk given in gb scale to mb for plot
printServerCapacity(model=targetServer$model,resource="Compute Server",servers=c(1,2,3,4),capacity=4000, col="slateblue4")   # disk given in gb scale to mb for plot

#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=12500,util=1.0,scale=2,endtext = "This Years Demand - 12,500", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=35500,util=1.0,scale=2,endtext = "Next Years Demand - 35,500", autotext=FALSE)
#printServerCapacity(model=serverModel,resource="diskiops",servers=c(1),capacity=44250,util=1.0,scale=2,endtext = "Next Years Demand + 2G Tracing- 44,250 ", autotext=FALSE)


legend('topright', c("Sum of 15sec Maximums",rev(legendlist[c(TRUE,FALSE)])) , col=c("orange",rev(legendcol[c(TRUE,FALSE)])), cex=0.75, lty=c(1), lwd=c(2) )                               

dev.off()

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
png(file=pngfile,width=2000,height=1500, res=100) 

nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
#par(oma=c(5,4,4,2)) # default
par(oma=c(1,1,1,1)) # default
par(mar=c(5,6,6,5))

db.iops.max<-data.frame(ct=startdate+(seq(from=0,to=3600*24*14,by=3600)),base=c(0))
db.iops.avg<-data.frame(ct=startdate+(seq(from=0,to=3600*24*14,by=3600)),base=c(0))
db.mbps.max<-data.frame(ct=startdate+(seq(from=0,to=3600*24*14,by=3600)),base=c(0))
db.mbps.avg<-data.frame(ct=startdate+(seq(from=0,to=3600*24*14,by=3600)),base=c(0))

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

legendcol<-legendcol[-1]
graphcol<-graphcol[-1]

# ===================================================
# IOPS read/write wrt FLASH
#

plotTitle<-paste(testname, "IOPS Read/Write Profile - wrt Flash")
scale=1   # easy scaling
drawPlotArea(250000/scale,"IOPS")

#for (idx in c(1:(length(db.iops.max)-2)) ) {
#  lines(db.iops.max$ct, db.iops.max[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
#}

for (idx in c(1:(length(db.iops.max)-2)) ) {
  polygon( c(db.iops.max$ct, rev(db.iops.max$ct)), c(db.iops.max[[idx+1]], rev(db.iops.max[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx])
}
serverModel<-"X6-2"
printServerCapacity(model=serverModel,resource="flashiops",servers=c(1,3,7),col=capacityCol )
#printServerCapacity(model=serverModel,resource="diskiops",servers=c(14),col=capacityCol )
legend('topright', rev(legendlist[c(TRUE,FALSE)]) , col=rev(legendcol[c(TRUE,FALSE)]), cex=0.75, lty=c(1), lwd=c(3) )                               

# ================================================
# Plot wrt DISK
#

plotTitle<-paste(testname, "IOPS Cumulative Profile - magnified wrt disk")
scale=1   # easy scaling
drawPlotArea(120000/scale,"IOPS")

#for (idx in c(1:(length(db.iops.max)-2)) ) {
#  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
#  lines(db.iops.max$ct, db.iops.max[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
#}

for (idx in c(1:(length(db.iops.max)-2)) ) {
  # polygon( c(db.iops.max$ct, rev(db.iops.max$ct)), c(db.iops.max[[idx+1]], rev(db.iops.max[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
  polygon( c(db.iops.max$ct, rev(db.iops.max$ct)), c(db.iops.max[[idx+1]], rev(db.iops.max[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx])
}

printServerCapacity(model=serverModel,resource="diskiops",servers=c(3,7,14),col="#4309F6" )
printServerCapacity(model=serverModel,resource="flashiops",servers=c(1,2,3),col="#4309F6" )
legend('topright', rev(legendlist[c(TRUE,FALSE)]) , col=rev(legendcol[c(TRUE,FALSE)]), cex=0.75, lty=c(1), lwd=c(3) )                               

# ====================================================
# Plot GB/s wrt DISK
# 


plotTitle<-paste(testname, "MB/s Cumulative Profile")
scale=1   # easy scaling
drawPlotArea(30000/scale,"MB/s")

for (idx in c(1:(length(db.mbps.avg)-2)) ) {
  # polygon( c(db.iops.avg$ct, rev(db.iops.avg$ct)), c(db.iops.avg[[idx+1]], rev(db.iops.avg[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
  polygon( c(db.mbps.max$ct, rev(db.mbps.max$ct)), c(db.mbps.max[[idx+1]], rev(db.mbps.max[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx])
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
ymax<-10000
xmax<-120000
#xmax<-ymax

dummy<<-data.frame(x=c(0,xmax),y=c(0,ymax)) 

plotTitle<-paste(testname, "Avg IO Size Profile (1 hour averages)")
plot(dummy , col=1,type="n",ylim=c(0,ymax), xlim=c(0,xmax)
     , xlab="IOPS", ylab="MB/s", main=plotTitle, cex=0.5, cex.lab=0.8, cex.axis=0.8)

# set up the date range for use in the axis
grid( NA,NULL, col = "lightgray", lty = "dotted", lwd = par("lwd"))

readcol<-3+alpha05
writecol<-numcolours-2+alpha05

idx<-4
for (idx in c(1:((length(db.iops.max)-2)/2)) ) {
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
  lines(db.iops.avg[[idx+2]], db.mbps.avg[[idx+2]], col=readcol, type="p", lty=1, pch=1, cex=0.6)
  lines(db.iops.avg[[idx+6]], db.mbps.avg[[idx+6]], col=writecol, type="p", lty=1, pch=1, cex=0.6)
  #  lines(db.iops.max[[idx+6]], db.iops.max[[idx+2]], col=idx+alpha02, type="p", lty=1, pch=2)
  #  lines(db.wait.ratio$ct, db.wait.ratio[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
  #  lines(db.time$ct, db.time[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
}

lines(c(0,xmax),c(0,xmax*8*1024/mb), col=idx, type="l", lty=2)
lines(c(0,xmax),c(0,xmax*32*1024/mb), col=idx, type="l", lty=2)
lines(c(0,xmax),c(0,xmax*512*1024/mb), col=idx, type="l", lty=2)
lines(c(0,xmax),c(0,xmax*1024*1024/mb), col=idx, type="l", lty=2)


text(100000, 100000*8/1024, "8k IOs", cex=0.7,adj=c(0,-0.5),col=idx, srt=5)
text(100000, 100000*32/1024, "32k IOs", cex=0.7,adj=c(0,-0.5),col=idx, srt=10)
text(10000, 10000*512/1024, "512k IOs", cex=0.7,adj=c(0,-0.5),col=idx, srt=69)
text(8000, 8000*1024/1024, "1MB IOs", cex=0.7,adj=c(0,-0.5),col=idx, srt=79)

legend('topright', c("Read","Write") , col=c(readcol,writecol), cex=0.65, lty=c(0), lwd=c(1.5), pch=c(1) )                               


# =============================================================
# IOPS/Size 
# 
# =============================================================

db.io.read.range<-1024^3/numcolours/100
db.io.write.range<-1024^3/numcolours/100

createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=24)
createBrewerPalette("RdYlBu")

plotTitle<-paste(testname, "IOPS 1 hour Samples - Colour coded for Size")
scale=1   # easy scaling
drawPlotArea(170000/scale,"IOPS",title = plotTitle)
# colour items by IO range size

colrng<-data.frame(col=c(10,9,8,5,4,3,2),r.start=c(0,8,32,128,256,512,1024),r.end=c(8,32,128,256,512,1024,10240),name=c("8k","32k","128k","256k","512k","1M",">1M"))
idx<-20
# write , 1,2,3,4, read = 5,6,7,8
for (idx in c(1:((length(db.iops.max)-2)/2)) ) {
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
#  lines(db.iops.max$ct, db.iops.max[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
#  lines(db.iops.max$ct, db.iops.max[[idx+2]], col=100+alpha05, type="l", pch=1, lty=1)
#  lines(db.iops.max$ct, db.iops.max[[2*idx+2]], col=1+alpha05, type="l", pch=1, lty=1)
  #  MBs/IOPS = decimal mb/io, will be typcially <1;  mb/io * 1024 = K/io.  range 8-512
  #  set colour range for 8-512 -  best with a log scale - heavy processing! 
  s.filter<-(db.iops.max[[idx+2]] > 0 & db.mbs.max[[idx+2]] > 0)   # miss out 0's
  t.col<-vapply(db.mbps.max[s.filter,idx+2]/db.iops.max[s.filter,idx+2]*1024,function(x) { colrng$col[(colrng$r.start < x) & (colrng$r.end >=x)] }, FUN.VALUE = numeric(1))
  lines(db.iops.max$ct, db.iops.max[[idx+2]], col=t.col+alpha02, type="p", pch=1, lty=1, cex=0.8)

  s.filter<-(db.iops.max[[2*idx+2]] > 0 & db.mbs.max[[2*idx+2]] > 0)   # miss out 0's
  t.col<-vapply(db.mbps.max[s.filter,2*idx+2]/db.iops.max[s.filter,2*idx+2]*1024,function(x) { colrng$col[(colrng$r.start < x) & (colrng$r.end >=x)] }, FUN.VALUE = numeric(1))
  lines(db.iops.max$ct, db.iops.max[[2*idx+2]], col=t.col+alpha02, type="p", pch=16, lty=1, cex=0.8)
  #lines(db.iops.max$ct, db.iops.max[[2*idx+2]], col=5-(round(db.mbps.max[[2*idx+2]]/db.iops.max[[2*idx+2]]/db.io.write.range)), type="p", pch=1, lty=1, cex=0.5)
}


#for (idx in c(1:(length(db.iops.avg)-2)) ) {
#  # polygon( c(db.iops.avg$ct, rev(db.iops.avg$ct)), c(db.iops.avg[[idx+1]], rev(db.iops.avg[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx]+alpha05)
#  polygon( c(db.iops.avg$ct, rev(db.iops.avg$ct)), c(db.iops.avg[[idx+1]], rev(db.iops.avg[[idx+2]])),col=graphcol[idx]+alpha05,border=graphcol[idx])
#}

#printServerCapacity(model=serverModel,resource="diskiops",servers=c(7,14),col="#4309F6" )
legend('topright', legend=colrng$name , col=colrng$col, cex=1, lty=c(0), lwd=c(1), pch=c(1) )                 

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
    
    
  } # instances loop
  colidx<-colidx%%numcolours+1 # change colour per database
} # db loop

legendcol<-legendcol[-2]
graphcol<-graphcol[-2]

layout(matrix(c(1,2),1,1,by=row))

plotTitle<-paste(testname, "DB Time:CPU Ratio")
scale=1   # easy scaling
drawPlotArea(150/scale,"Time Ratio")
idx<-1
for (idx in c(1:(length(db.cpu.ratio)-2)) ) {
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
  #lines(db.cpu.ratio$ct, smooth(db.cpu.ratio[[idx+2]],70), col=graphcol[idx]+alpha05, type="l", lty=1)
  #lines(db.wait.ratio$ct, db.wait.ratio[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=1)
  lines(db.time$ct, db.time[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=1)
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

nf<-layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
nf<-layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
nf<-layout(matrix(c(1,2),2,1,byrow=TRUE), c(3,3), c(1,1), TRUE)
nf <- layout(matrix(c(1,2),1,1,byrow=TRUE), c(1,1), c(1,1), TRUE)
layout.show(nf)

db<-dblist[1]

# time model 2 plots per pages, 1 page per db

for (db in dblist) {
  
  filepreffix<-paste(testname,db,"time-model",sep="-")
  pngfile=paste(outputdir,filepreffix,".png",sep="")
  png(file=pngfile,width=2000,height=1500, res=100) 
  
  nf<-layout(matrix(c(1,3,2,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
  
  plotTitle<-paste(testname, "CPU Ratio -","DB",db)
  scale=1   # easy scaling
  drawPlotArea(150/scale,"Time Ratio", plotTitle)
  
  instances<-instlist[instlist$dbname==db,"inst"]
  
  colidx<-1
  
  for (instno in instances) {
    dbinst<-paste(db,instno,sep="_")
    ratio.col<-print(paste(dbinst,"-cpu-ratio",sep=""))
    lines(db.cpu.ratio$ct, smooth(db.cpu.ratio[[ratio.col]],100), col=colidx, type="l", lty=1)
    #lines(db.cpu.ratio$ct, db.cpu.ratio[[ratio.col]], col=colidx+alpha02, type="l", lty=1)
    colidx<-colidx+1
  }
  
  legend("topright",legend = paste("Inst",instances,sep="-"), col=seq(1:length(instances)),  cex=0.75, lty=c(1), lwd=c(1.5))
  
  colidx<-1
  dbtime.max<-100
  for (instno in instances) {
    dbtime.col<-paste(db,"_",instno,"-wait-ratio",sep="")
    dbtime.max<-max(db.time[[dbtime.col]],dbtime.max)
  }
  
  dbtime.max<-round(dbtime.max*1.25)
  
  plotTitle<-paste(testname, "DB time","DB",db)
  scale=1   # easy scaling
  drawPlotArea(dbtime.max/scale,"DB Time", plotTitle)

  for (instno in instances) {
    dbinst<-paste(db,instno,sep="_")
    dbtime.col<-print(paste(dbinst,"-wait-ratio",sep=""))
    lines(db.time$ct, smooth(db.time[[dbtime.col]],100), col=colidx, type="l", lty=1)
    colidx<-colidx+1
  }
  
  legend("topright",legend = paste("Inst",instances,sep="-"), col=seq(1:length(instances)),  cex=0.75, lty=c(1), lwd=c(1.5))
  
  dev.off()
}

# end db plot per page


plotTitle<-paste(testname, "CPU Ratio + Wait Ratio")
scale=1   # easy scaling
drawPlotArea(150/scale,"Time Ratio")
idx<-1
for (idx in c(1:(length(db.cpu.ratio)-2)) ) {
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
  lines(db.cpu.ratio$ct, smooth(db.cpu.ratio[[idx+2]],100), col=graphcol[idx], type="l", lty=1)
  lines(db.cpu.ratio$ct, db.cpu.ratio[[idx+2]], col=graphcol[idx]+alpha02, type="l", lty=1)
  lines(db.wait.ratio$ct, smooth(db.wait.ratio[[idx+2]],100), col=graphcol[idx]+alpha05, type="l", lty=3)
  #  lines(db.time$ct, db.time[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
}

plotTitle<-paste(testname, "DB Time")
scale=1   # easy scaling

drawPlotArea(20000/scale,"Time Ratio",plotTitle)
idx<-1
for (idx in c(1:(length(db.cpu.ratio)-2)) ) {
  # lines(db.iops.max$ct, smooth(db.iops.max[[idx+2]],100), col=graphcol[idx], type="l", lty=3)
  #lines(db.cpu.ratio$ct, smooth(db.cpu.ratio[[idx+2]],100), col=graphcol[idx], type="l", lty=1)
  #lines(db.cpu.ratio$ct, db.cpu.ratio[[idx+2]], col=graphcol[idx]+alpha02, type="l", lty=1)
  #  lines(db.wait.ratio$ct, db.wait.ratio[[idx+2]], col=graphcol[idx]+alpha05, type="l", lty=3)
    lines(db.time$ct, smooth(db.time[[idx+2]],100), col=graphcol[idx]+alpha05, type="l", lty=1)
}

printServerCapacity(model="DBTime 100% CPU",resource="dbtime",capacity=100, servers=c(1),col="#4309F6" )
legend('topright', legendlist , col=legendcol, cex=0.65, lty=c(1,1,1,1), lwd=c(1.5,1.5,1.5,1.5) )                               
