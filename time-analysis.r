


# create the base data.frame with the period of interest.  Merge in value (add matricies?)
t.class<-data.frame(ct=seq(startdate,enddate,by="hour"))

# load classes (created by AWK script over all files) 
#wclasses<-read.csv(paste(statsdir,"class-list.csv",sep=""),header=TRUE,as.is=TRUE)
#wclasses<-wclasses[,3]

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

#
#  1 "#00c600" CPU
#  2 "#84f784" CPU Wait
#  3 "#cef7ce" Scheduler
#  4 "#004ade" User IO
#  5 "#0094e7" System IO
#  6 "#8c1800" Concurrency
#  7 "#bd2908" Application
#  8 "#e76600" Commit
#  9 "#633908" Configuration
# 10 "#736b4a" Administration
# 11 "#949473" Network
# 12 "#bdb5a5" Queuing
# 13 "#cebdad" Cluster
# 14 "#ef6ba5" Other
# 15 "plum1" Idle
# 16 "seagreen4" DB Time
#  

  
for (col in wclasses) { t.class[[col]]<-as.numeric(0) }

# standard waitclasses in wait class order (OEM performnace monitor)


# get the know list of topnt (top-n times)
vars<-ls()
w.vars<-vars[grep('topnt.*',vars)]
w.vars<-w.vars[!w.vars=="topntfiles"]

#m.list<-lapply(m.vars, get)        # this is the full contents (use directly in the function call)
rm(vars)

#wclass<-"Commit"
#index<-t.class$ct %in% db.agg[db.agg$class=="Commit","ct"]
#t.class[index,"Commit"]<-t.class[index,"Commit"]+db.agg[db.agg$class=="Commit","time"]
topnt.ORBIP

summary(topnt.ORBIP)

agg.wclass<-function(ip) { 
  ip<-get(ip)
  if (length(ip$ct) > 0) {  
    return(aggregate(x=list(time=as.numeric(ip$time_waited)),by=list(ct=date.round.hr(ip$ct),class=ip$wait_class),FUN=sum, na.rm=TRUE))
  } else {
    return(NULL)
  }
}

ip<-topnt.ORBIP
rm(ip)
aggregate(x=list(time=as.numeric(ip$time_waited)),by=list(ct=date.round.hr(ip$ct),class=ip$wait_class),FUN=sum, na.rm=TRUE)

waits<-w.vars[1]

# PIVOT TOP-N { time, waitclass, value } into {time, n x waitclass}
for (waits in w.vars) {
  #print(paste(waits,"pre-agg"))
  db.agg<-filterTime(agg.wclass(waits))  # agg between start and end dates
  #print(paste(waits,"post-agg"))
  
  wclass<-"Concurrency"
  for (wclass in wclasses) {
    #print(paste(wclass,"before index"))
    index<-t.class$ct %in% db.agg[db.agg$class==wclass,"ct"]
    #print(paste("len index",length(index)," len db.agg==class",length(db.agg[db.agg$class==wclass,"time"])))
    t.class[index,wclass]<-t.class[index,wclass]+db.agg[db.agg$class==wclass,"time"]
  }

}

head(t.class)  # t.class - is the same as dbtime_pvt

for (col in wclasses) { t.class[[col]]<-t.class[[col]]/1000000 }

wclasses.cum<-c("base",as.character(wclasses))
wclasses.col<-c(1:length(wclasses))
#wclasses.cum<-c("base",as.character(wclasses[c(2,3,1,4,6,5,7)]))  # re-order based on standard OEM chart order
#wclasses.col<-c(1,4,5,6,8,9,14)  # matched colours from the OEM palette
# using full waitclass list, will total to 0 is not found, and will be in order

#
#  1 "#00c600" CPU
#  2 "#84f784" CPU Wait
#  3 "#cef7ce" Scheduler
#  4 "#004ade" User IO
#  5 "#0094e7" System IO
#  6 "#8c1800" Concurrency
#  7 "#bd2908" Application
#  8 "#e76600" Commit
#  9 "#633908" Configuration
# 10 "#736b4a" Administration
# 11 "#949473" Network
# 12 "#bdb5a5" Queuing
# 13 "#cebdad" Cluster
# 14 "#ef6ba5" Other
#
t.class.cum<-data.frame(ct=seq(startdate,enddate,by="hour"))

head(t.class)
head(t.class.cum)

#t.class.cum$base<-as.numeric(0)
for (col in wclasses.cum) { t.class.cum[[col]]<-as.numeric(0) }

# t.class (data source) is 1 shorter than t.class.cum
# cumidx points to the cumulating slot on the target
# idx points to the source field
# 
# start cumidx at 3rd column
cumidx<-3
for (idx in 1:length(wclasses)) { 
  t.class.cum[cumidx]<-t.class.cum[cumidx-1]+t.class[idx+1]
  cumidx<-cumidx+1
}

# TODO 
# repeat above from pivot resutls (topnt)

length(t.class)

head(t.class.cum)
#wclasses.cum[-1]
#createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=12)
#createRampPalette(rampcols=c("chartreuse3","blue3","blue1","darkred","red3","orange3","darkgrey","firebrick2"),ramplength=8)
createNamedPalette("oem")

plotTitle<-"Time Profile"
drawPlotArea(10000000000,"Time (s)",plotTitle)

for (idx in 3:9) {
  polygon(c(t.class.cum$ct, rev(t.class.cum$ct)) , c(t.class.cum[[idx-1]], rev(t.class.cum[[idx]])), col=wclasses.col[idx-2],border="darkgrey",lwd=0.3) #wclasses.col[idx-2], lwd=0.3) 
}

legend('topleft', rev(wclasses) , col=wclasses.col[length(wclasses):1], cex=0.75, lty=c(1), lwd=c(1.5) )                           

createRampPalette(rampcols=c("cornflowerblue","cornflowerblue"),ramplength=80)

plotTitle<-"Time Profile"
drawPlotArea(1200000,"Time (s)",plotTitle)

# class by database
class.by.db<-data.frame(ct=seq(startdate,enddate,by="hour"),prev=c(0),curr=c(0))
head(class.by.db)

waits<-w.vars[3]
colidx<-1

# calculate and plot in one - works for one instance
# keep a previous and current value for plotting.  Trick is caluclating the running values before plotting

# work for 1 instance, 1 database, all databases


for (waits in w.vars) {
  print(paste("db:",waits))
  db.agg<-filterTime(agg.wclass(waits))  # agg between start and end dates
  
  if (length(db.agg$time) > 0 ) {        # check something was aggregated to add in 
      db.agg$time<-db.agg$time/1000000   # convert to seconds (recorded in uS)
  
      for (wclass in c('User I/O','System I/O')) {
      #for (wclass in wclasses[wclasses!='Application'] ) {
          #print(paste(wclass,"before index"))
         # index identifies the rows that have source data for the class
         index<-class.by.db$ct %in% db.agg[db.agg$class==wclass,"ct"]
         print(paste("len idx",length(index==TRUE),"max time",max(db.agg[index,"time"])))
         # save old current into previous & add the delta into the curr field
         class.by.db[index,'prev']<-class.by.db[index,'curr']
         class.by.db[index,'curr']<-class.by.db[index,'prev']+db.agg[db.agg$class==wclass,"time"]
#         polygon(c(class.by.db$ct, rev(class.by.db$ct)) , c(class.by.db$prev, rev(class.by.db$curr)), col=colidx+alpha05,border=colidx+alpha05,lwd=0.2) #wclasses.col[idx-2], lwd=0.3) 
      }
      polygon(c(class.by.db$ct, rev(class.by.db$ct)) , c(class.by.db$prev, rev(class.by.db$curr)), col=colidx+alpha05,border=colidx,lwd=0.2) #wclasses.col[idx-2], lwd=0.3) 
      
  }
  colidx<-colidx+1
}


# ============================================================================================================================
#
# Version working off the PIVOT data frame
#
# USE ANALYSIS FROM HERE - 15.11.2016
#
# Need to tidy up and bring down supporting variables, wait lists etc.

# Do a single summary of each database an use in the ploting loop
agglist<-paste(wclass.prefix,"wait_time",sep="_")  #agglist<-c("concurrency_wait_time","user_io_waits")
allwaits<-NULL

# aggregate the wisits for each of the databases into one large waits data frame
for (db in dblist) {
  waits<-get(paste("waits.",db,sep=""))
  waits<-filterTime(waits)
  allwaits<-rbind(allwaits,aggregate(waits[,agglist],by=list(ct=date.round.hr(waits$ct),dbname=waits$dbname,inst=waits$inst), FUN=sum, na.rm=TRUE))
}


createRampPalette(rampcols=c("cornflowerblue","cornflowerblue"),ramplength=80,plotbar = FALSE)
createNamedPalette('oem',plotbar = FALSE)

# list of databases for profiling

wdblist<-dblist   # all databases
wdblist<-"ORBIP"
wdblist<-c("PRBRM","PRCRM","PROSM724")
wdblist<-c("PRBRM")
wdblist<-c("PRCRM")
wdblist<-c("PROSM724")

wclass.plot<-agglist[!agglist %in% c("idle_wait_time","db_time_wait_time")]   # all wait classes burning time

# do once for each database, remove this loop to do for a collection or all databases,  set the list of
# databases on interest in 'wdblist'.   
# WARNING - Watch out for filenames, will need modification for list > 1 in length

save.pngs<-FALSE
for (wdblist in dblist[c(3,4)]) {     # do one per database, modify loop for different collections of databases
  
  #filepreffix<-paste(testname,"all-",sep="-")
  #filepreffix<-paste(testname,"crm-brm-",sep="-")
  
  filepreffix<-paste(testname,wdblist,sep="-")
  pngfile=paste(outputdir,filepreffix,"time-profile.png",sep="")
  if (save.pngs) {png(file=pngfile,width=1200,height=900, res=100)}
  

  #plotTitle<-paste("Time Profile All Databases")
  #plotTitle<-paste("Time Profile BRM & CRM Databases")
  #plotTitle<-paste("Time Profile OSM Databases")
  plotTitle<-paste("Time Profile",wdblist)
  drawPlotArea(200,"Time Profile Secs/sec",plotTitle)    # 350 good for high end DB unless in IO pain
  scale<-1000000*3600   # measure =  1 hours worth of uS, divide down to give secs/sec of time model

initLegend()
legendcol<-NULL
legendlist<-NULL

class.by.db<-data.frame(ct=seq(startdate,enddate,by="hour"),prev=c(0),curr=c(0))    # this plot calulates as it goes

#for (wclass in agglist[!agglist %in% c("idle_wait_time","db_time_wait_time")]) {  # list of waits, but not idle time c('user_io_wait_time','system_io_wait_time')
for (wclass in agglist[!agglist %in% c("system_io_wait_time","idle_wait_time","db_time_wait_time")]) {  # list of waits, but not idle time c('user_io_wait_time','system_io_wait_time')
#for (wclass in c("db_cpu_wait_time","user_io_wait_time")) {  # list of waits c('user_io_wait_time','system_io_wait_time')

  colidx<-which(tolower(palette()) == waitclasses[sub("_wait_time","",wclass)==waitclasses$prefix,"col"])   # look up the colour
    
  # by database, by instance    
  for (db in wdblist) { 

    for (inst in instlist[instlist$dbname==db,"inst"]) {

      index<-class.by.db$ct %in% allwaits[allwaits$dbname==db & allwaits$inst==inst,"ct"]        # index slots in out frame found for db/inst on allwaits
      # print(paste("len idx",length(index==TRUE),"max time",max(allwaits[index,"ct"]),"db:",db,"-",inst))           # 

      # save old current into previous & add the delta into the curr field
      class.by.db[index,'prev']<-class.by.db[index,'curr']                                       # class by db maintains prev, curr for cumulating
      class.by.db[index,'curr']<-class.by.db[index,'prev']+allwaits[allwaits$dbname==db & allwaits$inst==inst,wclass]
      
      polygon(c(class.by.db$ct, rev(class.by.db$ct)) , c(class.by.db$prev, rev(class.by.db$curr))/scale, col=colidx+alpha05,border=colidx+alpha02,lwd=0.5) #wclasses.col[idx-2], lwd=0.3) 

    }
    
    
  }

  #lines(class.by.db$ct , class.by.db$curr/scale, col=colidx,lwd=1) #wclasses.col[idx-2], lwd=0.3) 
  
  legendlist[idx]<-sub("_wait_time","",wclass)
  legendcol<-c(legendcol,colidx)
  idx<-idx+1
  
  #colidx<-colidx+1   # reply on agg in colour order, dangerous, go back to lookup
}

legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.75, lty=c(1), lwd=c(1.5) )    

if (save.pngs) {dev.off()}

} # end of do for dblist
#
# END OF PIVOT TECHNIQUE
#
# ==============================================================================================================

for (wclass in c('User I/O','System I/O')) { 
  print(paste("db:",waits))
  db.agg<-filterTime(agg.wclass(waits))  # agg between start and end dates
  
  if (length(db.agg$time) > 0 ) {        # check something was aggregated to add in 
    db.agg$time<-db.agg$time/1000000   # convert to seconds (recorded in uS)
    
    for (wclass in c('User I/O','System I/O')) {
      #for (wclass in wclasses[wclasses!='Application'] ) {
      #print(paste(wclass,"before index"))
      # index identifies the rows that have source data for the class
      index<-class.by.db$ct %in% db.agg[db.agg$class==wclass,"ct"]
      print(paste("len idx",length(index==TRUE),"max time",max(db.agg[index,"time"])))
      # save old current into previous & add the delta into the curr field
      class.by.db[index,'prev']<-class.by.db[index,'curr']
      class.by.db[index,'curr']<-class.by.db[index,'prev']+db.agg[db.agg$class==wclass,"time"]
      polygon(c(class.by.db$ct, rev(class.by.db$ct)) , c(class.by.db$prev, rev(class.by.db$curr)), col=colidx+alpha05,border=colidx+alpha05,lwd=0.2) #wclasses.col[idx-2], lwd=0.3) 
    }
    #polygon(c(class.by.db$ct, rev(class.by.db$ct)) , c(class.by.db$prev, rev(class.by.db$curr)), col=colidx+alpha05,border=colidx,lwd=0.2) #wclasses.col[idx-2], lwd=0.3) 
    
  }
  colidx<-colidx+1
}

# still looking for the best approach - thought it was data frame.  need to update data frame by only where rows existing in new set, or matrix using names
# may be using TRUE/FALSE vector for which rows to update?

t.event<-aggregate(x=list(time=topnt.ABXMASTR$total_time_s),by=list(snap_id=topnt.ABXMASTR$snap_id,ct=topnt.ABXMASTR$ct,event=topnt.ABXMASTR$event_name),FUN=sum, na.rm=TRUE)

#
# Use pivot collected via an survey
#

#
# PLOT DB Time

TimeMax<-200  # axes.max(db.cpu[[maxcol]])
plotTitle<-paste(testname,db, " - Wait Time Model")
drawPlotArea(TimeMax,"DB Time",plotTitle)

initLegend()
legendlist<-NULL   # better way to do it
legendcol<-NULL

firstInst<-TRUE
for (instno in instances) {
  lastinst<-ifelse(instno==1,paste(db,instno,sep='_'),dbinst) # when first instance name of first instance, or last instance
  dbinst<-paste(db,instno,sep='_')
  legendlist<-c(legendlist,dbinst)
  polygon( c(db.cpu$ct, rev(db.cpu$ct)), c(db.cpu[[lastinst]]*!firstInst, rev(db.cpu[[dbinst]])),col=colidx+alpha05,border=colidx+alpha05)
  #  lines(db.aas$ct, db.aas[[dbinst]], col=colidx+alpha05, type="l", lty=3)
  legendcol<-c(legendcol,colidx)
  colidx<-colidx%%numcolours+1
  firstInst<-FALSE
}

legendlist[-1]
legendcol<-legendcol[-length(legendcol)]
printServerCapacity(model="X6-2",resource="threads",servers=c(2:4),util=0.7, col=capacityCol) 
legend('topright', rev(legendlist) , col=rev(legendcol), cex=0.6, lty=c(1), lwd=c(1.5) )                               

topnt<-topnt.ORBIP
firstInst<-TRUE
lastwait<-paste(waits$prefix[1],"_pct",sep="")

idx<-4
lastwait<-thiswait
thiswait<-paste(waits$prefix[idx],"_pct",sep="")

polygon( c(topnt[topnt$inst==1,"ct"], rev(topnt[topnt$inst==1,"ct"])), c(  topnt[topnt$inst==1,lastwait]*!firstInst, topnt[topnt$inst==1,thiswait]),col=waits$col[idx],border=waits$col[idx])

topnt$inst==1
summary(topnt.ORBIP)
