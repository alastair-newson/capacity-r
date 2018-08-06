# 
# Filesizes
# 

createNamedPalette("capacity")
fsdir<-"/home/alastair/Documents/Projects/Vodafone/capacity/20160602/"
fs.jun<-read.csv(paste(fsdir,"filesize-summary.csv",sep=""),header=TRUE,as.is=TRUE,nrows=13)

fsdir<-"/home/alastair/Documents/Projects/Vodafone/capacity/20160914/"
fs.aug<-read.csv(paste(fsdir,"filesize-summary.csv",sep=""),header=TRUE,as.is=TRUE,nrows=13)

fs.aug
fs.jun


createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=4)
# Interleaved
bpx<-barplot(
  matrix(c(fs.jun$filegb,fs.aug$filegb)/1000,nrow=2,byrow=TRUE)
  , beside=TRUE, col=(1:2)
  , ylim=c(0,150)
  , names.arg=c(fs.jun$db), cex.names=0.7, cex.axis=0.7
  , xlab="Database", ylab="Size TB", main="Vodafone NewCo Database Sizes"
    )

grid( NA,NULL, col = "lightgray", lty = "solid", lwd = 0.8)     

text(bpx[1,],fs.jun$filegb/1000+10,round(fs.jun$filegb/1000),cex=0.7,col=c(1))
text(bpx[2,],fs.aug$filegb/1000+10,round(fs.aug$filegb/1000),cex=0.7,col=c(2))

# Hack, haven't worked out how to get grid lines behind bars, re-plot them
barplot(
  matrix(c(fs.jun$filegb,fs.aug$filegb)/1000,nrow=2,byrow=TRUE)
  , beside=TRUE, add=TRUE, axes=FALSE
  , col=c(1:2)
)

legend("topright",legend=c("Jun","Aug"), fill=c(1:2), cex=0.8)

createRampPalette(rampcols=c("cornflower blue","springgreen3","orange3","firebrick2"),ramplength=8)

# Stack side by side
#bp = x location of bars
bpx<-barplot(
    matrix(c(fs.jun$filegb,fs.aug$filegb)/1000,ncol=2,byrow=FALSE)
  , beside=FALSE, col=(1) # two stacked
  , border="#EEDDAA"  #white"
  , width=c(10,10)
  , ylim=c(0,300)
  , names.arg=c("Jun","Aug"), cex.names=0.7, cex.axis=0.7
  , xlab="Month", ylab="Size TB", main="Vodafone NewCo Database Sizes"
)
bpx
text(bpx[1]+c(0:12)*0.05-0.4,round(cumsum(fs.jun$filegb/1000)-2),round(fs.jun$filegb/1000),cex=0.7,col=c("black"))

legend("topright",legend=rev(fs.aug$db), fill=rev(c((0:12)%%8+1)), cex=0.8)


######################

#Hi,
#
# I want to compare to barplots with same horizontal axis limits.
#
# x=c(55,56,57,58,59,60,60,60,61,62,63,64,65)
# y=c(35,40,45,50,55,60,60,60,65,70,75,80,85)
#
# par(mfrow=c(2,1))
# barplot(table(x),xlim=c(35,85))
# barplot(table(y),xlim=c(35,85))
# par(mfrow=c(1,1))
#
# But the bars disappear.
#
# <http://r.789695.n4.nabble.com/file/n4676717/Rplot.png>
#
# Any suggestions?
#
#  ... [show rest of quote]
#Hi David,
#The first suggestion is:
#  
#  par("usr")
#[1] -0.32 13.72 -0.03  3.00

# Specifying the x limits as above means that the bars are floating
# somewhere off to the left of the plot and thus not visible. You are
# mistaking the labels of the bars for their position. Now, having
# admonished you like some grumpy old school teacher, I suppose I should
# do something useful:
  
# barplot(tabulate(x,nbins=85)[35:85])
# barplot(tabulate(y,nbins=85)[35:85])

# This is an underhanded trick to line up the bars as I think you want
# them. I suppose you want x labels as well:
  
barpos<-barplot(tabulate(x,nbins=85)[35:85],names.arg=xylabels)
axis(1,at=barpos[c(6,16,26,36,46)],labels=c(40,50,60,70,80))
barplot(tabulate(y,nbins=85)[35:85],names.arg=xylabels)
axis(1,at=barpos[c(6,16,26,36,46)],labels=c(40,50,60,70,80))

Jim 


