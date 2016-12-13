createRampPalette<- function (rampcols=c("green","blue","orange","red"),ramplength=24,plotbar=TRUE) {
  
  Lab.palette<-colorRampPalette(rampcols,space = "Lab")
  ramp.colours<-Lab.palette(ramplength)
  chart.colours<-c(ramp.colours)
  alpha05<<-length(chart.colours)
  alpha02<<-length(chart.colours)*2
  alpha01<<-length(chart.colours)*3
  palette(c(chart.colours))
  palette(c(chart.colours, adjustcolor(palette(), alpha.f = 0.5)
                         , adjustcolor(palette(), alpha.f = 0.2)
                         , adjustcolor(palette(), alpha.f = 0.1)))
  numcolours<<-ramplength
  #numcolours<<-(length(palette())/4)
  if (plotbar) barplot(rep(1,numcolours), yaxt="n", col=1:numcolours)
}

createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=20,plotbar=FALSE)

barplot(rep(1,100),yaxt="n", col=1:100)


createNamedPalette<-function(paletteName='robg',plotbar=TRUE)  {
  
  switch(paletteName, 
         setone={
           chart.colours<-c("burlywood4","coral3","chartreuse4","darkgreen","darkgoldenrod","cornflowerblue","purple","darkorange2")
         },
         capacity={
           chart.colours<-c("cornflower blue","springgreen3","orange3","firebrick2") 
          },
         oracle={
           chart.colours=c("#5F5F5F","#FFFFFF","#7F7F7F","#DCE3E4","#F80000","#8A133B"
                           ,"#FF7700","#46575E","#8DA6B1","#B0C3C8","#8DA6B1","#BFBFBF")
         },
         pastels={
           chart.colours=c("lightblue", "mistyrose", "lightcyan", "lavender", "cornsilk")
         },
         blueseq={
           chart.colours<-c("#084594","#2171b5","#4292c6","#6baed6","#9ecae1","#c6dbef","#deebf7",
                             "#f7fbff","#deebf7","#c6dbef","#9ecae1","#6baed6","#4292c6","#2171b5","#084594")
         },
         oem={
           chart.colours<-c("#00c600","#84f784","#cef7ce","#004ade","#0094e7","#8c1800","#bd2908","#e76600"
                            ,"#633908","#736b4a","#949473","#bdb5a5","#cebdad","#ef6ba5")
         },
         BrSet1={
           chart.colours<-c("#E41A1C","#377EB8","#4DAF4A","#984EA3","#FF7F00","#FFFF33","#A65628","#F781BF","#999999")
         } ,
         BrSet2={
           chart.colours<-c("#66C2A5","#FC8D62","#8DA0CB","#E78AC3","#A6D854","#FFD92F","#E5C494","#B3B3B3")
         },
         robg={ # default rogb set
           chart.var1<-(c("#FF1800","#FF7F00","#04819E","#00C12B"))
           chart.var2<-(c("#BF3D30","#BF7730","#206676","#24913C"))
           chart.var3<-(c("#A61000","#A65200","#015367","#007D1C"))
           chart.var4<-(c("#FF5240","#FF9F40","#38B2CE","#38E05D"))
           chart.var5<-(c("#FF8073","#FFB873","#60B9CE","#65E080"))
           chart.colours<-(c(chart.var1,chart.var2,chart.var3,chart.var4,chart.var5))
           d1<<-length(chart.var1)
           d2<<-2*d1
           l1<<-3*d1
           l2<<-4*d1
         },
         { }

  )
  # oracle
  
  # set alpha colours
  alpha05<<-length(chart.colours)
  alpha02<<-length(chart.colours)*2
  alpha01<<-length(chart.colours)*3
  
  # Build palette
  palette(c(chart.colours))
  palette(c(chart.colours, adjustcolor(palette(), alpha.f = 0.5), adjustcolor(palette(), alpha.f = 0.2), adjustcolor(palette(), alpha.f = 0.1)))
  #numcolours<<-length(palette())
  numcolours<<-length(chart.colours)
  if (plotbar) barplot(rep(1,numcolours), yaxt="n", col=1:numcolours)
  
}

paletteName<-"Set1"
paletteLength<-5
rm(paletteName,paletteLength)

createBrewerPalette<-function(paletteName="Set1",paletteLength=0,plotbar=TRUE)  {
  br.pallettes<-brewer.pal.info
  
  if ( !paletteName %in% rownames(br.pallettes) ) { paletteName<-"Set1" }
  
  if ( paletteLength <= br.pallettes[paletteName,"maxcolors"] ) {
    # paletteLength=0  maxlength; >0 paletteLength
    paletteLength<-ifelse (paletteLength==0 ,br.pallettes[paletteName,"maxcolors"], min(paletteLength,br.pallettes[paletteName,"maxcolors"]) )
    chart.colours<-brewer.pal(n=paletteLength,name=paletteName)
    
  } else {
    # create a ramp using the brewer colours as the ramp input
    rampcols<-brewer.pal(n=br.pallettes[paletteName,"maxcolors"],name=paletteName)
    Lab.palette<-colorRampPalette(rampcols,space = "Lab")
    ramp.colours<-Lab.palette(paletteLength)
    chart.colours<-c(ramp.colours)
  }

  # set alpha colours
  alpha05<<-length(chart.colours)
  alpha02<<-length(chart.colours)*2
  alpha01<<-length(chart.colours)*3
  
  # Build palette
  palette(c(chart.colours))
  palette(c(chart.colours, adjustcolor(palette(), alpha.f = 0.5), adjustcolor(palette(), alpha.f = 0.2), adjustcolor(palette(), alpha.f = 0.1)))
  numcolours<<-length(palette())
  numcolours<<-length(chart.colours)
  if (plotbar) barplot(rep(1,numcolours), yaxt="n", col=1:numcolours)
  
}

# Standardise on a set of colour, need 8 min + alpha x0.2 and alpha x0.5, useful for overlays of n curves (e.g 10x IO curve)
chart.colours<-c("burlywood4","coral3","chartreuse4","darkgreen","darkgoldenrod","cornflowerblue","purple","darkorange2")

# hues=4, tones=5, alpha=3
# 4 colour, 5 lightness scheme -  red, orange, blue, green
chart.var1<-(c("#FF1800","#FF7F00","#04819E","#00C12B"))
chart.var2<-(c("#BF3D30","#BF7730","#206676","#24913C"))
chart.var3<-(c("#A61000","#A65200","#015367","#007D1C"))
chart.var4<-(c("#FF5240","#FF9F40","#38B2CE","#38E05D"))
chart.var5<-(c("#FF8073","#FFB873","#60B9CE","#65E080"))

chart.colours<-(c(chart.var1,chart.var2,chart.var3,chart.var4,chart.var5))
# set alpha colours
alpha05<-length(chart.colours)
alpha02<-length(chart.colours)*2

# position lighter and darker versions of colours
d1<-length(chart.var1)
d2<-2*d1
l1<-3*d1
l2<-4*d1

palette(c(chart.colours))
palette(c(chart.colours, adjustcolor(palette(), alpha.f = 0.5), adjustcolor(palette(), alpha.f = 0.2)))
palette()

numcolours<-(length(palette())/3)
lenPalette<-length(palette())

colpos<-seq(1,lenPalette,4)

collist<-function(colpos,ordering) {
  fullcollist<-NULL
  for (i in ordering) {
    fullcollist<-c(fullcollist,colpos+i)
  }
  return (fullcollist)
}

collist(c(1,5,9,13,17),c(0:11))

barplot(rep(1,lenPalette), yaxt="n", col=1:lenPalette)
barplot(rep(1,lenPalette), yaxt="n", col=collist(c(1,5,9,13,17),c(0:11)))
barplot(rep(1,lenPalette), yaxt="n", col=collist(c(9,5,1,13,17),c(0:11)))


# ==== ramped set
Lab.palette<-colorRampPalette(c("blue","orange","green"),space = "Lab")
Lab.palette<-colorRampPalette(c("blue","orange","blue"),space = "Lab")
Lab.palette<-colorRampPalette(c("blue","orange","red"),space = "Lab")
Lab.palette<-colorRampPalette(c("blue","orange"),space = "Lab")
Lab.palette<-colorRampPalette(c("green","blue","orange"),space = "Lab")
Lab.palette<-colorRampPalette(c("green","blue","orange","red"),space = "Lab")
Lab.palette<-colorRampPalette(c("darkgreen","darkblue","orange","red"),space = "Lab")
Lab.palette<-colorRampPalette(c("cyan","orange","red","blue"),space = "Lab")
Lab.palette<-colorRampPalette(c("red","orange","green","blue"),space = "Lab")
ramp.colours<-Lab.palette(100)
ramp.colours<-Lab.palette(24)
ramp.colours<-Lab.palette(12)
ramp.colours<-Lab.palette(10)

#Lab.palette<-colorRampPalette(c("#555577","#5555FF"),space = "Lab")
#ramp.colours<-Lab.palette(20)

chart.colours<-c(ramp.colours,chart.var3)
alpha05<-length(chart.colours)
alpha02<-length(chart.colours)*2
alpha01<-length(chart.colours)*3
palette(c(chart.colours))
palette(c(chart.colours, adjustcolor(palette(), alpha.f = 0.5), adjustcolor(palette(), alpha.f = 0.2), adjustcolor(palette(), alpha.f = 0.1)))
numcolours<-(length(palette())/4)-4
barplot(rep(1,100), yaxt="n", col=1:100)
palette()[9]
