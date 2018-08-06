createRampPalette<- function (rampcols=c("green","blue","orange","red"),ramplength=20,plotbar=TRUE) {
  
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

randCols<-function(sourceCols="",paletteLen=3) {
  if (sourceCols=="") {
    sourceCols<-c( "#f3f545","#ffa911","#ee2f17","#f14391","#3f3256","#2852a7"
                  ,"#3bb2dd","#27ad22","#6b4528","#1f291c","#b8b5bc","#fcfcfc")
  }
  chart.colours<-""
  while (length(unique(chart.colours))<paletteLen) {
    chart.colours<-unique(floor(runif(paletteLen,min=1,max=length(sourceCols)))) 
    return (sourceCols[chart.colours])
    browser()
  }
}


#scheme<-'splitcomp'
coltheory<-function(basecol=0,scheme='triadic',w=30,s=0.5,l=0.8,plotbar=FALSE) {
  
  switch (scheme,
            complimentary={ d<-c(0,180)             }
          , triadic=      { d<-c(0,120,240)         }
          , analogous=    { d<-c(0,w,2*w)           }
          , splitcomp=    { d<-c(0,180-w,180+w)     }
       #  , splitcomp=    { d<-c(180-w,180+w,0)     }  # re-order split with split first (ramp, with split last)
          , tetradic=     { d<-c(0,2*w,180,180+2*w) }
          ,               { d<-c(0,120,240)         }
        )

  h<-(d + basecol) %% 360 /360   # hues, offest by basecol, wraps around, as decimal 0-1
  len<-length(h)
  
  # bar plot iwth lighter/darker
  #barplot(rep(1,6),col=hsv(rep(h,3),0.8,rep(c(0.3,0.6,0.9),rep(l,3))))
  #barplot(rep(1,l*3)
  #        ,col=hsv( rep(h,3)
  #                 ,0.5   #rep(c(0.3,0.3,0.3),rep(2,3))
  #                 ,0.8   # rep(c(1,0.9,0.8),rep(l,3))
  #                 )
  #       )

 # if (plotbar) barplot(rep(0.5+h,len), col=hsv(h,s,l)  )
  if (plotbar) { 
    nf <- layout(matrix(c(1,2),1,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
    barplot(0.5+h, col=hsv(h,s,l))
    library(plotrix)
    #polar.plot(l,h*360,rp.type='s',point.col=hsv(h,s,l),start=90,clockwise=TRUE,radial.lim=c(0,1),point.symbols=19,cex=2,grid.col=1+alpha02,grid.bg='#fffffe',show.grid.labels=FALSE)
    par(mfrow=c(1,1))
  }
  return(hsv(h,s,l))
}

colPolar<-function(paletteLenFactor=4) {    # rampPalettes with alpha is 4 times longer than basic colours
  len<-length(palette())/paletteLenFactor   
  palette.hsv<-rgb2hsv(col2rgb(palette()))

    h<-palette.hsv["h",1:len]
    s<-palette.hsv["s",1:len]
    v<-palette.hsv["v",1:len]
    #nf <- layout(matrix(c(1,2,3,4),2,2,byrow=TRUE), c(1.6,1.6), c(1,1), TRUE)
    nf<-layout(matrix(c(1,1,2,2,3,4,5,6),2,4,byrow=TRUE),  TRUE)
    library(plotrix)
    mt<-"Saturation"
    polar.plot(s,h*360,rp.type='s',point.col=hsv(h,s,v),start=90,clockwise=TRUE,radial.lim=c(0,1),point.symbols=19,cex=2,main=mt,grid.col="lightblue",grid.bg='#fffffe',show.grid.labels=FALSE)
    mt<-"Value"
    polar.plot(v,h*360,rp.type='s',point.col=hsv(h,s,v),start=90,clockwise=TRUE,radial.lim=c(0,1),point.symbols=19,cex=2,main=mt,grid.col="lightblue",grid.bg='#fffffe',show.grid.labels=FALSE)

    po<-1:len
    barplot(rep(0.5,len), col=hsv(h,s,v), axes=FALSE, main="Palette Order")   # paletter order
    po<-order(h)
    barplot(0.5+h[po], col=hsv(h[po],s[po],v[po]), axes=FALSE, main="Hue Order")   # hue order
    po<-order(s)
    barplot(0.5+s[po], col=hsv(h[po],s[po],v[po]), axes=FALSE, main="Saturation Order")   # saturation order
    po<-order(v)
    barplot(0.5+v[po], col=hsv(h[po],s[po],v[po]), axes=FALSE, main="Value Order")   # luminance order
    
    par(mfrow=c(1,1))
  
}


createRampPalette(rampcols=c("blue","lightblue","lightgreen","darkgreen"),ramplength=20,plotbar=FALSE)

barplot(rep(1,100),yaxt="n", col=1:100)

namedCols<-function(paletteName='capacity') {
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
         oraclefull={
           chart.colours=c(   "#f80000","#000000"                # Primary palete
                            # secondary palette
                              ,"#cad9de","#8aadbf","#324b5c"     # slate
                              ,"#dee0e0","#939699","#4e5052"     # grey
                            # tertiary palette
                             , "#ffd39e","#f29111","#8a331d"    # Orange
                             , "#bde6ee","#00758f","#003b4d"    # Blue
                             , "#d2e8c5","#3a913f","#004f35"    # Green
                             , "#ebcad3","#942645","#592439"    # Burgundy
                             , "#1f4f82"
           )
           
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
         ibmCarbon={
           chart.colours<-c(   "#3d70b2", "#5596e6","#41d6c3", "#ffffff"   # brand colours    brand-0[1234]
                              ,"#f5f7fa", "#f0f3f6","#dfe3e6", "#8c9ba5"   # ui colours       ui-0[2345]
                              ,"#152934", "#5a6872","#5a6872", "#ffffff"   # text colours     text0[123] inverse
                              ,"#e71d32", "#5aa700","#efc100", "#5aaafa"   # support colours  support-0[1234]   
                           )# Brand colours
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
        { #return (FALSE)
           chart.colours<-namedCols() 
        }  # default when unknown name used, call this recursively with the default 
  ) 
  return (chart.colours)
  
}

# Note, not every palette is a ramp palette, named palette creates at the length of the input colour set
# except robg that creates lighter and darker colours
createNamedPalette<-function(paletteName='robg',plotbar=TRUE)  {
  
  chart.colours<-namedCols(paletteName) 
  
  if (paletteName=='robg') { # special case with lighter darker format
    d1<<-4
    d2<<-2*d1
    l1<<-3*d1
    l2<<-4*d1
  }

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

#createNamedPalette('Set1')
#createRampPalette(namedCols('capacity'),ramplength=8)

paletteName<-"Set1"
paletteLength<-5
rm(paletteName,paletteLength)

library(RColorBrewer)

createBrewerPalette<-function(paletteName="Set1",paletteLength=0,plotbar=TRUE)  {
  library(RColorBrewer)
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
