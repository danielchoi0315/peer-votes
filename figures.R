#!/usr/bin/env Rscript
# SPDX-License-Identifier: Apache-2.0
# Run Rscript --vanilla figures.R from this folder. Use --main or --export as needed.
local({
old_options <- options(warn = 2, stringsAsFactors = FALSE)
on.exit(options(old_options), add = TRUE)
suppressPackageStartupMessages(library(ggplot2))
file_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
root <- if (length(file_arg)) dirname(normalizePath(sub("^--file=", "", file_arg[1]))) else getwd()
inputs <- file.path(root, "figure_inputs.zip")
if (!file.exists(inputs)) stop("Keep figure_inputs.zip next to figures.R")
out <- file.path(root, "figures")
export <- "--export" %in% commandArgs(trailingOnly = TRUE)
dir.create(out, showWarnings = FALSE, recursive = TRUE)
if (export) {
  stopifnot(requireNamespace("svglite", quietly = TRUE), requireNamespace("ragg", quietly = TRUE))
  dir.create(file.path(root, "exports"), showWarnings = FALSE)
}
stopifnot(capabilities("cairo"))
font <- Sys.getenv("PAPER_PLOT_FONT", "Arial")
# Colour carries the scoring reference. Keep row labels and measurements neutral.
ink <- "#111111"
quiet <- "#343434"
axisInk <- "#414141"
zeroInk <- "#717171"
line <- "#B8B8BA"
guide <- "#E7E7E8"
rulecol <- "#D4D4D5"
sepcol <- "#ABABAF"
wash <- "#F6F6F6"
partner <- "#919195"

# Blue / vermilion for diagnoses and peer votes; secondary marks have distinct shapes.
blue <- "#3C5488"
warm <- "#D95239"
sea <- "#197E78"
bright <- sea
violet <- "#80557C"
grey <- "#565860"
paleBlue <- "#DFE7F3"
paleRust <- "#FBE4DF"
negcol <- blue
mm <- function(pt) pt / ggplot2::.pt
number <- function(x, plus = TRUE, digits = 2L) {
  y <- sprintf(paste0("%", if (plus) "+" else "", ".", digits, "f"), x)
  sub("^-", "\u2212", y)
}
interval <- function(lo, hi, sign = FALSE) paste(number(lo, sign), "to", number(hi, sign))
count <- function(x) formatC(x, big.mark = ",", digits = 0, format = "f")

# Only read the named aggregate tables. No extraction or downloads.
csv <- function(name) {
  con <- unz(inputs, name, open = "rb")
  on.exit(close(con))
  lines <- readLines(con, warn = FALSE, encoding = "UTF-8")
  lines[1] <- sub("^\ufeff", "", lines[1])
  read.csv(text = lines, check.names = FALSE, stringsAsFactors = FALSE)
}
linear <- function(a, b, left, right) {
  stopifnot(is.finite(a),is.finite(b),a<b,is.finite(left),is.finite(right))
  function(x) {
    # A point or interval outside its own axis must never be silently clipped or enter a label column.
    if(any(!is.finite(x)) || any(x<a-1e-8 | x>b+1e-8)) stop("Value falls outside the plotted axis")
    left + (x-a) * (right-left) / (b-a)
  }
}

# Arrange the CSV files by their explicit study keys. Row order must never define a group.
keyed <- function(d, key, wanted) {
  vals <- as.character(d[[key]])
  ids <- match(as.character(wanted), vals)
  stopifnot(!anyNA(ids), !anyDuplicated(vals), !anyDuplicated(wanted))
  d[ids, , drop = FALSE]
}
# The publication graphic is 183 mm and the proof reduces it to 168 mm.
# Verify line widths and font sizes on the PDF and again after inclusion.
line_min <- .54
edge_min <- .82
base_pt <- 8.8
# Physical page coordinates in mm keep panel alignment stable at publication width.
# Each data layer has an explicit physical transformation; text size is given in pt.
page <- function(H, W = 183) {
  p <- ggplot() + theme_void(base_family = font) +
    theme(plot.margin = margin(0, 0, 0, 0), plot.background = element_rect(fill = "white", colour = NA)) +
    coord_cartesian(xlim=c(0, W), ylim=c(0, H), expand=FALSE, clip="on")
  add <- function(layer) p <<- p + layer
  txt <- function(x, y, label, size = 8.55, col = ink, bold = FALSE, just = 0, angle = 0) {
    # Subdued axes and black values retain contrast under monochrome printing.
    col <- ifelse(col %in% c("white", "black", quiet, axisInk), col, ink)
    add(annotate("text", x=x, y=H-y, label=label, size=mm(max(base_pt, size)),
                 colour=col, family=font, fontface=if (bold) 2 else 1, angle=angle,
                 hjust=just, vjust=0.5, lineheight=0.99))
  }
  seg <- function(x, y, x2, y2, col = line, lwd = .21, dash=1, arrow=NULL) {
    df <- data.frame(x=x, y=H-y, xend=x2, yend=H-y2)
    add(geom_segment(data=df, aes(x=x,y=y,xend=xend,yend=yend),
                     colour=col, linewidth=max(line_min,lwd), linetype=dash, lineend="butt", arrow=arrow))
  }
  point <- function(x,y,col=blue,shape=21,sz=2.22,edge="white",stroke=.38) {
    add(annotate("point",x=x,y=H-y,shape=shape,size=max(1.15,sz-.30),colour=edge,fill=col,stroke=max(edge_min,stroke)))
  }
  rect <- function(x1,x2,y1,y2,col,edge=NA,lwd=.21) {
    add(annotate("rect",xmin=x1,xmax=x2,ymin=H-y2,ymax=H-y1,
                 fill=col,colour=edge,linewidth=max(line_min,lwd)))
  }
  header <- function(x,y,letter,title) {
    txt(x,y,paste0(letter,")"),9.7,bold=TRUE)
    txt(x+6.6,y+.1,title,9.7,bold=TRUE)
  }
  key <- function(x,y,s,col,shape=22) {
    point(x,y,col,shape,sz=2.36,edge=col,stroke=.18)
    txt(x+3,y+.1,s,8.2)
  }
  axis <- function(map,ticks,top,baseline,caption,lab=ticks,zero=TRUE) {
    xs <- map(ticks)
    if(zero) seg(map(0),top,map(0),baseline,zeroInk,.54,2)
    seg(min(xs),baseline,max(xs),baseline,axisInk,.54)
    seg(xs,baseline,xs,baseline+1.12,axisInk,.54)
    txt(xs,baseline+3.6,sub("^-","\u2212",as.character(lab)),7.95,quiet,just=.5)
    txt(mean(range(xs)),baseline+8.1,caption,8.45,just=.5)
  }
  draw <- function(stem) {
    device <- function(opener) {
      force(opener)
      on.exit(grDevices::dev.off(), add = TRUE)
      print(p)
    }
    device(grDevices::cairo_pdf(file.path(out,paste0(stem,".pdf")),width=W/25.4,
                               height=H/25.4,family=font,bg="white",onefile=TRUE))
    if (export) {
      filename <- file.path(root, "exports", stem)
      device(svglite::svglite(paste0(filename,".svg"),width=W/25.4,height=H/25.4,
                               bg="white",fix_text_size=FALSE))
      device(ragg::agg_png(paste0(filename,".png"),width=W,height=H,units="mm",
                           res=600,background="white"))
    }
    message(stem, "  ", W, " x ", H," mm")
  }
  list(txt=txt,seg=seg,rect=rect,point=point,axis=axis,header=header,key=key,draw=draw)
}

# Colours and symbols distinguish the two references. Data are supplied in aggregate CSV files.
# The same palette and shape keys apply across panels.
labelCI <- function(x,l,u) paste0(number(x),' (',number(l),' to ',number(u),')')
whiskers <- function(g,axis,y,v,l,u,col=ink,shape=21,open=FALSE) {
  stopifnot(all(v>=l),all(v<=u))
  g$seg(axis(l),y,axis(u),y,col,.72)
  g$seg(axis(c(l,u)),rep(y,2)-1.06,axis(c(l,u)),rep(y,2)+1.06,col,.24)
  g$point(axis(v),y,if(open) "white" else col,shape,if(open) 2.42 else 2.12,edge=col,stroke=edge_min)
}

# Main figures 1-3
# Clinical graphics. Short labels match the definitions in the figure legends.
cdata=keyed(csv('six-lists.csv'),'study',c('histology','challenge','multicenter/binary',
       'tcga/binary','external/original','internal/original'))
skin_rates=csv('skin_rates.csv')
grupo=csv('groups.csv')
mem=csv('membership.csv')
stopifnot(nrow(cdata)==6L,nrow(skin_rates)==40L,nrow(grupo)==72L,nrow(mem)==6L,
          all(cdata$n==c(2612,1510,417,258,152,498)),all(cdata$change<0),
          sum(cdata$copy_peer_gap<0)==4,all(abs(cdata$copy_agrees_pct-cdata$reader_peer-cdata$copy_peer_gap)<1e-7))
gradecols=c(blue,warm);shapes=c(21,22)
fmt=function(v,k=2)number(v,FALSE,k)
pct=function(v,k=2)paste0(fmt(v,k),'%')
ci=function(v,l,h)paste0(number(v),' (',number(l),' to ',number(h),')')
marks=function(g,x,y,col,shape,size=2.17)g$point(x,y,col,shape,size,col,.18)
score1=function(){
  z=cdata[1,];u=keyed(csv('same_lesions.csv'),'rule','Original classifier')
  adj=keyed(csv('peer_interval.csv'),'label','peer')
  stopifnot(abs(u$source_gap-z$accuracy_gap)<1e-7,abs(u$peer_gap-z$peer_gap)<1e-7,
            abs(u$change-z$change)<1e-7,adj$high>0,adj$low<0)
  g=page(157)
  g$header(1,3.8,'a','Agreement on 2,612 biopsied lesions')
  g$key(3,11,'Biopsy',blue,21)
  g$key(34,11,'Peer vote',warm,22)
  # Separate tracks show the paired scores without suggesting a proven reversal of rank.
  x=linear(65,85,21,80)
  score=c(z$ai_clinical,z$reader_clinical,z$ai_peer,z$reader_peer)
  stopifnot(all(score>65),all(score<85))
  for(i in 1:2){
    j=i+2
    y=c(22.2,40.2)[i]
    g$txt(2,y,c('AI','Reader')[i],7.7,ink,TRUE)
    g$seg(x(score[i]),y,x(score[j]),y,partner,.65)
    marks(g,x(score[i]),y,blue,21,2.55)
    marks(g,x(score[j]),y,warm,22,2.55)
    g$txt(x(score[i]),y-4.6,pct(score[i]),8.8,ink,FALSE,.5)
    g$txt(x(score[j]),y+4.6,pct(score[j]),8.8,ink,FALSE,.5)
  }
  g$axis(x,seq(65,85,5),52,52,'Agreement (%)',zero=FALSE)
  g$seg(85,1,85,62,rulecol,.54)
  g$header(89,3.8,'b','AI minus reader (95% intervals)')
  pos=linear(-16,16,132,180)
  g$rect(89,181,40.5,51.4,wash)
  g$seg(pos(0),10,pos(0),52,zeroInk,.54,2)
  values=c(z$accuracy_gap,z$peer_gap,z$peer_gap,z$change)
  low=c(u$source_lo,u$peer_lo,adj$low,u$change_lo)
  high=c(u$source_hi,u$peer_hi,adj$high,u$change_hi)
  for(i in 1:4){
    lev=c(14,24,34,46)[i]
    co=c(blue,warm,warm,ink)[i]
    g$txt(90,lev-2,c('Biopsy','Peer vote','Peer vote, adjusted','Change in gap')[i],7.42,ink,i==4)
    g$txt(90,lev+2.1,ci(values[i],low[i],high[i]),8.8,ink,i==4)
    whiskers(g,pos,lev,values[i],low[i],high[i],co,c(21,22,22,23)[i],i==3)
  }
  g$seg(89,40.5,181,40.5,rulecol,.54)
  g$axis(pos,c(-15,-10,-5,0,5,10,15),10,52,'Percentage points',c('-15','-10','-5','0','+5','+10','+15'),FALSE)
  g$seg(2,65,181,65,rulecol,.2)
  g$header(1,70.2,'c','Agreement on positive and negative cases')
  g$txt(2,78,'Case group',7.4,quiet,TRUE)
  g$txt(c(55.5,74.8,181),78,c('AI (%)','Reader (%)','Gap (95% interval)'),7.34,quiet,TRUE,1)
  g$txt(82,78,'Favours reader',7.18,quiet)
  g$txt(138,78,'Favours AI',7.18,quiet,FALSE,1)
  f=linear(-30,30,81,138)
  g$seg(2,81,181,81,sepcol,.25)
  k=skin_rates[skin_rates$study=='histology',]
  k$cell=paste(k$scored_by,k$group)
  stopifnot(all(k$group_by==k$scored_by))
  rates=c('positive','negative','all','equal_weight')
  k=keyed(k,'cell',c(paste('clinical',rates),paste('vote',rates)))
  stopifnot(nrow(k)==8,abs(k$gap_pp[3]-z$accuracy_gap)<1e-7,abs(k$gap_pp[7]-z$peer_gap)<1e-7)
  g$rect(2,181,98.5,115.2,wash)
  g$seg(f(c(-20,-10,10,20)),81,f(c(-20,-10,10,20)),116,guide,.54)
  g$axis(f,seq(-30,30,10),81,116,'AI minus reader (percentage points)',c('-30','-20','-10','0','+10','+20','+30'))
  for(i in 1:4){
    yy=c(86,94.1,103,111)[i]
    j=if(i%%2==1)1 else 2
    m=c(1,5,2,6)[i]
    d=k[m,]
    stopifnot(d$group==if(i<=2)'positive' else 'negative')
    g$txt(2.3,yy,c('Biopsy positive','Vote positive','Biopsy negative','Vote negative')[i],8.8,ink,FALSE)
    g$txt(c(55.5,74.8),yy,fmt(c(d$ai_pct,d$reader_pct)),7.55,ink,FALSE,1)
    whiskers(g,f,yy,d$gap_pp,d$lower_pp,d$upper_pp,gradecols[j],shapes[j])
    g$txt(181,yy,ci(d$gap_pp,d$lower_pp,d$upper_pp),7.32,ink,FALSE,1)
  }
  # A part-to-whole display of the absolute shortfall, using one denominator.
  # The signed positive agreement gap and its interval appear in panel c.
  v=keyed(csv('positive-votes.csv'),'study','histology')
  shortfall=-v$vote_positive_gap_pp
  components=-c(v$negative_pp,v$positive_pp)
  stopifnot(v$records==z$n,all(is.finite(components)),all(components>0),
    abs(shortfall+k$gap_pp[5])<1e-7,abs(sum(components)-shortfall)<1e-7,
    abs(v$expected_vote_positive-v$negative_vote_positive-v$positive_vote_positive)<1e-7,
    all(abs(components-100*c(v$negative_reader-v$negative_ai,v$positive_reader-v$positive_ai)/v$expected_vote_positive)<1e-7))
  div=2+179*c(0,cumsum(components))/shortfall
  mid=(div[1:2]+div[2:3])/2
  g$seg(2,128.5,181,128.5,rulecol,.54)
  g$header(1,133.7,'d',paste0('Contributions to the ',fmt(shortfall),'-point gap on positive votes (post hoc)'))
  g$txt(mid,141,c('Biopsy negative','Biopsy positive'),8.8,ink,FALSE,.5)
  g$rect(div[1],div[2]-.23,144.5,154.1,negcol)
  g$rect(div[2]+.23,div[3],144.5,154.1,paleBlue)
  g$txt(mid[1],149.3,paste0(fmt(components[1]),' points from fewer false alarms'),9.2,'white',TRUE,.5)
  g$txt(mid[2],149.3,paste0(fmt(components[2]),' points'),9.2,ink,TRUE,.5)
  g$draw('fig1')
}

gastric=function(){
  g=page(157)
  x=mem[mem$study=='multicenter/binary',];n=x$records
  p=grupo[grupo$study=='multicenter/binary'&grupo$group=='positive',]
  p$key=paste(p$group_by,p$scored_by)
  p=keyed(p,'key',c('clinical clinical','clinical vote','vote vote'))
  stopifnot(nrow(x)==1,n==417,nrow(p)==3,all(p$group_by==c('clinical','clinical','vote')),
           all(p$scored_by==c('clinical','vote','vote')),abs(x$clinical1_vote1+x$clinical1_vote0-98)<1e-6,
           abs(x$clinical1_vote1+x$clinical0_vote1-x$expected_vote_positive)<1e-6)
  g$header(1,3.3,'a','Overlap between positive laboratory tests and positive votes')
  g$txt(2,10.5,'Epstein-Barr virus (EBV) status in 417 patients with gastric cancer',7.62,quiet)
  sums=c(x$clinical1_vote0,x$clinical1_vote1,x$clinical0_vote1)
  xx=46+134*c(0,cumsum(sums))/sum(sums)
  mids=(xx[1:3]+xx[2:4])/2
  g$txt(mids,19,c('Test only','Both positive','Vote only'),7.4,quiet,TRUE,.5)
  g$txt(2,27.65,'Test positive',7.6,ink,TRUE);g$txt(41,27.65,fmt(x$clinical_positive,0),8.8,ink,FALSE,1)
  g$txt(2,38.35,'Vote positive',7.6,ink,TRUE);g$txt(41,38.35,fmt(x$expected_vote_positive,1),8.8,ink,FALSE,1)
  for(i in 1:2){
    y=c(27.65,38.35)[i]
    for(j in i:(i+1)){
      col=c(blue,'#A8DCD3','#BF482F')[j]
      g$rect(xx[j]+.18,xx[j+1]-.18,y-4.85,y+4.85,col)
      g$txt(mids[j],y,fmt(sums[j],1),9.4,if(j==2)ink else 'white',TRUE,.5)
    }
  }
  g$txt(2,49,paste0('Both methods classified ',fmt(x$clinical0_vote0,1),' tumours as negative on average. The aligned sections count the same tumours.'),7.36,quiet)
  g$seg(2,54,181,54,sepcol,.23)
  g$header(1,59.6,'b','Only the first comparison measures sensitivity for EBV')
  g$txt(c(2,33),67.5,c('Positive by','Scored by'),7.35,quiet,TRUE)
  g$txt(c(66,87,181),67.5,c('AI (%)','Reader (%)','Gap (95% interval)'),7.3,quiet,TRUE,1)
  g$txt(93,67.5,'Favours reader',7.25,quiet,FALSE)
  g$txt(138,67.5,'Favours AI',7.25,quiet,FALSE,1)
  g$seg(2,70.8,181,70.8,sepcol,.22)
  g$rect(2,181,81,91,wash)
  f=linear(-20,40,93,138)
  g$seg(f(20),70.9,f(20),101,guide,.54)
  g$axis(f,c(-20,0,20,40),70.9,101,'AI minus reader (percentage points)',c('-20','0','+20','+40'))
  for(i in 1:3){
    y=76+(i-1)*10
    g$txt(2.3,y,c('Test (98)','Test (98)','Vote (96.6)')[i],8.8,ink,FALSE)
    g$txt(33,y,c('Test','Vote','Vote')[i],8.8,ink,FALSE)
    g$txt(c(66,87),y,fmt(c(p$ai_pct[i],p$reader_pct[i])),7.62,ink,FALSE,1)
    whiskers(g,f,y,p$gap_pp[i],p$lower_pp[i],p$upper_pp[i],c(blue,warm,warm)[i],c(21,22,22)[i])
    g$txt(181,y,ci(p$gap_pp[i],p$lower_pp[i],p$upper_pp[i]),7.28,ink,FALSE,1)
  }
  # A different question from panel b. These are all-patient paired estimates.
  h=keyed(csv('gastric-benchmark.csv'),'contrast',c('expected_peer','peer','peer_minus_expected'))
  stopifnot(all(h$patients==n),all(h$df==n-1),
            abs(h$estimate_pp[2]-cdata$peer_gap[3])<1e-7,
            abs(h$estimate_pp[2]-h$estimate_pp[1]-h$estimate_pp[3])<1e-7,
            all(abs(h$upper_pp-h$estimate_pp-qt(.975,h$df)*h$se_pp)<1e-6),
            all(abs(h$lower_pp-h$estimate_pp+qt(.975,h$df)*h$se_pp)<1e-6))
  g$seg(2,113,181,113,sepcol,.23)
  g$header(1,118.2,'c','Observed and expected gaps for all 417 patients (post hoc)')
  ax=linear(-15,0,79,138)
  g$txt(181,118.4,'Gap (95% interval)',8.8,quiet,TRUE,1)
  g$rect(2,181,137.2,145.4,wash)
  g$seg(ax(c(-10,-5)),122.5,ax(c(-10,-5)),145.9,guide,.54)
  g$axis(ax,seq(-15,0,5),122.5,145.9,'Difference (percentage points)',c('-15','-10','-5','0'))
  for (i in 1:3) {
    y=c(125.5,132.9,141.3)[i]
    co=c(grey,warm,ink)[i]
    g$txt(2.3,y,c('Expected gap under voting','Observed gap under voting','Observed minus expected')[i],8.8,co,i==3)
    whiskers(g,ax,y,h$estimate_pp[i],h$lower_pp[i],h$upper_pp[i],co,c(24,22,23)[i],i==1)
    g$txt(181,y,ci(h$estimate_pp[i],h$lower_pp[i],h$upper_pp[i]),8.8,co,i==3,1)
  }
  g$draw('fig2')
}

copy_panel=function(){
  g=page(141)
  z=cdata;labs=c('Biopsied skin lesions','Skin challenge images','Gastric, multicentre','Gastric, TCGA','Endoscopy, external','Endoscopy, internal')
  g$header(1,3.6,'a','Voting shifted all six gaps towards readers')
  g$key(118,3.6,'Diagnosis',blue,21);g$key(150,3.6,'Peer vote',warm,22)
  x=linear(-15,15,83,138)
  g$txt(2,12,'Series',7.5,quiet,TRUE)
  g$txt(c(76,162,181),12,c('Sample','Clinical gap','Peer gap'),7.45,quiet,TRUE,1)
  g$txt(83,12,'Favours reader',7.26,quiet);g$txt(138,12,'Favours AI',7.26,quiet,FALSE,1)
  g$seg(2,15,181,15,sepcol,.2)
  yy=c(19.4,26,33.7,40.3,48,54.6)
  g$rect(2,181,30.25,43.85,wash)
  g$seg(x(c(-10,-5,5,10)),15,x(c(-10,-5,5,10)),58.7,guide,.54)
  g$axis(x,c(-15,-10,-5,0,5,10,15),15,58.7,'AI minus reader (percentage points)',c('-15','-10','-5','0','+5','+10','+15'))
  for(i in 1:6){
    y=yy[i]
    g$txt(2.1,y,labs[i],7.55,ink,i==1);g$txt(76,y,paste(count(z$n[i]),c('lesions','images','patients','slides','lesions','lesions')[i]),7.55,ink,i==1,1)
    x0=x(z$accuracy_gap[i]);x1=x(z$peer_gap[i])
    g$seg(x0,y,x1,y,partner,.64)
    marks(g,x0,y,blue,21);marks(g,x1,y,warm,22)
    g$txt(162,y,number(z$accuracy_gap[i]),8.8,ink,i==1,1);g$txt(181,y,number(z$peer_gap[i]),8.8,ink,i==1,1)
  }
  g$seg(2,70,181,70,sepcol,.21)
  g$header(1,75,'b','Agreement with a peer vote when the clinical diagnosis replaces AI')
  g$txt(2,82.6,'Series',7.48,quiet,TRUE)
  g$txt(c(57,76,181),82.6,c('Copy (%)','Reader (%)','Gap (95% interval)'),7.35,quiet,TRUE,1)
  g$txt(83,82.6,'Favours reader',7.12,quiet);g$txt(138,82.6,'Favours copy',7.12,quiet,FALSE,1)
  g$seg(2,85.5,181,85.5,sepcol,.21)
  x=linear(-8,8,83,138)
  g$rect(2,181,100.6,114.4,wash)
  g$seg(x(c(-4,4)),85.5,x(c(-4,4)),127.9,guide,.54)
  g$axis(x,c(-8,-4,0,4,8),85.5,127.9,'Copy minus reader (percentage points)',c('-8','-4','0','+4','+8'))
  for(i in 1:6){
    y=yy[i]+70.4
    g$txt(2.1,y,labs[i],7.5,ink,i==1)
    g$txt(c(57,76),y,fmt(c(z$copy_agrees_pct[i],z$reader_peer[i])),8.8,ink,i==1,1)
    if(is.finite(z$copy_low[i])){
      whiskers(g,x,y,z$copy_peer_gap[i],z$copy_low[i],z$copy_high[i],warm,22)
      value=ci(z$copy_peer_gap[i],z$copy_low[i],z$copy_high[i])
    }else {
      g$point(x(z$copy_peer_gap[i]),y,'white',24,2.25,edge=warm,stroke=.42)
      value=paste0(number(z$copy_peer_gap[i]),' (no interval)')
    }
    g$txt(181,y,value,8.8,ink,i==1,1)
  }
  g$draw('fig3')
}
score1()
gastric()
copy_panel()

# Supplementary figures 1-7
if (!("--main" %in% commandArgs(trailingOnly = TRUE))) {
  settings <- function(){
    q=csv('gastric_contrasts.csv')
    v=csv('gastric_trios.csv')
    v=keyed(v[v$site=='multicenter',],'partition',1:20)
    v=sort(v$change_pp)
    q$combo=paste(q$group,q$target)
    q=keyed(q,'combo',paste(rep(c('EBV negative','EBV positive','observed','equal weights'),each=3),rep(c('source','peer','change'),4)))
    stopifnot(length(v)==20,max(v)<0,nrow(q)==12)
    ss=cdata;ss$ai_shift_pp=ss$ai_change;ss$reader_shift_pp=ss$reader_change;ss$gap_shift_pp=ss$change
    A=ss$accuracy_gap;H=ss$peer_gap
    stopifnot(all(abs(H-A-ss$gap_shift_pp)<1e-7))
    g=page(144)
    g$header(1,3.1,'a','Changes when the vote replaced the diagnosis')
    g$key(111,3.2,'AI',ink,21)
    g$key(135,3.2,'Reader',violet,24)
    g$txt(2,10.5,'Clinical task',7.4,axisInk,TRUE)
    g$txt(c(136,155,181),10.5,c('AI','Reader','AI minus reader'),7.25,axisInk,TRUE,1)
    x=linear(-12,9,47,120)
    g$txt(47,10.5,'Score fell',7.6,axisInk)
    g$txt(120,10.5,'Score rose',7.6,axisInk,FALSE,1)
    g$seg(2,13.5,181,13.5,rulecol,.22)
    labs=cdata$label
    stopifnot(all(ss$ai_shift_pp >= -12),all(ss$reader_shift_pp<=9))
    for(i in 1:6){
      y=17.5+(i-1)*6.1
      if (i%%2==0)g$rect(2,181,y-2.86,y+2.86,wash)
      g$txt(2.5,y,labs[i],7.5)
      f0=x(ss$ai_shift_pp[i]);f1=x(ss$reader_shift_pp[i])
      g$seg(f0,y,f1,y,partner,.55)
      marks(g,f0,y,ink,21)
      marks(g,f1,y,violet,24)
      g$txt(c(136,155),y,number(c(ss$ai_shift_pp[i],ss$reader_shift_pp[i])),7.55,ink,FALSE,1)
      g$txt(181,y,number(ss$gap_shift_pp[i]),7.55,ink,TRUE,1)
    }
    g$axis(x,c(-12,-8,-4,0,4,8),13.5,51.5,'Score change (percentage points)',c('-12','-8','-4','0','+4','+8'),zero=TRUE)
    g$seg(2,62.45,181,62.45,rulecol,.54)
    g$header(1,66.5,'b','How the change varied with the mix of gastric tumours')
    z=q[q$target=='change',];s=q[q$target=='source',];h=q[q$target=='peer',]
    stopifnot(all(z$n==c(319,98,417,417)),max(abs(h$gap_pp-s$gap_pp-z$gap_pp))<1e-7)
    stopifnot(abs(z$gap_pp[3]-cdata$change[3])<1e-7, abs(z$gap_pp[4]-mean(z$gap_pp[1:2]))<1e-7)
    g$txt(2,73.5,'Fixed patient groups',7.2,axisInk,TRUE)
    g$txt(c(57,76,181),73.5,c('Clinical gap','Peer gap','Change (95% interval)'),7.2,axisInk,TRUE,1)
    f=linear(-50,10,82,139)
    g$seg(2,76,181,76,rulecol,.22)
    g$rect(2,181,89.5,95.6,wash)
    g$axis(f,c(-50,-40,-30,-20,-10,0,10),76,103.0,'Change in gap (percentage points)',c('-50','-40','-30','-20','-10','0','+10'))
    for(i in 1:4){
      y=79.9+6.39*(i-1)
      g$txt(2.25,y,c('EBV negative (319)','EBV positive (98)','All patients (417)','Equal weights (417)')[i],7.45,ink,i==3)
      g$txt(57,y,number(s$gap_pp[i]),8.8,ink,i==3,1)
      g$txt(76,y,number(h$gap_pp[i]),8.8,ink,i==3,1)
      whiskers(g,f,y,z$gap_pp[i],z$low_pp[i],z$high_pp[i],bright,21)
      g$txt(181,y,labelCI(z$gap_pp[i],z$low_pp[i],z$high_pp[i]),7.3,ink,i==3,1)
    }
    g$seg(2,114,181,114,rulecol,.54)
    g$header(1,118.5,'c','Change for each choice of three pathologists')
    w=linear(-9,0,48,177)
    g$txt(2,124.1,'20 overlapping panels',7.4,ink,TRUE)
    g$txt(2,129.6,'Same 417 patients',7.25,quiet)
    g$axis(w,seq(-9,0),119.8,131,'Change in gap (percentage points)')
    g$txt(w(0)-1.5,122.9,'No change',7.15,quiet,FALSE,1)
    yoffset=numeric()
    for(i in seq_along(v)){
      level=0
      while(any(abs(w(v[i])-w(v[seq_along(yoffset)]))<2.54 & yoffset==level))level=level+1
      yoffset=c(yoffset,level)
      g$point(w(v[i]),128.5-2.79*level,bright,21,2.1,bright,.12)
    }
    g$draw('figS4')
  }
  verification_picture <- function() {
   u=keyed(csv('held_evidence.csv'),'held',c(530,988,1222)); v=keyed(csv('route_inputs.csv'),'route','all')
   stopifnot(nrow(u)==3,u$held[1]==530,u$held[2]==988,u$held[3]==1222,
             all(abs(u$known_net_pp - u$unresolved_pp - u$low_pp)<1e-8),
             all(abs(u$known_net_pp + u$unresolved_pp - u$high_pp)<1e-8),
             length(unique(u$peer_pp))==1,all(u$free+u$held==1222),
             abs(u$low_pp[3]-v$source_pp[1])<1e-8)
   g=page(124)
   g$header(1,3.1,'a','How the diagnosis was established for 1,222 lesions')
   # Bar widths represent true case counts, not the fraction of model-reader discordance.
   n=c(u$held[1],diff(u$held))
   edge=2+c(0,cumsum(n))*179/sum(n)
   labs=c('Tissue diagnosis','Stable on serial imaging','Other evidence')
   cols=c(blue,'#A8DCD3','#DDDDDF')
   for (i in 1:3) {
     mid=(edge[i]+edge[i+1])/2
     g$rect(edge[i]+.18,edge[i+1]-.18,9,23,cols[i])
     g$txt(mid,13.6,labs[i],8.8,if(i==1)'white'else ink,FALSE,.5)
     g$txt(mid,18.9,count(n[i]),9.4,if(i==1)'white'else ink,TRUE,.5)
   }
   g$txt(2,28.4,'Other evidence comprised expert consensus (230) or confocal microscopy with consensus (4).',7.3,quiet)
   g$seg(2,33.2,181,33.2,rulecol,.54)
   g$header(1,38.0,'b','Range of possible accuracy differences by evidence accepted')
   f=linear(-.6,9,72,178)
   g$txt(2,47,'Diagnoses held fixed',7.5,quiet,TRUE)
   g$txt(66,47,'Free to vary',7.45,quiet,TRUE,1)
   g$txt(f(u$peer_pp[1]),47,paste('Peer gap',number(u$peer_pp[1])),7.7,warm,TRUE,.5)
   g$seg(f(c(0,2,4,6,8)),50,f(c(0,2,4,6,8)),98,guide,.18)
   g$seg(f(0),50,f(0),98,zeroInk,.54)
   g$seg(f(u$peer_pp[1]),50,f(u$peer_pp[1]),98,warm,.52,2)
   ys=c(59.5,74.5,89)
   for(i in 1:3){
      yy=ys[i];cl=c(blue,bright,grey)[i]
      g$txt(2,yy,c("Tissue only","Tissue and serial imaging","All recorded diagnoses")[i],7.55,ink,FALSE)
      g$txt(66,yy,count(u$free[i]),7.6,quiet,FALSE,1)
      if(i<3){
        g$seg(f(u$low_pp[i]),yy,f(u$high_pp[i]),yy,cl,1.05)
        g$point(f(c(u$low_pp[i],u$high_pp[i])),yy,cl,21,2.15,cl,.18)
        for (x in c(u$low_pp[i],u$high_pp[i])) {
           g$rect(f(x)-5.7,f(x)+5.7,yy-7.5,yy-2.9,'white')
           g$txt(f(x),yy-5.3,number(x),7.55,cl,TRUE,.5)
        }
      } else {
        g$point(f(u$low_pp[i]),yy,cl,23,2.95,cl,.2)
        g$rect(f(u$low_pp[i])-5.7,f(u$low_pp[i])+5.7,yy-7.5,yy-2.9,'white')
        g$txt(f(u$low_pp[i]),yy-5.3,number(u$low_pp[i]),7.55,cl,TRUE,.5)
      }
   }
   g$axis(f,c(0,2,4,6,8),98,98,'AI minus reader (percentage points)',zero=FALSE)
   g$seg(f(-.5),98,f(0),98,quiet,.24);g$seg(f(8),98,f(9),98,quiet,.24)
   g$txt(2,100,'Positive gaps favour AI',7.4,axisInk)
   g$seg(2,110.2,181,110.2,rulecol,.22)
   g$txt(2,114.55,"Tissue alone",7.45,ink,TRUE)
   g$txt(49,114.55,"Both zero and the peer gap are possible.",7.45,ink)
   g$txt(2,120.05,"Tissue and serial imaging",7.45,ink,TRUE)
   g$txt(49,120.05,paste0("Even the smallest possible gap exceeds the peer gap by ",number(u$min_source_minus_peer_pp[2],FALSE)," points."),7.45,ink)
   g$draw("figS3")
  }
  all_questions <- function(){
    g=page(160)
    studies=c('multicenter/binary','tcga/binary','external/invasive','external/neoplasia',
              'internal/invasive','internal/neoplasia')
    labels=c('Gastric, multicentre','Gastric, TCGA','External, invasive','External, neoplasia','Internal, invasive','Internal, neoplasia')
    lo=violet;hi=sea
    g$header(1,3.2,'a','Detecting a difference between gaps')
    g$header(100,3.2,'b','Coverage of the clinical gap')
    g$key(3,11,'Simple random sample',lo,24)
    g$key(53,11,'Weighted sample',hi,23)
    g$seg(106,11,114,11,axisInk,.35,2);g$txt(116,11,'Target of 95% coverage',7.25,axisInk)
    g$txt(2,18.6,'List and task',7.25,axisInk,TRUE)
    g$txt(42,18.6,'Checks',7.25,axisInk,TRUE,1)
    g$txt(72,18.6,'Correct conclusions (%)',7.25,axisInk,TRUE,.5)
    g$txt(141,18.6,'Coverage (%)',7.25,axisInk,TRUE,.5)
    f=linear(0,100,50,92);h=linear(90,100,113,177)
    tick=c(0,25,50,75,100);tick2=c(90,92,95,98,100)
    start=22;dh=6.62;end=start+18*dh
    for(i in c(1,3,5))g$rect(2,181,start+3*dh*(i-1),start+3*dh*i,wash)
    g$seg(f(tick),start,f(tick),end,'#DBDBDD',.54,1)
    g$seg(h(tick2[tick2!=95]),start,h(tick2[tick2!=95]),end,'#DBDBDD',.54,1)
    g$rect(98,107,start-1,end+6,'white')
    g$seg(102.5,start,102.5,end+1,rulecol,.22)
    g$seg(h(95),start,h(95),end,axisInk,.31,2)
    for(i in seq_along(studies)){
      top=start+3*(i-1)*dh
      g$seg(2,top,181,top,rulecol,.19)
      g$txt(2,top+dh*1.5,labels[i],7.35,ink,TRUE)
      for(j in 1:3){
        y=top+(j-.5)*dh
        aa0=do.call(rbind,lapply(c('dissent','proportional'),function(s) pick(studies[i],c(5,10,20)[j],s,'Jeffreys')))
        stopifnot(all(aa0$covered>=9000))
        g$txt(42,y,aa0$checks[1],7.5,ink,j==2,1)
        for(pts in list(f(aa0$peer_right/100),h(aa0$covered/100))){
          g$seg(pts[1],y-1.29,pts[2],y+1.29,partner,.32)
          g$point(pts[1],y-1.29,lo,24,1.70,edge=lo,stroke=.18)
          g$point(pts[2],y+1.29,hi,23,1.70,edge=hi,stroke=.18)
        }
      }
    }
    g$seg(2,end,181,end,rulecol,.19)
    g$txt(f(tick),end+4.1,tick,7.3,quiet,FALSE,.5)
    g$txt(h(tick2),end+4.1,tick2,7.3,quiet,FALSE,.5)
    g$seg(2,148.2,181,148.2,rulecol,.54)
    g$txt(2,152,'Each row shows 10,000 samples. Bold numbers mark the sample sizes closest to 10% of each series.',7.45,quiet)
    g$txt(2,157,'The panels use different scales. Detecting a change in the gap can leave the ranking unclear.',7.45,quiet)
    g$draw('figS6')
  }
  # All inputs in this file are study-level aggregates.
  allresults=csv('audit_comparisons.csv')
  series=c('multicenter/binary','tcga/binary','external/invasive','external/neoplasia','internal/invasive','internal/neoplasia')
  labels=c('Gastric, multicentre','Gastric, TCGA','External, invasive','External, neoplasia','Internal, invasive','Internal, neoplasia')
  pick=function(s,pct=10,design='proportional',band='Jeffreys'){
    z=allresults[allresults$study==s & allresults$pct==pct & allresults$panel=='rotating' &
        allresults$sampling==design & allresults$interval==band,]
    stopifnot(nrow(z)==1,z$zero_right+z$zero_wrong+z$zero_open==10000,z$peer_right+z$peer_wrong+z$peer_open==10000)
    z
  }
  ok='#0D716F';bad='#BA412A';open='#DDDDDF'
  choices <- function(){
    g=page(132)
    # Each plotted width is proportional to the number of outcomes, including small nonzero counts.
    for (k in 1:3){
      xx=c(2,61,119)[k]
      g$rect(xx,xx+3.45,1.8,5.25,c(ok,open,bad)[k])
      g$txt(xx+5.1,3.55,c('Correct ranking','No clear ranking','Wrong ranking')[k],7.65,ink,TRUE)
    }
    g$txt(2,11.5,'Clinical task',7.35,axisInk,TRUE)
    g$txt(2,16.2,'Cases checked',7.2,axisInk)
    g$txt(43,16.2,'Sampling',7.35,axisInk,TRUE)
    for (b in 1:2){
      left=c(62,124)[b]
      g$header(left,10.65,letters[b],c('Jeffreys prior','Uniform prior')[b])
      g$txt(left+c(14,33,56.8),16.2,c('Correct','Unclear','Wrong'),7.3,axisInk,TRUE,1)
    }
    top=19.6;dh=16.4
    for(i in 1:6){
      row=top+(i-1)*dh
      if(i%%2==0)g$rect(2,181,row,row+dh,wash)
      g$seg(2,row,181,row,rulecol,.17)
      a0=pick(series[i])
      stopifnot(a0$records==c(417,258,152,152,498,498)[i],a0$checks==c(42,26,15,15,50,50)[i],is.numeric(a0$records))
      g$txt(2.4,row+3.15,labels[i],7.4,ink,TRUE)
      g$txt(2.4,row+8,paste0(a0$checks,' of ',a0$records,' cases'),7.22,quiet)
      same=a0$target_pp*a0$peer_pp>0
      stopifnot(a0$peer_pp!=0, a0$target_pp!=0, same == (i<=3), same || a0$target_pp>0)
      winner=if(a0$target_pp>0)'AI' else 'readers'
      msg=if(same) paste('Both favour',winner) else 'Vote reverses order'
      g$txt(2.4,row+12.75,msg,7.28,quiet,FALSE)
      
      for(k in 1:2){
        y=row+2.6+(k-1)*7.84
        g$txt(43,y+1.74,c('Simple','Weighted')[k],7.36,ink,FALSE)
        for(b in 1:2){
          left=c(62,124)[b]
          z=pick(series[i],10,c('dissent','proportional')[k],c('Jeffreys','uniform')[b])
          values=c(z$zero_right,z$zero_open,z$zero_wrong)
          edge=left+c(0,cumsum(values)/10000*56.8)
          for(t in 1:3){
            if(values[t]>0)g$rect(edge[t],edge[t+1],y-1.03,y+1.03,c(ok,open,bad)[t])
            g$txt(left+c(14,33,56.8)[t],y+3.15,count(values[t]),8.8,if(t==2)quiet else ink,values[t]>0&&t==3,1)
          }
        }
      }
    }
    g$seg(2,top+6*dh,181,top+6*dh,rulecol,.22)
    g$txt(2,122.25,'Each bar shows 10,000 samples. In the last three tasks readers led by vote, but AI was more accurate.',7.23,quiet)
    g$txt(2,127.25,'Simple sampling draws disagreements at random. Weighted sampling favours cases where more readers disagree with AI.',7.23,quiet)
    g$draw('figS5')
  }
  scope <- function(){
    g=page(121)
    g$header(1,3.55,'a','Cases available for each comparison')
    g$rect(2,181,7.8,14.65,'#EAEAEB')
    g$txt(2,11,'Source',7.43,axisInk,TRUE)
    g$txt(55,11,'Starting set',7.43,axisInk,TRUE)
    g$txt(112,11,'Scored',7.43,axisInk,TRUE)
    g$txt(181,11,'Clinical reference',7.43,axisInk,TRUE,1)
    src=c('Skin, primary','Skin, challenge','Gastric, multicentre','Gastric, TCGA','Endoscopy, external','Endoscopy, internal')
    denom=c('3,085 biopsied lesions','1,512 images','417 patients','258 slides','152 lesions','498 lesions')
    keep=paste(count(cdata$n),c('lesions','images','patients','slides','lesions','lesions'))
    truth=c('Histology','Mixed evidence','EBV test','Sequencing','Pathology','Pathology')
    stopifnot(identical(as.numeric(gsub('[^0-9]','',keep)),as.numeric(cdata$n)))
    for(i in 1:6){
      y=18+(i-1)*6.9
      g$seg(2,y-3.35,181,y-3.35,rulecol,.18)
      g$txt(2,y,src[i],8.8,ink,FALSE)
      g$txt(55,y,denom[i],7.6)
      g$seg(93,y,106,y,grey,.32,arrow=grid::arrow(length=grid::unit(1.4,'mm'),type='closed'))
      g$txt(112,y,keep[i],8.8,ink,TRUE)
      g$txt(181,y,truth[i],7.45,ink,FALSE,1)
    }
    g$seg(2,55.9,181,55.9,rulecol,.54)
    g$header(1,62.3,'b','Two ways to score the same decisions')
    g$rect(2,51,70,94,wash)
    g$txt(26.5,77,'AI and one reader',7.65,ink,TRUE,.5)
    g$txt(26.5,85,'Same case',7.55,quiet,FALSE,.5)
    g$seg(51,82,58,82,axisInk,.33);g$seg(58,76,58,88,axisInk,.33)
    for(i in 1:2){
      y=c(76,88)[i];co=c(blue,warm)[i]
      for(xx in c(58,129))g$seg(xx,y,xx+7,y,axisInk,.33,arrow=grid::arrow(length=grid::unit(1.2,'mm'),type='closed'))
      g$rect(67,129,y-5,y+5,c(paleBlue,paleRust)[i])
      g$rect(67,68,y-5,y+5,co)
      g$txt(98,y,c('Recorded clinical diagnosis','Majority of three other answers')[i],7.48,co,TRUE,.5)
      g$point(140,y,co,c(21,22)[i],2.2,co)
      g$txt(143.5,y,c('Clinical gap','Peer gap')[i],8.8,ink,TRUE)
    }
    g$seg(2,98,181,98,rulecol,.54)
    g$header(1,102.7,'c','Which cases count as positive?')
    g$txt(2,110,'Sensitivity',7.42,ink,TRUE)
    g$txt(66,110,'How often did each side detect a clinically positive case?',7.42)
    g$txt(2,117,'Agreement on vote-positive cases',7.42,ink,TRUE)
    g$txt(66,117,'When the vote was positive, how often did each side agree?',7.42)
    g$draw('figS1')
  }
  stress <- function(){
    z=csv('synthetic_stress.csv')
    w=csv('synthetic_normal.csv')
    # These artificial profiles deliberately have the same accuracy and peer gap.
    get=function(key,odds,band){
      if(band %in% c('sampling_normal','peer_centered')){
        v=w[w$study==key & w$odds==odds & w$checks==40 & w$sampling=='proportional'&w$interval==band,]
      }else v=z[z$profile==key & z$odds==odds & z$checks==40 & z$sampling=='proportional'&z$method==band,]
      stopifnot(nrow(v)==1,v$covered+v$peer_wrong==10000,v$peer_right==0,v$clinical_pp==v$peer_pp)
      v$peer_wrong/100
    }
    g=page(132)
    g$txt(2,3.7,'False signals in synthetic cases',9.7,ink,TRUE)
    g$txt(2,10,'Both gaps were \u22127 points. The cells show false signals when checks favoured AI errors, neither side or correct AI calls.',7.55,quiet)
    g$header(48,20,'a','Constant chance of an AI win')
    g$header(118,20,'b','Varying chance of an AI win')
    g$txt(2,27.3,'Interval method',7.5,ink,TRUE)
    phr=c('Conservative','Normal','Jeffreys prior','Uniform prior','Peer-centred prior')
    kinds=c('conservative','sampling_normal','Jeffreys','uniform','peer_centered')
    # One continuous sequential scale, with a shared key for both panels.
    heat <- function(v) rgb(colorRamp(c('#F2F5F9','#C4D8EC','#89B1D6','#4575A7','#173764'))(v/55),maxColorValue=255)
    for(b in 1:2){
      left=c(49,119)[b]
      for(i in 1:3)g$txt(left+9.8+20.75*(i-1),27.3,c('AI errors','Random','AI correct')[i],7.26,axisInk,i==2,.5)
      for(j in 1:5){
        y=34.3+(j-1)*11.0
        if(b==1)g$txt(2,y,phr[j],7.63,ink,TRUE)
        for(i in 1:3){
          start=left+(i-1)*20.75
          v=get(c('equal_constant','equal_varying')[b],c(.5,1,2)[i],kinds[j])
          stopifnot(v>=0,v<=55)
          co=heat(v)
          # Pick the higher-contrast foreground for each tile, including intermediate shades.
          srgb=as.numeric(col2rgb(co))/255
          light=ifelse(srgb<=.04045,srgb/12.92,((srgb+.055)/1.055)^2.4)
          lum=sum(c(.2126,.7152,.0722)*light)
          contrast=c((lum+.05)/.05,1.05/(lum+.05))
          stopifnot(max(contrast)>4.5)
          foreground=c('black','white')[which.max(contrast)]
          g$rect(start,start+19.74,y-5.08,y+5.08,co)
          g$txt(start+9.87,y,sprintf('%.2f%%',v),7.45,foreground,i==2,.5)
        }
      }
    }
    g$txt(2,91,'AI errors',7.65,ink,TRUE);g$txt(26,91,'Within a disagreement group, checks favoured cases where AI was wrong.',7.53)
    g$txt(2,98,'Random',7.65,ink,TRUE);g$txt(26,98,'Checking did not depend on whether AI was right.',7.53)
    g$txt(2,105,'AI correct',7.65,ink,TRUE);g$txt(26,105,'Within a disagreement group, checks favoured cases where AI was right.',7.53)
    g$seg(2,112,181,112,rulecol,.23)
    g$txt(2,118,'Each percentage comes from 10,000 samples. Each sample includes 40 of 400 invented cases.',7.53,quiet)
    g$txt(2,125.5,'False signals (%)',8.8,ink,TRUE)
    stops <- seq(0,55,length.out=181)
    positions <- seq(49,175,length.out=181)
    # Slightly overlap adjacent fills to avoid hairline seams in PDF readers.
    g$rect(positions[1:180],positions[2:181]+.26,123.35,127.35,heat((stops[1:180]+stops[2:181])/2))
    g$txt(45,125.5,'0',8.8,ink,FALSE,1)
    g$txt(177,125.5,'55',8.8,ink,FALSE,0)
    g$draw('figS7')
  }

  skin_checks=function(){
    d=csv('categories.csv');v=csv('routes.csv');m=csv('comparisons.csv')
    d=keyed(d,'code',c('NV','BKL','MEL','BCC','DF','AKIEC','VASC'))
    m=keyed(m,'sample','Primary evaluation')
    v=keyed(v,'route',c('Tissue','All other routes','Tissue, nevi','Other methods, nevi'))
    bands=csv('skin-bands-by-class.csv')
    g=page(157)
    stopifnot(sum(d$n)==2612,abs(sum(d$contribution_pp)-m$shift[1])<1e-6)
    g$header(1,3.3,'a','Contribution of each diagnosis to the total change')
    g$txt(181,3.4,'Contribution (points)',7.42,ink,TRUE,1)
    y=11+5.1*(0:6)
    x=linear(-10,1,58,148)
    g$seg(x(seq(-10,-2,2)),7.5,x(seq(-10,-2,2)),44.6,guide,.54)
    g$axis(x,c(-10,-8,-6,-4,-2,0,1),7.5,44.6,'Contribution to the change in gap (percentage points)',zero=FALSE)
    g$seg(x(0),7.5,x(0),44.6,zeroInk,.54)
    g$txt(2,y,paste0(d$label,' (',count(d$n),')'),7.45)
    for (i in seq_len(7)){
      g$rect(min(x(d$contribution_pp[i]),x(0)),max(x(d$contribution_pp[i]),x(0)),
             y[i]-1.26,y[i]+1.26,if(i<=2)blue else '#91989F')
    }
    g$txt(181,y,number(d$contribution_pp),7.42,ink,FALSE,1)
    g$seg(2,56.6,181,56.6,rulecol,.54)
    g$header(1,61.2,'b','Lesion mix by number of responses')
    g$txt(2,66.6,'Responses',7.3,quiet,TRUE)
    g$txt(c(40,65),66.6,c('All lesions','Non-target'),7.3,quiet,TRUE,1)
    g$txt(74,66.6,'Change in the gap',7.3,quiet,TRUE)
    g$key(145.3,66.6,'All',sea,21)
    g$key(161.6,66.6,'Non-target',violet,24)
    cuts=c('4 or 5','6 to 10','11 to 20','21 or more')
    n_all=keyed(bands[bands$tissue_class=='all',],'responses',cuts)
    n_other=keyed(bands[bands$tissue_class=='other',],'responses',cuts)
    stopifnot(sum(n_all$lesions)==2612,sum(n_other$lesions)==1443,
              all(n_other$lesions<=n_all$lesions),
              all(abs(n_other$peer_pp-n_other$clinical_pp-n_other$change_pp)<1e-7))
    h=linear(-30,0,74,136)
    g$seg(2,69.9,181,69.9,rulecol,.2)
    g$seg(h(c(-30,-20,-10)),70,h(c(-30,-20,-10)),96.45,guide,.18)
    for(i in 1:4){
      y=74+6.45*(i-1)
      g$txt(2,y,n_all$responses[i],7.45)
      g$txt(c(40,65),y,count(c(n_all$lesions[i],n_other$lesions[i])),7.45,ink,FALSE,1)
      x=h(c(n_all$change_pp[i],n_other$change_pp[i]))
      g$seg(x[1],y-1.35,x[2],y+1.35,partner,.52)
      g$point(x[1],y-1.35,sea,21,1.8,edge=sea)
      g$point(x[2],y+1.35,violet,24,1.67,edge=violet)
      g$txt(154.2,y,number(n_all$change_pp[i]),8.8,ink,FALSE,1)
      g$txt(181,y,number(n_other$change_pp[i]),8.8,ink,FALSE,1)
    }
    g$axis(h,c(-30,-20,-10,0),70,96.45,'Change within each group (percentage points)')
    g$seg(2,108.3,181,108.3,rulecol,.54)
    g$header(1,112.8,'c','Benign challenge lesions by source of diagnosis')
    x=linear(-24,2,65,135.7)
    g$txt(57.5,117,'Clinical gap',7.3,quiet,TRUE,1)
    g$txt(181,117,'Change (95% interval)',7.31,quiet,TRUE,1)
    rawgaps=keyed(csv('route_gaps.csv'),'route',v$route)
    stopifnot(all(rawgaps$n==v$n),all(abs(rawgaps$change-v$est)<1e-7))
    g$axis(x,c(-24,-20,-16,-12,-8,-4,0,2),119.5,146,'Change within each group (percentage points)')
    for(i in 1:4) {
      j=i
      co=if(i%%2==1)blue else grey
      y=c(123,129,136.6,142.6)[i]
      g$txt(2,y,c('Histology (317)','Other methods (692)','Nevi, histology (210)','Nevi, other methods (560)')[i],7.42)
      g$txt(57.5,y,number(rawgaps$source_gap[i]),7.5,ink,FALSE,1)
      whiskers(g,x,y,v$est[j],v$lo[j],v$hi[j],co,if(i%%2==1)21 else 22)
      g$txt(181,y,ci(v$est[j],v$lo[j],v$hi[j]),7.4,ink,FALSE,1)
    }
    g$seg(2,132.8,181,132.8,rulecol,.18)
    g$draw('figS2')
  }
  scope()
  skin_checks()
  verification_picture()
  settings()
  choices()
  all_questions()
  stress()
}

})
