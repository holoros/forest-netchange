# Three-region lead map, regions ordered South, North, West as in the other figures; map7.R with the fine print moved to the caption.
# Inputs: hexmap.R and regions3.csv (this repository) and dash_hex100.csv (holoros/forest-change-dashboard).
# Usage: Rscript viz_20261224/map8.R <dash_hex100.csv> <out.png>, run from the repository root
ag <- commandArgs(TRUE)
suppressMessages({library(data.table); library(ggplot2); library(grid)})
src <- readLines("hexmap.R"); i <- grep("^alb <- function", src); j <- grep("^hexbin <- function", src); eval(parse(text=src[i:(j-1)]))
g <- fread(ag[1])[, .(cx, cy, n, forest, net=use_net, se=use_se)]; g[, `:=`(low = n<30, nofor = n>=30 & forest<5)]; g[, sig := !low & !nofor & se>0 & abs(net)>1.96*se]
cat("sig", g[sig==TRUE,.N], "of", g[low==FALSE & nofor==FALSE,.N], "\n"); s <- 100000/sqrt(3); ang <- (30+60*0:5)*pi/180
g[, id := .I]; g <- g[rep(seq_len(.N), each=6)]; g[, `:=`(px=cx+s*cos(ang), py=cy+s*sin(ang))]
st <- as.data.table(map_data("state")); a <- alb(st$long, st$lat); st[, `:=`(X=a$X, Y=a$Y)]
reg <- list(South=c("AL","AR","FL","GA","KY","LA","MS","NC","OK","SC","TN","TX","VA"),
  West=c("AZ","CA","CO","ID","MT","NV","NM","OR","UT","WA","WY"))
rn <- function(x) { ab <- state.abb[match(x, tolower(state.name))]
  fifelse(ab %in% reg$South, "South", fifelse(ab %in% reg$West, "West", "North"), na="North") }
st[, region := rn(region)]
# region borders: polygon edges shared by two different regions
e <- st[, .(x1=long, y1=lat, x2=shift(long,-1), y2=shift(lat,-1), region), group][!is.na(x2)]
e[, k := { p <- sprintf("%.3f_%.3f", x1, y1); q <- sprintf("%.3f_%.3f", x2, y2); fifelse(p<q, paste(p,q), paste(q,p)) }]
b <- e[k %in% e[, uniqueN(region), k][V1>1, k]][!duplicated(k)]
p1 <- alb(b$x1,b$y1); p2 <- alb(b$x2,b$y2); b[, `:=`(X=p1$X, Y=p1$Y, Xe=p2$X, Ye=p2$Y)]
lab <- data.table(lab=c("WEST","SOUTH","NORTH"), lon=c(-122.5,-77.5,-80), lat=c(31.5,28,49.6)); a <- alb(lab$lon, lab$lat); lab[, `:=`(X=a$X, Y=a$Y)]
lim <- 0.4; ink <- "#1F2A24"
m <- ggplot() +
  geom_polygon(data=g, aes(px,py,group=id,fill=pmax(pmin(net,lim),-lim))) +
  geom_polygon(data=g[low==TRUE | nofor==TRUE], aes(px,py,group=id), fill="#CFCFCF") +
  geom_path(data=st, aes(X,Y,group=group), linewidth=0.25, colour="grey45") +
  geom_polygon(data=g[sig==TRUE], aes(px,py,group=id), fill=NA, colour="black", linewidth=0.55) +
  geom_segment(data=b, aes(X,Y,xend=Xe,yend=Ye), linewidth=1.1, colour=ink, lineend="round") +
  geom_text(data=lab, aes(X,Y,label=lab), fontface="bold", size=5, colour=ink) + coord_equal() +
  scale_fill_gradient2(low="#8C510A", mid="#F2F0EA", high="#01665E", midpoint=0, limits=c(-lim,lim),
    breaks=c(-lim,-lim/2,0,lim/2,lim), labels=c("≤ −0.4\nnet loss","−0.2","0","+0.2","≥ +0.4\nnet gain"), name="Percent of land\narea per year   ") +
  theme_void(base_size=13) + theme(legend.position="bottom", legend.key.width=unit(1.5,"cm"), legend.key.height=unit(0.3,"cm"), legend.title=element_text(vjust=1))
r <- fread("regions3.csv")
val <- function(rg, v) { x <- r[region==rg & var==v]; k <- 1000*x$thousand_ac
  paste0(if (k>0) "+" else "−", format(signif(abs(k), if (abs(k)>=1e5) 3 else 2), big.mark=",", scientific=FALSE, trim=TRUE),
         if (abs(x$thousand_ac) < 1.96*x$se) "*" else "") }
fmt <- function(k) format(if (abs(k)<1e4) signif(abs(k),1) else signif(abs(k),2), big.mark=",", scientific=FALSE, trim=TRUE)
sg <- function(k) paste0(if (k>0) "+" else "−", fmt(k))
box <- function(rg, i) { u <- r[region==rg & var=="net_use"]; k <- 1000*u$thousand_ac; lo <- k-1960*u$se; hi <- k+1960*u$se; lo <- signif(lo,2); hi <- signif(hi,2)
  zero <- lo<0 & hi>0; col <- if (zero) "grey25" else if (k<0) "#8C510A" else "#01665E"
  vp <- viewport(layout.pos.row=3, layout.pos.col=i)
  tx <- function(label, y, size, face="plain", colr=ink) grid.text(label, y=y, gp=gpar(fontsize=size, fontface=face, col=colr), vp=vp)
  tx(toupper(rg), 0.91, 13, "bold"); tx(sg(k), 0.73, 22, "bold", col); tx("acres a year", 0.59, 11)
  tx(paste0("95% interval ", sg(lo), " to ", sg(hi)), 0.48, 10, colr="grey25")
  # bound if all regrowth with no recorded earlier use came from development or farming (dash_region.csv net_use + gain_nocode: South -277, West +22 thousand ac/yr)
  alt <- c(North="No unrecorded regrowth", South="\u2212280,000 if unrecorded regrowth counted", West="+22,000 if unrecorded regrowth counted")
  tx(alt[[rg]], 0.37, 9, "italic", "grey25")
  tx(paste0("Development ", val(rg,"net_dev")), 0.25, 11); tx(paste0("Farming ", val(rg,"net_ag")), 0.15, 11)
  tx(paste0("All forest change ", val(rg,"net")), 0.05, 11, colr="grey30") }
png(ag[2], width=8, height=8.35, units="in", res=260, bg="white")
pushViewport(viewport(layout=grid.layout(4,3, heights=unit(c(0.75,5.5,1.75,0.35),"in"))))
grid.text("Where forest is losing and gaining ground", x=0.03, y=0.68, just="left", gp=gpar(fontsize=18, fontface="bold", col=ink), vp=viewport(layout.pos.row=1, layout.pos.col=1:3))
grid.text("Net change from trades with development and farming, 100 km hexagons", x=0.03, y=0.22, just="left", gp=gpar(fontsize=11, col=ink), vp=viewport(layout.pos.row=1, layout.pos.col=1:3))
print(m, vp=viewport(layout.pos.row=2, layout.pos.col=1:3))
box("South",1); box("North",2); box("West",3)
grid.text("* 95% interval includes zero. Authors' analysis of U.S. Forest Service FIA data, not yet peer reviewed.", gp=gpar(fontsize=11, col="grey20"), vp=viewport(layout.pos.row=4, layout.pos.col=1:3))
invisible(dev.off()); cat("edges", nrow(b), "\n")
