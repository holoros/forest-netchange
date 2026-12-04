# Three-region lead map: hex net change (public FIA plot locations) with region borders and totals
suppressMessages({library(data.table); library(ggplot2); library(grid)})
src <- readLines("hexmap.R"); i <- grep("^alb <- function", src); j <- grep("^hexbin <- function", src); eval(parse(text=src[i:(j-1)]))
g <- fread("hex50.csv"); s <- 50000/sqrt(3); ang <- (30+60*0:5)*pi/180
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
lim <- 0.8; ink <- "#1F2A24"
m <- ggplot() +
  geom_polygon(data=g, aes(px,py,group=id,fill=pmax(pmin(net_use,lim),-lim))) +
  geom_path(data=st, aes(X,Y,group=group), linewidth=0.15, colour="grey45") +
  geom_segment(data=b, aes(X,Y,xend=Xe,yend=Ye), linewidth=1.1, colour=ink, lineend="round") +
  geom_text(data=lab, aes(X,Y,label=lab), fontface="bold", size=5, colour=ink) + coord_equal() +
  scale_fill_gradient2(low="#B2501F", mid="#EEE9DC", high="#1F6F43", midpoint=0, limits=c(-lim,lim),
    breaks=c(-lim,-lim/2,0,lim/2,lim), labels=c("≤ −0.8","−0.4","0","+0.4","≥ +0.8"), name="Percent of land area per year") +
  theme_void(base_size=11) + theme(legend.position="bottom", legend.key.width=unit(1.5,"cm"), legend.key.height=unit(0.3,"cm"), legend.title=element_text(vjust=1))
r <- fread("regions3.csv")
val <- function(rg, v) { x <- r[region==rg & var==v]; k <- 1000*x$thousand_ac
  paste0(if (k>0) "+" else "−", format(signif(abs(k), if (abs(k)>=1e5) 3 else 2), big.mark=",", scientific=FALSE, trim=TRUE),
         if (abs(x$thousand_ac) < 1.96*x$se) "*" else "") }
box <- function(rg, i) { col <- if (r[region==rg & var=="net_use", thousand_ac] < 0) "#B2501F" else "#1F6F43"
  vp <- viewport(layout.pos.row=3, layout.pos.col=i)
  tx <- function(label, y, size, face="plain", colr=ink) grid.text(label, y=y, gp=gpar(fontsize=size, fontface=face, col=colr), vp=vp)
  tx(toupper(rg), 0.88, 12, "bold"); tx(val(rg,"net_use"), 0.66, 21, "bold", col); tx("acres a year", 0.50, 9)
  tx(paste0("Development ", val(rg,"net_dev")), 0.34, 10); tx(paste0("Farming ", val(rg,"net_ag")), 0.21, 10)
  tx(paste0("All forest change ", val(rg,"net")), 0.07, 10, colr="grey35") }
png("fig_map3.png", width=8, height=8.2, units="in", res=260, bg="white")
pushViewport(viewport(layout=grid.layout(4,3, heights=unit(c(0.75,5.5,1.55,0.4),"in"))))
grid.text("Three regions, three forest stories", x=0.03, y=0.68, just="left", gp=gpar(fontsize=18, fontface="bold", col=ink), vp=viewport(layout.pos.row=1, layout.pos.col=1:3))
grid.text("Net forest gained from or lost to development and farming, 50 km hexagons", x=0.03, y=0.22, just="left", gp=gpar(fontsize=11, col=ink), vp=viewport(layout.pos.row=1, layout.pos.col=1:3))
print(m, vp=viewport(layout.pos.row=2, layout.pos.col=1:3))
box("North",1); box("South",2); box("West",3)
grid.text("US Forest Service FIA public plot locations. Wyoming estimated from plots remeasured 2021–2023.\n* 95% sampling interval includes zero.", gp=gpar(fontsize=8, col="grey30"), vp=viewport(layout.pos.row=4, layout.pos.col=1:3))
invisible(dev.off()); cat("edges", nrow(b), "\n")
