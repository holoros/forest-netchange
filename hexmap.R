# Gross and net forest land change by region, US Forest Service FIA remeasured plots (public tables; no coordinates)
suppressMessages(library(data.table))
d <- Sys.getenv("FIA_DIR", "fia")
sts <- sub("_PLOT.csv$", "", list.files(d, "_PLOT.csv$"))
rd <- function(s, t, cols) fread(file.path(d, paste0(s, "_", t, ".csv")), select = cols,
  colClasses = list(character = intersect(cols, c("CN","PLT_CN","PREV_PLT_CN","EVAL_CN","STRATUM_CN"))))
one <- function(s) {
  ev <- rd(s,"POP_EVAL",c("CN","EVALID","END_INVYR","LOCATION_NM"))
  ty <- rd(s,"POP_EVAL_TYP",c("EVAL_CN","EVAL_TYP"))
  # WY has remeasured plots but no published EXPCHNG evaluation: latest EXPCURR strata, remeasured plots only
  typ <- if (s=="WY") "EXPCURR" else "EXPCHNG"
  ev <- ev[CN %chin% ty[EVAL_TYP == typ, EVAL_CN]]
  if (!nrow(ev)) { message("no change eval: ", s); return(NULL) }
  # statewide evaluations only: a sub-state evaluation (e.g., "Texas(East)") would drop part of the state
  if (any(!grepl("(", ev$LOCATION_NM, fixed=TRUE))) ev <- ev[!grepl("(", LOCATION_NM, fixed=TRUE)]
  pa <- rd(s,"POP_PLOT_STRATUM_ASSGN",c("PLT_CN","STRATUM_CN","EVALID"))[EVALID %in% ev$EVALID]
  n <- merge(pa[, .N, EVALID], ev, by="EVALID")
  use <- n[order(-END_INVYR, -N)][1]
  pa <- pa[EVALID == use$EVALID]
  st <- rd(s,"POP_STRATUM",c("CN","EXPNS","ADJ_FACTOR_SUBP","P2POINTCNT"))
  p <- merge(pa, st, by.x="STRATUM_CN", by.y="CN")
  p <- merge(p, rd(s,"PLOT",c("CN","REMPER","LAT","LON")), by.x="PLT_CN", by.y="CN")
  if (s=="WY") { a0 <- sum(st$EXPNS*st$ADJ_FACTOR_SUBP*st$P2POINTCNT*(st$CN %chin% p$STRATUM_CN))
    p <- p[!is.na(REMPER) & REMPER>0 & PLT_CN %chin% rd(s,"SUBP_COND_CHNG_MTRX","PLT_CN")$PLT_CN]
    a1 <- sum(st$EXPNS*st$ADJ_FACTOR_SUBP*st$P2POINTCNT*(st$CN %chin% p$STRATUM_CN))
    message("WY remeasured plots ", nrow(p), "; strata area kept ", round(a1/a0,4), "; area Mac ", round(a1/1e6,1)) }
  m <- rd(s,"SUBP_COND_CHNG_MTRX",c("PLT_CN","PREV_PLT_CN","SUBP","SUBPTYP","CONDID","PREVCOND","SUBPTYP_PROP_CHNG"))[SUBPTYP==1 & PLT_CN %chin% p$PLT_CN]
  co <- rd(s,"COND",c("PLT_CN","CONDID","COND_STATUS_CD","PRESNFCD"))
  m <- merge(m, co, by=c("PLT_CN","CONDID"))
  m <- merge(m, co[,.(PREV_PLT_CN=PLT_CN, PREVCOND=CONDID, S1=COND_STATUS_CD, P1=PRESNFCD)], by=c("PREV_PLT_CN","PREVCOND"))
  m <- m[COND_STATUS_CD %in% 1:4 & S1 %in% 1:4]
  use_ <- function(x) x %in% c(10:19, 30:39)
  L <- quote(S1==1 & COND_STATUS_CD!=1); G <- quote(S1!=1 & COND_STATUS_CD==1)
  y <- m[, .(loss = sum(SUBPTYP_PROP_CHNG*eval(L))/4, gain = sum(SUBPTYP_PROP_CHNG*eval(G))/4,
    loss_use = sum(SUBPTYP_PROP_CHNG*(eval(L) & use_(PRESNFCD)))/4,
    gain_use = sum(SUBPTYP_PROP_CHNG*(eval(G) & use_(P1)))/4), PLT_CN]
  p <- merge(p, y, by="PLT_CN", all.x=TRUE)
  v <- c("loss","gain","loss_use","gain_use")
  for (j in v) set(p, which(is.na(p[[j]])), j, 0)
  ok <- !is.na(p$REMPER) & p$REMPER > 0
  for (j in v) set(p, NULL, j, ifelse(ok, p[[j]]/p$REMPER, 0))
  p[, wt := EXPNS]
  if (s=="WY") p[, wt := EXPNS*P2POINTCNT/.N, by=STRATUM_CN]
  p[, `:=`(net = gain - loss, state = s, end = use$END_INVYR, rem = ifelse(ok, REMPER, NA))]
  p[]
}
x <- rbindlist(lapply(sts, one))
reg <- list(South=c("AL","AR","FL","GA","KY","LA","MS","NC","OK","SC","TN","TX","VA"),
  "New England"=c("CT","ME","MA","NH","RI","VT"), "Mid Atlantic"=c("DE","MD","NJ","NY","PA","WV"),
  "North Central"=c("IL","IN","IA","KS","MI","MN","MO","NE","ND","OH","SD","WI"),
  West=c("AZ","CA","CO","ID","MT","NV","NM","OR","UT","WA","WY"))
x[, region := rep(names(reg), lengths(reg))[match(state, unlist(reg))]]

# totals check, expansion weighted (thousand acres per year)
w <- x$wt*x$ADJ_FACTOR_SUBP/1e3
tot <- x[, .(loss=sum(w[.I]*loss), gain=sum(w[.I]*gain), net=sum(w[.I]*net), loss_use=sum(w[.I]*loss_use), gain_use=sum(w[.I]*gain_use)), by=.(osi11 = state %in% c("GA","TX","NC","FL","AR","AL","VA","MS","MO","SC","TN"))]
print(tot); print(tot[, lapply(.SD,sum), .SDcols=2:6]); fwrite(tot,"osi11_check.csv")

# CONUS Albers (EPSG:5070 parameters, GRS80)
alb <- function(lon,lat){ a<-6378137; f<-1/298.257222101; e<-sqrt(2*f-f^2); r<-pi/180
  q <- function(p) (1-e^2)*(sin(p)/(1-e^2*sin(p)^2) - log((1-e*sin(p))/(1+e*sin(p)))/(2*e))
  m <- function(p) cos(p)/sqrt(1-e^2*sin(p)^2)
  p1<-29.5*r; p2<-45.5*r; p0<-23*r; l0<--96*r
  n <- (m(p1)^2-m(p2)^2)/(q(p2)-q(p1)); C <- m(p1)^2+n*q(p1)
  rho <- a*sqrt(C-n*q(lat*r))/n; rho0 <- a*sqrt(C-n*q(p0))/n; th <- n*(lon*r-l0)
  list(X=rho*sin(th), Y=rho0-rho*cos(th)) }
hexbin <- function(X,Y,w){ s<-w/sqrt(3); q<-(sqrt(3)/3*X - Y/3)/s; r<-(2/3*Y)/s; z<- -q-r
  rq<-round(q); rr<-round(r); rz<-round(z); dq<-abs(rq-q); dr<-abs(rr-r); dz<-abs(rz-z)
  a <- dq>dr & dq>dz; rq[a] <- -rr[a]-rz[a]; b <- !a & dr>dz; rr[b] <- -rq[b]-rz[b]
  list(q=rq,r=rr,cx=s*sqrt(3)*(rq+rr/2), cy=s*1.5*rr) }
x <- x[!is.na(LAT) & !is.na(LON)]
xy <- alb(x$LON,x$LAT); x[, `:=`(X=xy$X, Y=xy$Y)]
grid <- function(km){ h <- hexbin(x$X,x$Y,km*1000); d <- cbind(x[,.(loss,gain,net,loss_use,gain_use)], q=h$q,r=h$r,cx=h$cx,cy=h$cy)
  d[, .(n=.N, loss_use=100*mean(loss_use), gain_use=100*mean(gain_use), net_use=100*mean(gain_use-loss_use), net=100*mean(net)), .(q,r,cx,cy)] }
g12 <- grid(12); g50 <- grid(50)
fwrite(g12,"hex12.csv"); fwrite(g50,"hex50.csv")
for (g in list(g12,g50)) cat("hexes",nrow(g),"median plots",median(g$n),"share with any change",round(mean(g$loss_use>0|g$gain_use>0),3),"\n")

library(ggplot2)
st <- as.data.table(map_data("state")); s2 <- alb(st$long,st$lat); st[, `:=`(X=s2$X,Y=s2$Y)]
poly <- function(g,km){ s<-km*1000/sqrt(3); ang <- (30+60*0:5)*pi/180
  g[, id := .I]; g[rep(seq_len(.N),each=6)][, `:=`(px=cx+s*cos(ang), py=cy+s*sin(ang))][] }
lim <- 0.8
base <- function(d, v, title, sub=NULL) ggplot() +
  geom_polygon(data=d, aes(px,py,group=id,fill=pmax(pmin(get(v),lim),-lim)), colour=NA) +
  geom_path(data=st, aes(X,Y,group=group), linewidth=0.15, colour="grey35") + coord_equal() +
  scale_fill_gradient2(low="#B2501F", mid="#EEE9DC", high="#1F6F43", midpoint=0, limits=c(-lim,lim),
    breaks=c(-lim,-lim/2,0,lim/2,lim), labels=c("≤ −0.8","−0.4","0","+0.4","≥ +0.8"), name="Percent of land area per year") +
  labs(title=title, subtitle=sub) + theme_void(base_size=11) +
  theme(legend.position="bottom", legend.key.width=unit(1.6,"cm"), legend.title=element_text(vjust=1),
    plot.title=element_text(face="bold"), plot.background=element_rect(fill="white",colour=NA))
p12 <- poly(g12,12); p50 <- poly(g50,50)
p12[, loss_neg := -loss_use]
note <- "US Forest Service FIA public plot locations; Wyoming from 2021-2023 remeasured plots"
pl <- list(base(p12,"loss_neg","a) Forest lost to development or farming, 12 km"),
  base(p12,"gain_use","b) Forest gained from development or farming, 12 km"),
  base(p12,"net_use","c) Net of a and b, 12 km"), base(p50,"net_use","d) Net of a and b, 50 km"))
library(grid)
png("fig_hex_4panel.png", width=13, height=9.4, units="in", res=220, bg="white")
grid.newpage(); pushViewport(viewport(layout=grid.layout(3,2,heights=unit(c(1,1,0.06),c("null","null","null")))))
for (i in 1:4) print(pl[[i]] + theme(legend.position=if(i>2)"bottom" else "none"), vp=viewport(layout.pos.row=(i+1)%/%2, layout.pos.col=2-i%%2))
grid.text(note, vp=viewport(layout.pos.row=3, layout.pos.col=1:2), gp=gpar(fontsize=9)); dev.off()
ggsave("fig_hex_net12.png", base(p12,"net_use","Net forest change tied to development and farming", "12 km hexagons, percent of land area per year") + labs(caption=note), width=8, height=5.6, dpi=250)
ggsave("fig_hex_net50.png", base(p50,"net_use","Where forest is losing ground to development and farming", "Net change, 50 km hexagons, percent of land area per year") + labs(caption=note), width=8, height=5.6, dpi=250)
cat("DONE\n")
