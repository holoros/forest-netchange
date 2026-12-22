# Gross and net forest land change by region, US Forest Service FIA remeasured plots (public tables; no coordinates)
suppressMessages(library(data.table))
d <- Sys.getenv("FIA_DIR"); stopifnot(nzchar(d))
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


fs <- rbindlist(lapply(unique(x$state), function(st) { co <- rd(st,"COND",c("PLT_CN","COND_STATUS_CD","CONDPROP_UNADJ"))
  co[, .(f=sum(CONDPROP_UNADJ[COND_STATUS_CD==1],na.rm=TRUE)), PLT_CN] }))
x <- merge(x, fs, by="PLT_CN", all.x=TRUE)
x[, `:=`(v=100*(gain_use-loss_use), a=wt*ADJ_FACTOR_SUBP)]
x <- x[is.finite(a) & a>0]
for (km in c(75,100,150)) { h <- hexbin(x$X,x$Y,km*1000); d <- cbind(x[,.(v,a,f)], q=h$q,r=h$r,cx=h$cx,cy=h$cy)
  g <- d[, { m <- sum(a*v)/sum(a); n <- .N
     .(n=n, net=m, se=sqrt(sum(a^2*(v-m)^2)*n/max(n-1,1))/sum(a), nz=sum(v!=0), forest=100*weighted.mean(f,a,na.rm=TRUE)) }, .(q,r,cx,cy)]
  fwrite(g, sprintf("wstat%d.csv",km))
  s <- g[n>=30 & forest>=5]
  cat(km,"km hexes",nrow(g),"n<30",g[,sum(n<30)],"forest<5",g[,sum(forest<5 & n>=30)],"median n",median(g$n),
    "sig neg",s[net < -1.96*se,.N],"sig pos",s[se>0 & net>1.96*se,.N],"of",nrow(s),"sig with <5 nonzero",s[se>0 & abs(net)>1.96*se & nz<5,.N],"\n") }
