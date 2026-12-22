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
  cat_ <- function(code, st) fifelse(st %in% 3:4, "water", fifelse(code %in% 10:19, "ag", fifelse(code %in% 30:39, "dev", fifelse(code %in% 20:29, "range", fifelse(is.na(code), "nocode", "other")))))
  m[, `:=`(isL = S1==1 & COND_STATUS_CD!=1, isG = S1!=1 & COND_STATUS_CD==1)]
  m[, `:=`(cl = cat_(PRESNFCD, COND_STATUS_CD), cg = cat_(P1, S1))]
  K <- c("ag","dev","range","water","nocode","other")
  y <- m[, c(list(loss = sum(SUBPTYP_PROP_CHNG*isL)/4, gain = sum(SUBPTYP_PROP_CHNG*isG)/4),
    setNames(lapply(K, function(k) sum(SUBPTYP_PROP_CHNG*(isL & cl==k))/4), paste0("loss_",K)),
    setNames(lapply(K, function(k) sum(SUBPTYP_PROP_CHNG*(isG & cg==k))/4), paste0("gain_",K))), PLT_CN]
  p <- merge(p, y, by="PLT_CN", all.x=TRUE)
  v <- setdiff(names(y), "PLT_CN")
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

VV <- setdiff(grep("^(loss|gain)", names(x), value=TRUE), character(0))
x[, `:=`(net_all = gain-loss, net_dev = gain_dev-loss_dev, net_ag = gain_ag-loss_ag, net_use = gain_dev+gain_ag-loss_dev-loss_ag)]
V <- c(VV, "net_all","net_dev","net_ag","net_use")
x[, north3 := fifelse(region=="South","South", fifelse(region=="West","West","North"))]
# stratified totals (acres a year) by state, 3 regions, 5 regions, CONUS
s <- x[, c(list(n=.N, A=EXPNS[1]*ADJ_FACTOR_SUBP[1]*P2POINTCNT[1]), setNames(lapply(.SD, mean), paste0("m_",V)), setNames(lapply(.SD, var), paste0("v_",V))),
       by=.(north3,region,state,STRATUM_CN), .SDcols=V]
est <- function(dt) rbindlist(lapply(V, function(j) { tot <- sum(dt$A*dt[[paste0("m_",j)]])
  vv <- sum(dt$A^2*ifelse(dt$n>1, dt[[paste0("v_",j)]], 0)/dt$n); data.table(var=j, ac=round(tot), se=round(sqrt(vv))) }))
st <- s[, est(.SD), by=state]; st <- merge(st, x[, .(plots=.N, end=end[1]), state], by="state")
fwrite(st, "dash_state.csv")
rg <- rbind(s[, est(.SD), by=.(region=north3)], s[region %in% c("New England","Mid Atlantic","North Central"), est(.SD), by=region], cbind(region="CONUS", est(s)))
fwrite(rg, "dash_region.csv")
# hexagons, 100 km, public plot locations, weighted ratio with linearized SE (as stats6.R)
src <- readLines("../netchange_viz_20261205/stats6.R"); i <- grep("^alb <- function", src); j <- grep("^x <- x\\[!is.na\\(LAT\\)", src); eval(parse(text=src[i:(j-1)]))
x <- x[!is.na(LAT) & !is.na(LON)]; xy <- alb(x$LON,x$LAT); x[, `:=`(X=xy$X, Y=xy$Y)]
fs <- rbindlist(lapply(unique(x$state), function(st) { co <- rd(st,"COND",c("PLT_CN","COND_STATUS_CD","CONDPROP_UNADJ")); co[, .(f=sum(CONDPROP_UNADJ[COND_STATUS_CD==1],na.rm=TRUE)), PLT_CN] }))
x <- merge(x, fs, by="PLT_CN", all.x=TRUE); x[, a := wt*ADJ_FACTOR_SUBP]; x <- x[is.finite(a) & a>0]
set.seed(1); x <- x[sample(.N)]   # row-order safety: results must not depend on order
for (km in c(75,100,150)) {
h <- hexbin(x$X,x$Y,km*1000); x[, `:=`(q=h$q, r=h$r, cx=h$cx, cy=h$cy)]
M <- c(use="net_use", dev="net_dev", ag="net_ag", all="net_all")
g <- x[, { o <- list(n=.N, forest=100*weighted.mean(f,a,na.rm=TRUE), acres=sum(a))
  for (k in names(M)) { v <- 100*get(M[[k]]); m <- sum(a*v)/sum(a); o[[paste0(k,"_net")]] <- m
    o[[paste0(k,"_se")]] <- sqrt(sum(a^2*(v-m)^2)*.N/max(.N-1,1))/sum(a); o[[paste0(k,"_nz")]] <- sum(v!=0) }
  o }, .(q,r,cx,cy)]
fwrite(g, sprintf("dash_hex%d.csv",km))
o <- fread(sprintf("../netchange_viz_20261205/wstat%d.csv",km)); mm <- merge(g, o, by=c("q","r"))
cat(km,"km hex", nrow(g), "old", nrow(o), "matched", nrow(mm), "maxdiff net", max(abs(mm$use_net-mm$net)), "se", max(abs(mm$use_se-mm$se),na.rm=TRUE), "n", max(abs(mm$n.x-mm$n.y)), "\n")
s <- g[n>=30 & forest>=5]
for (k in names(M)) cat("  ",km,k,"shown",nrow(s),"gray",nrow(g)-nrow(s),"outlined",sum(s[[paste0(k,"_se")]]>0 & abs(s[[paste0(k,"_net")]])>1.96*s[[paste0(k,"_se")]]),"loss",sum(s[[paste0(k,"_se")]]>0 & s[[paste0(k,"_net")]] < -1.96*s[[paste0(k,"_se")]]),"\n")
}
# state outlines and region borders in the same projection
suppressMessages(library(ggplot2)); sm <- as.data.table(map_data("state")); a <- alb(sm$long, sm$lat); sm[, `:=`(X=round(a$X), Y=round(a$Y))]
fwrite(sm[, .(X,Y,group,region)], "dash_states_xy.csv")
print(rg[var %in% c("net_all","net_use","net_dev","net_ag","loss","gain","gain_nocode","loss_range","loss_dev","gain_dev")][, dcast(.SD, region~var, value.var="ac")])
