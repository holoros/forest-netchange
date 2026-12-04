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
  p <- merge(p, rd(s,"PLOT",c("CN","REMPER")), by.x="PLT_CN", by.y="CN")
  if (s=="WY") { a0 <- sum(st$EXPNS*st$ADJ_FACTOR_SUBP*st$P2POINTCNT*(st$CN %chin% p$STRATUM_CN))
    p <- p[!is.na(REMPER) & REMPER>0 & PLT_CN %chin% rd(s,"SUBP_COND_CHNG_MTRX","PLT_CN")$PLT_CN]
    a1 <- sum(st$EXPNS*st$ADJ_FACTOR_SUBP*st$P2POINTCNT*(st$CN %chin% p$STRATUM_CN))
    message("WY remeasured plots ", nrow(p), "; strata area kept ", round(a1/a0,4), "; area Mac ", round(a1/1e6,1)) }
  m <- rd(s,"SUBP_COND_CHNG_MTRX",c("PLT_CN","PREV_PLT_CN","SUBP","SUBPTYP","CONDID","PREVCOND","SUBPTYP_PROP_CHNG"))[SUBPTYP==1 & PLT_CN %chin% p$PLT_CN]
  co <- rd(s,"COND",c("PLT_CN","CONDID","COND_STATUS_CD","PRESNFCD"))
  m <- merge(m, co, by=c("PLT_CN","CONDID"))
  m <- merge(m, co[,.(PREV_PLT_CN=PLT_CN, PREVCOND=CONDID, S1=COND_STATUS_CD)], by=c("PREV_PLT_CN","PREVCOND"))
  m <- m[COND_STATUS_CD %in% 1:4 & S1 %in% 1:4]
  y <- m[, .(f1 = sum(SUBPTYP_PROP_CHNG*(S1==1))/4,
             loss = sum(SUBPTYP_PROP_CHNG*(S1==1 & COND_STATUS_CD!=1))/4,
             gain = sum(SUBPTYP_PROP_CHNG*(S1!=1 & COND_STATUS_CD==1))/4,
             loss_dev = sum(SUBPTYP_PROP_CHNG*(S1==1 & COND_STATUS_CD!=1 & PRESNFCD %in% 30:39), na.rm=TRUE)/4,
             loss_ag = sum(SUBPTYP_PROP_CHNG*(S1==1 & COND_STATUS_CD!=1 & PRESNFCD %in% 10:19), na.rm=TRUE)/4,
             loss_range = sum(SUBPTYP_PROP_CHNG*(S1==1 & COND_STATUS_CD!=1 & PRESNFCD %in% 20:29), na.rm=TRUE)/4), PLT_CN]
  p <- merge(p, y, by="PLT_CN", all.x=TRUE)
  v <- c("f1","loss","gain","loss_dev","loss_ag","loss_range")
  for (j in v) set(p, which(is.na(p[[j]])), j, 0)
  ok <- !is.na(p$REMPER) & p$REMPER > 0
  for (j in v[-1]) set(p, NULL, j, ifelse(ok, p[[j]]/p$REMPER, 0))
  # state and group totals: WY expansion rescaled to the remeasured subset of each stratum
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
v <- c("f1","loss","gain","net","loss_dev","loss_ag","loss_range")
s <- x[, c(list(n=.N, A=EXPNS[1]*ADJ_FACTOR_SUBP[1]*P2POINTCNT[1]),
           setNames(lapply(.SD, mean), paste0("m_",v)), setNames(lapply(.SD, var), paste0("v_",v))),
       by=.(region,state,STRATUM_CN), .SDcols=v]
# area-weighted by plots assigned in each stratum; stratified variance
s[, A := A]
est <- function(dt) rbindlist(lapply(v, function(j) {
  tot <- sum(dt$A*dt[[paste0("m_",j)]])
  vv <- sum(dt$A^2*ifelse(dt$n>1, dt[[paste0("v_",j)]], 0)/dt$n)
  data.table(var=j, thousand_ac=round(tot/1e3,1), se=round(sqrt(vv)/1e3,1)) }))
out <- rbind(s[, est(.SD), by=region], cbind(region="CONUS", est(s)))
info <- x[, .(states=uniqueN(state), plots_remeas=sum(!is.na(rem)), mean_remper=round(mean(rem,na.rm=TRUE),1), end_min=min(end), end_max=max(end)), region]
fwrite(out,"netchange_region.csv"); fwrite(info,"netchange_info.csv")
fwrite(x[, .(plots=sum(!is.na(rem)), end=max(end), forest_t1=sum(wt*ADJ_FACTOR_SUBP*f1), gain=sum(wt*ADJ_FACTOR_SUBP*gain), loss=sum(wt*ADJ_FACTOR_SUBP*loss), net=sum(wt*ADJ_FACTOR_SUBP*net)), state], "netchange_state.csv")
print(info); print(out, nrows=100)
