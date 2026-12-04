# Texas forest <-> rangeland shift: diagnostics from public US Forest Service FIA tables (no coordinates)
suppressMessages(library(data.table))
d <- Sys.getenv("FIA_DIR", "fia")
rd <- function(t, cols) fread(file.path(d, paste0("TX_", t, ".csv")), select = cols,
  colClasses = list(character = intersect(cols, c("CN","PLT_CN","PREV_PLT_CN","STRATUM_CN"))))
pa <- rd("POP_PLOT_STRATUM_ASSGN", c("PLT_CN","STRATUM_CN","EVALID"))[EVALID == 482303]
p <- merge(pa, rd("POP_STRATUM", c("CN","EXPNS","ADJ_FACTOR_SUBP")), by.x="STRATUM_CN", by.y="CN")
pl <- rd("PLOT", c("CN","REMPER","MEASYEAR","MANUAL","UNITCD","PREV_PLT_CN"))
p <- merge(p, pl, by.x="PLT_CN", by.y="CN")
p <- merge(p, pl[, .(PREV_PLT_CN=CN, Y1=MEASYEAR, MAN1=MANUAL)], by="PREV_PLT_CN")[REMPER > 0]
p[, w := EXPNS*ADJ_FACTOR_SUBP]
m <- rd("SUBP_COND_CHNG_MTRX", c("PLT_CN","PREV_PLT_CN","SUBPTYP","CONDID","PREVCOND","SUBPTYP_PROP_CHNG"))[SUBPTYP==1, !"PREV_PLT_CN"]
co <- rd("COND", c("PLT_CN","CONDID","COND_STATUS_CD","PRESNFCD","FORTYPCD","ALSTKCD","BALIVE","LIVE_CANOPY_CVR_PCT","DSTRBCD1","TRTCD1"))
m <- merge(m, p[, .(PLT_CN, PREV_PLT_CN, w, REMPER, Y1, Y2=MEASYEAR, MAN1, MAN2=MANUAL, UNITCD)], by="PLT_CN")
m <- merge(m, co[, .(PLT_CN, CONDID, S2=COND_STATUS_CD, NF2=PRESNFCD)], by=c("PLT_CN","CONDID"))
setnames(co, c("PLT_CN","CONDID"), c("PREV_PLT_CN","PREVCOND"))
m <- merge(m, co[, .(PREV_PLT_CN, PREVCOND, S1=COND_STATUS_CD, NF1=PRESNFCD, FT1=FORTYPCD, STK1=ALSTKCD, BA1=BALIVE, CC1=LIVE_CANOPY_CVR_PCT)], by=c("PREV_PLT_CN","PREVCOND"))
m <- m[S1 %in% 1:4 & S2 %in% 1:4]
m[, a := w*SUBPTYP_PROP_CHNG/4]            # acres
m[, ay := a/REMPER/1000]                  # thousand acres per year
m[, kind := fcase(S1==1 & S2==2 & NF2 %in% 20:29, "forest_to_range", S1==2 & S2==1 & NF1 %in% 20:29, "range_to_forest",
  S1==2 & S2==1 & is.na(NF1), "nocode_to_forest", S1==1 & S2==1, "stayed_forest", default="other")]
cat("\n== thousand acres per year ==\n"); print(m[, .(kac=round(sum(ay))), kind])
m[, region := ifelse(UNITCD %in% 1:2, "East (units 1-2)", "Central and West")]
m[, woodland := FT1 %in% c(180:189, 920:979)]
cat("\n== by region ==\n"); print(dcast(m[kind!="other", .(kac=round(sum(ay))), .(region,kind)], region~kind, value.var="kac"))
# rate = annual area moving out of forest as percent of prior forest area
rate <- function(by) m[S1==1, .(prior_forest_Mac=round(sum(a)/1e6,1), pct_to_range_yr=round(100*sum(a[kind=="forest_to_range"]/REMPER[kind=="forest_to_range"])/sum(a),2), nplot=uniqueN(PLT_CN)), by][order(get(by[1]))]
cat("\n== forest to range rate by region ==\n"); print(rate("region"))
cat("\n== by year of FIRST visit ==\n"); print(rate(c("Y1","region")), nrows=60)
cat("\n== by field manual at first visit ==\n"); print(rate(c("MAN1","region")))
cat("\n== prior forest type group (woodland codes) ==\n"); print(rate("woodland"))
cat("\n== prior stocking class (5 = non-stocked) ==\n"); print(rate("STK1"))
cat("\n== prior attributes, area weighted ==\n")
print(m[kind %in% c("forest_to_range","stayed_forest"), .(BA1=round(weighted.mean(BA1,a,na.rm=TRUE),1), pct_BA_lt10=round(100*sum(a[!is.na(BA1)&BA1<10])/sum(a[!is.na(BA1)])), CC1=round(weighted.mean(CC1,a,na.rm=TRUE),1), CC_recorded=round(100*mean(!is.na(CC1)))), kind])
cat("\n== reverse flow: years of first visit ==\n"); print(m[kind %in% c("forest_to_range","range_to_forest","nocode_to_forest"), .(kac=round(sum(ay))), .(kind, early=Y1<2008)][order(kind,early)])
cat("\n== prior forest type of the area that moved to rangeland ==\n")
ft <- fread(text="code,name\n971,deciduous oak woodland\n972,evergreen oak woodland\n973,mesquite woodland\n974,cercocarpus woodland\n975,intermountain maple woodland\n976,misc woodland hardwoods\n182,Rocky Mountain juniper\n184,juniper woodland\n185,pinyon juniper woodland\n999,nonstocked")
z <- m[kind=="forest_to_range", .(a=sum(ay)), FT1][, pct := round(100*a/sum(a))][order(-a)]
print(merge(z, ft, by.x="FT1", by.y="code", all.x=TRUE)[order(-a)][1:8])
cat("\nshare with prior canopy cover <= 20% (where recorded):", m[kind=="forest_to_range" & !is.na(CC1), round(100*sum(a[CC1<=20])/sum(a))], "\n")
