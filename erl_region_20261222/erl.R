# Forest loss by landscape forest cover, road distance and live carbon; North, South, West. Public FIA tables only.
suppressMessages(library(data.table)); setDTthreads(2)
src <- readLines("../netchange_sizes_20261221/dash_sizes.R")
d <- Sys.getenv("FIA_DIR"); stopifnot(nzchar(d))
eval(parse(text = src[grep("^sts <-", src):(grep("^reg <- list", src)-1)]))   # state list, reader
reg <- list(South=c("AL","AR","FL","GA","KY","LA","MS","NC","OK","SC","TN","TX","VA"), West=c("AZ","CA","CO","ID","MT","NV","NM","OR","UT","WA","WY"))
one2 <- function(s) {
  p <- one(s); if (is.null(p)) return(NULL)   # same evaluation, weights and plots as the dashboard
  p <- p[!is.na(rem), .(PLT_CN, state, wt = wt*ADJ_FACTOR_SUBP, rem, LAT, LON, ldev = loss_dev*rem, lag = loss_ag*rem, lall = loss*rem, end)]
  m <- rd(s,"SUBP_COND_CHNG_MTRX",c("PLT_CN","PREV_PLT_CN","SUBP","SUBPTYP","CONDID","PREVCOND","SUBPTYP_PROP_CHNG"))[SUBPTYP==1 & PLT_CN %chin% p$PLT_CN]
  co <- rd(s,"COND",c("PLT_CN","CONDID","COND_STATUS_CD"))
  m <- merge(m, co[,.(PLT_CN, CONDID, S2=COND_STATUS_CD)], by=c("PLT_CN","CONDID"))
  m <- merge(m, co[,.(PREV_PLT_CN=PLT_CN, PREVCOND=CONDID, S1=COND_STATUS_CD)], by=c("PREV_PLT_CN","PREVCOND"))
  f <- m[S2 %in% 1:4 & S1 %in% 1:4, .(f1 = sum(SUBPTYP_PROP_CHNG*(S1==1))/4, f2 = sum(SUBPTYP_PROP_CHNG*(S2==1))/4, prev = PREV_PLT_CN[1]), PLT_CN]
  p <- merge(p, f, by="PLT_CN", all.x=TRUE)
  pl <- rd(s,"PLOT",c("CN","RDDISTCD")); p[, rd1 := pl$RDDISTCD[match(prev, pl$CN)]]
  tr <- rd(s,"TREE",c("PLT_CN","STATUSCD","CARBON_AG","TPA_UNADJ"))[STATUSCD==1 & PLT_CN %chin% p[f1>0, prev]]
  cc <- tr[, .(c = sum(CARBON_AG*TPA_UNADJ, na.rm=TRUE)), PLT_CN]
  p[, carb := cc$c[match(prev, cc$PLT_CN)]]; p[is.na(carb) & f1>0, carb := 0]; p[, carb := carb/f1]
  p[]
}
x <- rbindlist(lapply(sts, one2))
x[, region := fifelse(state %in% reg$South, "South", fifelse(state %in% reg$West, "West", "North"))]
chk <- x[, .(dev = sum(wt*ldev/rem), ag = sum(wt*lag/rem)), region]; cat("CHECK annual loss acres\n"); print(chk)
# landscape forest percent: mean forest share of OTHER plots within 15 km (public, fuzzed coordinates)
r <- pi/180; x[, `:=`(X = 6371*LON*r*cos(38*r), Y = 6371*LAT*r)]
x[, Y := 6371*LAT*r]; x[, X := 6371*cos(LAT*r)*(LON+96)*r]
x[, fs := f1]; cat("plots without condition record", x[is.na(f1), .N], "of", nrow(x), "\n"); R <- 15; x[, `:=`(gx = floor(X/R), gy = floor(Y/R), id = .I)]
g <- x[!is.na(fs), .(id, gx, gy, X, Y, fs)]
nb <- rbindlist(lapply(-1:1, function(i) rbindlist(lapply(-1:1, function(j) {
  a <- x[, .(id, X, Y, gx = gx+i, gy = gy+j)]
  m <- merge(a, g[, .(gx, gy, id2 = id, X2 = X, Y2 = Y, fs2 = fs)], by = c("gx","gy"), allow.cartesian = TRUE)
  m[id != id2 & (X-X2)^2 + (Y-Y2)^2 <= R^2, .(s = sum(fs2), n = .N), id] }))))[, .(land = 100*sum(s)/sum(n), nn = sum(n)), id]
x <- merge(x, nb, by = "id", all.x = TRUE)
a <- x[f1 > 0 & !is.na(rem)]
a[, `Landscape forest` := cut(land, c(-1,33,66,101), c("Under a third","A third to two thirds","Over two thirds"))]
a[, `Distance to road` := cut(rd1, c(0,2,5,9), c("Within 300 feet","300 feet to half a mile","Over half a mile"))]
a[, `Carbon in live trees` := cut(carb, quantile(carb, c(0,1/3,2/3,1), na.rm=TRUE), c("Lowest third","Middle third","Highest third"), include.lowest=TRUE), region]
rate <- function(z) { num <- z$wt*z$y; den <- z$wt*z$f1*z$rem; R <- sum(num)/sum(den); n <- nrow(z)
  e <- num - R*den; se <- sqrt(n/(n-1)*sum((e-mean(e))^2))/sum(den); list(pct = 100*R, se = 100*se, plots = n) }
out <- rbindlist(lapply(c("Landscape forest","Distance to road","Carbon in live trees"), function(v) rbindlist(lapply(c("devag","all"), function(o) {
  a[, y := if (o=="devag") ldev+lag else lall]
  r <- a[!is.na(get(v)), rate(.SD), by = c("region", v), .SDcols = c("wt","y","f1","rem")]
  setnames(r, v, "class"); r[, `:=`(factor = v, outcome = o)] }))))
tot <- rbindlist(lapply(c("devag","all"), function(o){a[, y := if (o=="devag") ldev+lag else lall]; a[, rate(.SD), by=region, .SDcols=c("wt","y","f1","rem")][, outcome:=o]}))
setorder(out, outcome, factor, region, class); fwrite(out, "erl-by-region.csv"); fwrite(tot, "erl-region-totals.csv")
cat("forest plots", nrow(a), "missing landscape", a[is.na(land), .N], "missing road", a[is.na(rd1), .N], "\n"); print(a[, .(plots=.N, med_nb=median(nn, na.rm=TRUE), rem=median(rem)), region])
print(tot); print(out, nrows = 100)
cat("done\n")
