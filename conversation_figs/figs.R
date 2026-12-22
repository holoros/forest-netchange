source("../erl_region_20261222/erl.R")   # rebuilds plot table `a` and region tables, public FIA only
suppressMessages(library(ggplot2)); library(grid)
a[, ya := ldev+lag]; a[, y := ya]
a[, land5 := cut(land, c(-1,20,40,60,80,101), c("0-20","20-40","40-60","60-80","80-100"))]
a[, road7 := cut(rd1, c(0,1,2,3,4,5,6,9), c("<100 ft","100-300 ft","300-500 ft","500-1,000 ft","1,000 ft-0.5 mi","0.5-1 mi",">1 mi"))]
a[, carb5 := cut(carb, unique(quantile(carb, 0:5/5, na.rm=TRUE)), c("Lowest","Low","Middle","High","Highest"), include.lowest=TRUE), region]
P <- c(land5="(b) Forest share within 9 miles (%)", road7="(c) Distance to an improved road", carb5="(d) Carbon in live trees (fifths)")
cur <- rbindlist(lapply(names(P), function(v) { r <- a[!is.na(get(v)), rate(.SD), by=c("region",v), .SDcols=c("wt","y","f1","rem")]; setnames(r, v, "class"); r[, panel := P[[v]]] }))
t0 <- tot[outcome=="devag", .(region, pct, se, plots, class=region, panel="(a) All forest")]
d <- rbind(t0, cur, fill=TRUE); d[, `:=`(lo95=pmax(pct-1.96*se,0), hi95=pct+1.96*se)]
lv <- c("South","North","West", levels(a$land5), levels(a$road7), levels(a$carb5))
d[, class := factor(class, lv)]; d[, region := factor(region, c("South","North","West"))]; d[, panel := factor(panel, c("(a) All forest", P))]
col <- c(South="#8C510A", North="#01665E", West="#D8A33A")
th <- theme_minimal(base_size=14) + theme(panel.grid.minor=element_blank(), panel.grid.major.x=element_blank(), legend.position="top", legend.title=element_blank(),
  strip.text=element_text(face="bold", hjust=0), plot.background=element_rect(fill="white", colour=NA), plot.caption=element_text(size=10, colour="grey35", hjust=0))
note <- "Authors' analysis of U.S. Forest Service FIA data, not yet peer reviewed."
g <- ggplot(d, aes(class, pct, colour=region, group=region)) +
  geom_line(data=d[panel!="(a) All forest"], linewidth=1) + geom_errorbar(aes(ymin=lo95, ymax=hi95), width=0.15) + geom_point(size=2.6) +
  facet_wrap(~panel, ncol=2, scales="free_x") + scale_colour_manual(values=col) + expand_limits(y=0) +
  labs(x=NULL, y="Percent of forest lost each year to\ndevelopment and farming", caption=paste("Lines at each point show approximate 95% intervals.", note)) +
  th + theme(axis.text.x=element_text(angle=35, hjust=1))
ggsave("loss-relationships.png", g, width=10, height=8, dpi=300)
write.csv(d[,.(panel,region,class,pct,se,lo95,hi95,plots)], "loss-relationships.csv", row.names=FALSE)
# regional gain, loss, net
r <- fread("dash_region.csv")[region %in% c("South","North","West")]
b <- r[var %in% c("gain","loss","net_all")]; b[, v := ac/1000]; b[var=="loss", v := -v]; b[, `:=`(lo=v-1.96*se/1000, hi=v+1.96*se/1000)]
b[, what := factor(var, c("gain","loss","net_all"), c("Gained","Lost","Net change"))]; b[, region := factor(region, c("South","North","West"))]
pd <- position_dodge(0.8)
g <- ggplot(b, aes(region, v, fill=what)) + geom_hline(yintercept=0) + geom_col(position=pd, width=0.75) +
  geom_errorbar(aes(ymin=lo, ymax=hi), position=pd, width=0.2) +
  scale_fill_manual(values=c(Gained="#2C7FB8", Lost="#D95F0E", `Net change`="#4D2C7A")) +
  scale_y_continuous(labels=function(x) format(x, big.mark=",")) +
  labs(x=NULL, y="Thousand acres a year", caption=paste("Lines show approximate 95% intervals.", note)) + th
ggsave("region-gain-loss.png", g, width=10, height=6, dpi=300)
write.csv(b[,.(region,what,thousand_ac=v,lo95=lo,hi95=hi)], "region-gain-loss.csv", row.names=FALSE)
# of every 100 acres lost
z <- r[grepl("^loss_", var)]; z[, use := fcase(var=="loss_dev","Development", var=="loss_ag","Farming", var=="loss_range","Rangeland", default="Water and other")]
z <- z[, .(ac=sum(ac)), .(region,use)]; z[, p := 100*ac/sum(ac), region]
z[, n := { f <- floor(p); k <- as.integer(round(100-sum(f))); if (k>0) { i <- order(p-f, decreasing=TRUE)[seq_len(k)]; f[i] <- f[i]+1 }; as.integer(f) }, region]
u <- c("Development","Farming","Rangeland","Water and other"); z[, use := factor(use,u)]; z[, region := factor(region, c("South","North","West"))]; setorder(z, region, use)
w <- z[, .(use=rep(use,n)), region]; w[, i := seq_len(.N)-1L, region]; w[, `:=`(x=i%%10, y=i%/%10)]
lab <- z[, .(t=paste(sprintf("%s %d", use, n), collapse="\n")), region]
g <- ggplot(w, aes(x,y,fill=use)) + geom_tile(width=0.88, height=0.88) + facet_wrap(~region) + coord_equal(clip="off") +
  geom_text(data=lab, aes(x=4.5, y=-1.1, label=t), inherit.aes=FALSE, vjust=1, size=4.6, lineheight=1.15) +
  scale_fill_manual(values=c(Development="#B2182B", Farming="#E6A11F", Rangeland="#7A9A3A", `Water and other`="#3B82B8")) +
  scale_y_continuous(limits=c(-5.6,9.6)) + labs(title="Of every 100 acres of forest lost, where did they go?", caption=note) +
  theme_void(base_size=15) + theme(legend.position="top", legend.title=element_blank(), strip.text=element_text(face="bold", size=16),
  plot.background=element_rect(fill="white", colour=NA), plot.title=element_text(face="bold"), plot.caption=element_text(size=10, colour="grey35", hjust=0), plot.margin=margin(10,10,10,10))
ggsave("hundred-acres.png", g, width=10, height=6.8, dpi=300)
write.csv(z[,.(region,use,acres_per_year=ac,percent=p,squares=n)], "hundred-acres.csv", row.names=FALSE)
print(z); print(d[,.(panel,region,class,round(pct,3),plots)], nrows=80); cat("FIGS done\n")
