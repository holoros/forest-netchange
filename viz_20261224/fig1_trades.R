# Figure 1: forest changed to each use and each use changed to forest, by region and for the lower 48 states.
# Input: dash_region.csv (holoros/forest-change-dashboard; acres a year and standard errors).
# Usage: Rscript viz_20261224/fig1_trades.R <dash_region.csv> <out.png>
suppressMessages({library(data.table); library(ggplot2)})
ag <- commandArgs(TRUE); r <- fread(ag[1])
k <- CJ(region=c("South","North","West","CONUS"), use=c("dev","ag","range"), dir=c("loss","gain"))
k[, var := paste(dir, use, sep="_")]
d <- merge(k, r, by=c("region","var")); stopifnot(nrow(d) == 24)
d[, region := factor(region, c("South","North","West","CONUS"), c("South","North","West","Lower 48 states"))]
d[, use := factor(use, c("range","ag","dev"), c("Rangeland","Farming","Development"))]
d[, dir := factor(dir, c("gain","loss"), c("This use changed to forest","Forest changed to this use"))]
pd <- position_dodge(0.8)
g <- ggplot(d, aes(ac/1000, use, fill=dir)) + geom_col(position=pd, width=0.74, orientation="y") +
  geom_errorbar(aes(xmin=(ac-1.96*se)/1000, xmax=(ac+1.96*se)/1000), position=pd, width=0.3, linewidth=0.5, orientation="y") +
  facet_wrap(~region, ncol=2) + scale_fill_manual(values=c("Forest changed to this use"="#8C510A", "This use changed to forest"="#01665E"), breaks=c("Forest changed to this use","This use changed to forest")) +
  scale_x_continuous(labels=function(x) format(x, big.mark=",", trim=TRUE)) +
  labs(x="Thousand acres a year", y=NULL, caption="Lines show approximate 95% intervals. Authors' analysis of U.S. Forest Service FIA data, not yet peer reviewed.") +
  theme_minimal(base_size=16) + theme(panel.grid.minor=element_blank(), panel.grid.major.y=element_blank(), legend.position="top", legend.title=element_blank(),
    strip.text=element_text(face="bold", hjust=0, size=16), axis.text=element_text(colour="black"), panel.spacing.x=unit(1.6,"lines"), panel.spacing.y=unit(1.1,"lines"),
    plot.background=element_rect(fill="white", colour=NA), plot.caption=element_text(size=11, colour="grey35", hjust=0), plot.caption.position="plot", plot.margin=margin(10,16,10,10))
ggsave(ag[2], g, width=10, height=6.9, dpi=300); print(d[order(region,use,dir), .(region,use,dir,ac,se)])
