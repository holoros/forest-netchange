suppressMessages(library(ggplot2))
o <- read.csv("erl-by-region.csv"); t0 <- read.csv("erl-region-totals.csv")
o <- o[o$outcome=="devag",]; t0 <- t0[t0$outcome=="devag",]
P <- c("All forest","(a) Forest share of the surrounding area","(b) Distance to the nearest improved road","(c) Carbon in live trees, within each region")
P <- c("(a) All forest","(b) Forest share within 9 miles","(c) Distance to an improved road","(d) Carbon in live trees")
a <- data.frame(region=t0$region, class=t0$region, pct=t0$pct, se=t0$se, panel=P[1])
m <- c("Landscape forest"=P[2], "Distance to road"=P[3], "Carbon in live trees"=P[4])
b <- data.frame(region=o$region, class=o$class, pct=o$pct, se=o$se, panel=m[o$factor])
d <- rbind(a,b); d$panel <- factor(d$panel, P); d$region <- factor(d$region, c("South","North","West"))
d$class <- factor(d$class, c("South","North","West","Under a third","A third to two thirds","Over two thirds",
  "Within 300 feet","300 feet to half a mile","Over half a mile","Lowest third","Middle third","Highest third"))
pd <- position_dodge(width=0.75)
g <- ggplot(d, aes(class, pct, fill=region)) + geom_col(position=pd, width=0.72) +
  geom_errorbar(aes(ymin=pmax(pct-1.96*se,0), ymax=pct+1.96*se), position=pd, width=0.2, linewidth=0.45) +
  facet_wrap(~panel, ncol=2, scales="free_x") +
  scale_x_discrete(labels=function(x) gsub("A third to two thirds","One to two\nthirds", gsub("300 feet to half a mile","300 ft to\nhalf mile", gsub("^(Under a|Over two|Within|Over half a) ","\\1\n", x)))) +
  scale_fill_manual(values=c(South="#8C510A", North="#01665E", West="#D8A33A")) +
  labs(x=NULL, y="Percent of forest lost each year to\ndevelopment and farming", caption="Lines show approximate 95% intervals. Authors' analysis of U.S. Forest Service FIA data, not yet peer reviewed.") +
  theme_minimal(base_size=14) + theme(panel.grid.major.x=element_blank(), panel.grid.minor=element_blank(), legend.position="top", legend.title=element_blank(),
    strip.text=element_text(face="bold", hjust=0), plot.background=element_rect(fill="white", colour=NA), plot.caption=element_text(size=10, colour="grey35", hjust=0))
ggsave("where-forest-is-lost.png", g, width=10, height=7.2, dpi=300)
d$lo95 <- pmax(d$pct-1.96*d$se,0); d$hi95 <- d$pct+1.96*d$se
write.csv(d[,c("panel","region","class","pct","se","lo95","hi95")], "where-forest-is-lost.csv", row.names=FALSE)
cat("done\n")
