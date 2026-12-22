suppressMessages({library(data.table); library(ggplot2)})
z <- fread("hundred-acres.csv"); setnames(z, "squares", "n"); u <- c("Development","Farming","Rangeland","Water and other")
z[, use := factor(use,u)]; z[, region := factor(region, c("South","North","West"))]; setorder(z, region, use)
note <- "Authors' analysis of U.S. Forest Service FIA data, not yet peer reviewed."
w <- z[, .(use=rep(use,n)), region]; w[, i := seq_len(.N)-1L, region]; w[, `:=`(x=i%%10, y=i%/%10)]
lab <- z[, .(t=paste(sprintf("%s %d", use, n), collapse="\n")), region]
g <- ggplot(w, aes(x,y,fill=use)) + geom_tile(width=0.88, height=0.88) + facet_wrap(~region) + coord_equal(clip="off") +
  geom_text(data=lab, aes(x=4.5, y=-1.1, label=t), inherit.aes=FALSE, vjust=1, size=4.6, lineheight=1.15) +
  scale_fill_manual(values=c(Development="#B2182B", Farming="#E6A11F", Rangeland="#7A9A3A", `Water and other`="#3B82B8")) +
  scale_y_continuous(limits=c(-4.6,9.6)) + labs(title="Of every 100 acres of forest lost, where did they go?", caption=note) +
  theme_void(base_size=15) + theme(legend.position="top", legend.title=element_blank(), strip.text=element_text(face="bold", size=16),
  plot.background=element_rect(fill="white", colour=NA), plot.title=element_text(face="bold", margin=margin(b=16)), plot.title.position="plot", plot.caption=element_text(size=10, colour="grey35", hjust=0), plot.margin=margin(10,10,10,10))
ggsave("hundred-acres.png", g, width=10, height=6.8, dpi=300)
