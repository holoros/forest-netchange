suppressMessages(library(data.table)); d<-Sys.getenv("FIA_DIR"); stopifnot(nzchar(d))
src<-readLines("stats6.R"); a<-grep("^x <- rbindlist",src); eval(parse(text=src[1:a]))
reg<-list(South=c("AL","AR","FL","GA","KY","LA","MS","NC","OK","SC","TN","TX","VA"),West=c("AZ","CA","CO","ID","MT","NV","NM","OR","UT","WA","WY"))
x[,region:=fifelse(state%in%reg$South,"South",fifelse(state%in%reg$West,"West","North"))]
y<-rbindlist(lapply(unique(x$state),function(s) rd(s,"PLOT",c("CN","MEASYEAR"))))
x<-merge(x,y,by.x="PLT_CN",by.y="CN")
x[, MEASYEAR:=as.numeric(MEASYEAR)]; x[, rem:=as.numeric(rem)]; print(x[!is.na(rem), .(t2lo=quantile(MEASYEAR,.025),t2med=median(MEASYEAR),t2hi=quantile(MEASYEAR,.975),t1med=median(MEASYEAR-rem),t1lo=quantile(MEASYEAR-rem,.025),remlo=quantile(rem,.05),remmed=median(rem),remhi=quantile(rem,.95)),region])
h <- hexbin2 <- NULL
alb <- NULL; s2<-readLines("hexmap.R"); i<-grep("^alb <- function",s2); j<-grep("^grid <- function",s2); eval(parse(text=s2[i:(j-1)]))
xy<-alb(x$LON,x$LAT); hb<-hexbin(xy$X,xy$Y,1e5); x[,`:=`(q=hb$q,r=hb$r)]
rg<-x[,.N,.(q,r,region)][order(-N)][,.SD[1],.(q,r)]
g<-merge(fread("wstat100.csv"),rg,by=c("q","r"))
g<-g[n>=30 & forest>=5 & se>0 & abs(net)>1.96*se]; print(table(g$region, ifelse(g$net<0,"loss","gain")))
