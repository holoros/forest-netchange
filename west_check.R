# Western forest <-> rangeland churn and fire share (public FIA tables)
suppressMessages(library(data.table))
src <- readLines("netchange.R"); d <- Sys.getenv("FIA_DIR", "fia")
one <- function(s){
  rd <- function(t, cols) fread(file.path(d,paste0(s,"_",t,".csv")), select=cols, colClasses=list(character=intersect(cols,c("CN","PLT_CN","PREV_PLT_CN","EVAL_CN","STRATUM_CN"))))
  end <- fread("netchange_state.csv")[state==s,end]
  ev <- rd("POP_EVAL",c("CN","EVALID","END_INVYR")); ty <- rd("POP_EVAL_TYP",c("EVAL_CN","EVAL_TYP"))
  ev <- ev[CN %chin% ty[EVAL_TYP=="EXPCHNG",EVAL_CN] & END_INVYR==end]
  pa <- rd("POP_PLOT_STRATUM_ASSGN",c("PLT_CN","STRATUM_CN","EVALID"))[EVALID %in% ev$EVALID]
  pa <- pa[EVALID==pa[,.N,EVALID][order(-N)]$EVALID[1]]
  p <- merge(pa, rd("POP_STRATUM",c("CN","EXPNS","ADJ_FACTOR_SUBP")), by.x="STRATUM_CN",by.y="CN")
  p <- merge(p, rd("PLOT",c("CN","REMPER")), by.x="PLT_CN",by.y="CN")[REMPER>0]
  m <- rd("SUBP_COND_CHNG_MTRX",c("PLT_CN","PREV_PLT_CN","SUBPTYP","CONDID","PREVCOND","SUBPTYP_PROP_CHNG"))[SUBPTYP==1 & PLT_CN %chin% p$PLT_CN]
  co <- rd("COND",c("PLT_CN","CONDID","COND_STATUS_CD","PRESNFCD","DSTRBCD1","DSTRBCD2","DSTRBCD3"))
  m <- merge(m, co, by=c("PLT_CN","CONDID"))
  m <- merge(m, co[,.(PREV_PLT_CN=PLT_CN,PREVCOND=CONDID,S1=COND_STATUS_CD,P1=PRESNFCD)], by=c("PREV_PLT_CN","PREVCOND"))
  m <- merge(m, p[,.(PLT_CN,w=EXPNS*ADJ_FACTOR_SUBP/4/REMPER)], by="PLT_CN")
  m[, a := SUBPTYP_PROP_CHNG*w]
  fire <- m$DSTRBCD1 %in% 30:32 | m$DSTRBCD2 %in% 30:32 | m$DSTRBCD3 %in% 30:32
  data.table(state=s,
    loss=m[,sum(a[S1==1 & COND_STATUS_CD %in% 2:4])],
    loss_to_range=m[,sum(a[S1==1 & COND_STATUS_CD==2 & PRESNFCD %in% 20:29],na.rm=TRUE)],
    loss_fire=sum(m$a[m$S1==1 & m$COND_STATUS_CD %in% 2:4 & fire]),
    gain=m[,sum(a[S1 %in% 2:4 & COND_STATUS_CD==1])],
    gain_from_range=m[,sum(a[S1==2 & COND_STATUS_CD==1 & P1 %in% 20:29],na.rm=TRUE)],
    gain_prev_nfcode_missing=m[,sum(a[S1==2 & COND_STATUS_CD==1 & is.na(P1)])])
}
x <- rbindlist(lapply(c("AZ","CA","CO","ID","MT","NV","NM","OR","UT","WA"),one))
t <- x[, lapply(.SD,function(v) round(sum(v)/1e3,1)), .SDcols=-1]; print(t); fwrite(x,"west_check.csv")
