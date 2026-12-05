import pandas as pd, numpy as np
F='/home/aaron/jobs/rd_subplot_20261101/fia'
e=pd.read_csv(F+'/TX_POP_EVAL.csv',dtype={'CN':str}); t=pd.read_csv(F+'/TX_POP_EVAL_TYP.csv',dtype={'EVAL_CN':str})
print(e[e.CN.isin(t[t.EVAL_TYP=='EXPCHNG'].EVAL_CN)][['EVALID','LOCATION_NM','START_INVYR','END_INVYR']].sort_values('END_INVYR').tail(10).to_string())
x=pd.read_pickle('plots.pkl'); x=x[x.state=='TX']
m=pd.read_csv(F+'/TX_SUBP_COND_CHNG_MTRX.csv',usecols=['PLT_CN','PREV_PLT_CN','SUBPTYP','CONDID','PREVCOND','SUBPTYP_PROP_CHNG'],dtype={'PLT_CN':str,'PREV_PLT_CN':str})
c=pd.read_csv(F+'/TX_COND.csv',usecols=['PLT_CN','CONDID','COND_STATUS_CD','PRESNFCD','FORTYPCD','UNITCD'] if False else ['PLT_CN','CONDID','COND_STATUS_CD','PRESNFCD','FORTYPCD','DSTRBCD1','TRTCD1','LIVE_CANOPY_CVR_PCT'],dtype={'PLT_CN':str},low_memory=False)
m=m[(m.SUBPTYP==1)&m.PLT_CN.isin(x.PLT_CN)].merge(c[['PLT_CN','CONDID','COND_STATUS_CD','PRESNFCD','DSTRBCD1','TRTCD1']],on=['PLT_CN','CONDID'])
m=m.merge(c.rename(columns={'PLT_CN':'PREV_PLT_CN','CONDID':'PREVCOND','COND_STATUS_CD':'S1','PRESNFCD':'P1','FORTYPCD':'FT'})[['PREV_PLT_CN','PREVCOND','S1','P1','FT']],on=['PREV_PLT_CN','PREVCOND'])
i=x.set_index('PLT_CN'); w=m.SUBPTYP_PROP_CHNG/4*m.PLT_CN.map(i.EXPNS)*m.PLT_CN.map(i.ADJ_FACTOR_SUBP)/m.PLT_CN.map(i.REMPER)/1000
L=(m.S1==1)&(m.COND_STATUS_CD==2)&m.PRESNFCD.between(20,29); G=(m.S1==2)&m.P1.between(20,29)&(m.COND_STATUS_CD==1)
print('loss range by prior FORTYPCD',w[L].groupby(m.FT[L]).sum().sort_values(ascending=False).head(10).round(1).to_dict(), w[L].sum())
G2=(m.S1==2)&(m.COND_STATUS_CD==1)
u=x.copy()
