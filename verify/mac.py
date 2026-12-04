import os
import pandas as pd
D=os.environ['FIA_DIR']
ev=dict(pd.read_csv('evinfo.csv')[['state','evalid']].values)
for s in ['CA','OR','WA']:
    S={'PLT_CN':str,'PREV_PLT_CN':str,'STRATUM_CN':str,'CN':str}
    pa=pd.read_csv(f'{D}/{s}_POP_PLOT_STRATUM_ASSGN.csv',usecols=['PLT_CN','STRATUM_CN','EVALID'],dtype=S); pa=pa[pa.EVALID==ev[s]]
    st=pd.read_csv(f'{D}/{s}_POP_STRATUM.csv',usecols=['CN','EXPNS','ADJ_FACTOR_SUBP','ADJ_FACTOR_MACR'],dtype=S).rename(columns={'CN':'STRATUM_CN'})
    pl=pd.read_csv(f'{D}/{s}_PLOT.csv',usecols=['CN','REMPER'],dtype=S).rename(columns={'CN':'PLT_CN'})
    p=pa.merge(st,on='STRATUM_CN').merge(pl,on='PLT_CN'); p=p[p.REMPER>0]
    co=pd.read_csv(f'{D}/{s}_COND.csv',usecols=['PLT_CN','CONDID','COND_STATUS_CD','PROP_BASIS'],dtype=S,low_memory=False)
    m=pd.read_csv(f'{D}/{s}_SUBP_COND_CHNG_MTRX.csv',usecols=['PLT_CN','PREV_PLT_CN','SUBPTYP','CONDID','PREVCOND','SUBPTYP_PROP_CHNG'],dtype=S)
    m=m.merge(p,on='PLT_CN').merge(co,on=['PLT_CN','CONDID']).merge(co.rename(columns={'PLT_CN':'PREV_PLT_CN','CONDID':'PREVCOND','COND_STATUS_CD':'S1','PROP_BASIS':'PB1'}),on=['PREV_PLT_CN','PREVCOND'])
    m=m[((m.SUBPTYP==3)&(m.PROP_BASIS=='MACR'))|((m.SUBPTYP==1)&(m.PROP_BASIS=='SUBP'))]
    m=m[m.COND_STATUS_CD.between(1,4)&m.S1.between(1,4)]
    adj=m.ADJ_FACTOR_MACR.where(m.PROP_BASIS=='MACR',m.ADJ_FACTOR_SUBP)
    a=m.SUBPTYP_PROP_CHNG/4*adj*m.EXPNS/m.REMPER
    print(s,'gain',round(a[(m.S1!=1)&(m.COND_STATUS_CD==1)].sum(),1),'loss',round(a[(m.S1==1)&(m.COND_STATUS_CD!=1)].sum(),1))
