import os
import pandas as pd, numpy as np
D=os.environ['FIA_DIR']
S={'PLT_CN':str}
co=pd.read_csv(D+'/TX_COND.csv',usecols=['PLT_CN','CONDID','COND_STATUS_CD','PRESNFCD','FORTYPCD','LAND_USE_SRS','LAND_COVER_CLASS_CD_RET'],dtype=S,low_memory=False)
mm=pd.read_csv(D+'/TX_SUBP_COND_CHNG_MTRX.csv',usecols=['PLT_CN','PREV_PLT_CN','SUBPTYP','CONDID','PREVCOND','SUBPTYP_PROP_CHNG'],dtype={'PLT_CN':str,'PREV_PLT_CN':str})
p=pd.read_pickle('plots_y.pkl'); p=p[(p.state=='TX')&p.ok][['PLT_CN','EXPNS','ADJ_FACTOR_SUBP','REMPER','Y1']]
mm=mm[mm.SUBPTYP==1].merge(p,on='PLT_CN').merge(co,on=['PLT_CN','CONDID'])
mm=mm.merge(co.rename(columns={'PLT_CN':'PREV_PLT_CN','CONDID':'PREVCOND','COND_STATUS_CD':'S1','PRESNFCD':'NF1','FORTYPCD':'FT1','LAND_USE_SRS':'LU1','LAND_COVER_CLASS_CD_RET':'LC1'}),on=['PREV_PLT_CN','PREVCOND'])
mm['kac']=mm.EXPNS*mm.ADJ_FACTOR_SUBP*mm.SUBPTYP_PROP_CHNG/4/mm.REMPER/1e3
G=mm[(mm.COND_STATUS_CD==1)&(mm.S1==2)].copy()
G['src']=np.select([G.NF1.between(10,19),G.NF1.between(20,29),G.NF1.between(30,39),G.NF1.notna()],['ag','range','dev','other'],'none')
G['wood']=np.select([G.FORTYPCD==973,G.FORTYPCD.isin([184,185,182]),G.FORTYPCD.between(971,976),G.FORTYPCD==999],['mesquite','juniper','oth woodland','nonstocked'],'timber type')
t=G.groupby(['src','wood']).kac.sum().unstack().fillna(0); print(t.round(1)); print((t.div(t.sum(1),axis=0)).round(2))
print('LAND_USE_SRS at T1 by src'); print(G.assign(LU=G.LU1.fillna(-1)).groupby(['LU','src']).kac.sum().unstack().round(1).to_string())
print('LandCover T1'); print(G.assign(LC=G.LC1.fillna(-1)).groupby(['LC','src']).kac.sum().unstack().round(1).to_string())
L=mm[(mm.S1==1)&(mm.COND_STATUS_CD==2)&mm.PRESNFCD.between(20,29)]
L2=L.assign(w=np.select([L.FT1==973,L.FT1.isin([182,184,185]),L.FT1.between(971,976),L.FT1==999],['mesquite','juniper','oth woodland','nonstocked'],'timber type'))
print('forest->range by prior type',L2.groupby('w').kac.sum().round(1).to_dict(), L2.kac.sum())
