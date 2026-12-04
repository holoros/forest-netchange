import os
import pandas as pd, numpy as np, glob
D=os.environ['FIA_DIR']
x=pd.read_pickle('plots_y.pkl')
x['k']=x.EXPNS*x.ADJ_FACTOR_SUBP/1e3
# their simplified SE vs full (state level)
def simp(g,v):
    var=0
    for h,s in g.groupby('STRATUM_CN'):
        n=len(s); A=s.EXPNS.iloc[0]*s.ADJ_FACTOR_SUBP.iloc[0]*s.P2POINTCNT.iloc[0]
        # y already contains ADJ, remove it to mirror their formula
        y=s[v]/s.ADJ_FACTOR_SUBP.iloc[0]
        if n>1: var+=A**2*y.var()/n
    return np.sqrt(var)/1e3
V=pd.read_csv('state_se.csv',index_col=0)
for st in ['TX','GA','ME','MN','CO','OR','ID','WY','RI','DE']:
    g=x[x.state==st]; print('SE',st,{v:(round(simp(g,v),2),round(float(V.loc[st,v]),2)) for v in ['loss','gain','net']})
# temporal split: earlier vs later panel years inside each state (weights rescaled within stratum)
def tot(d,keep):
    out={v:0.0 for v in ['loss','gain','net','net_use','net_dev','net_ag']}; miss=0
    for h,s in d.groupby('STRATUM_CN'):
        m=s[keep.loc[s.index]]
        A=s.EXPNS.iloc[0]*s.P2POINTCNT.iloc[0]
        if len(m)==0: miss+=A; m=s
        for v in out: out[v]+=A*m[v].mean()/1e3
    return {k:round(v,1) for k,v in out.items()}, round(miss/1e6,1)
med=x.groupby('state').INVYR.transform('median')
print('earlier remeasurement years',tot(x,x.INVYR<=med)); print('later remeasurement years',tot(x,x.INVYR>med))
for lab,k in (('remper<=7.5',x.REMPER<=7.5),('remper>7.5',x.REMPER>7.5)):
    m=x[k&x.ok]; print(lab,'plots',len(m),'states',m.state.nunique())
print('mean REMPER by state, sorted',x[x.ok].groupby('state').REMPER.mean().round(1).sort_values().to_dict())
# long-remeasure vs short within South/North states having both is confounded; report pct of land per year
print('T1 year range',x.Y1.min(),x.Y1.max(),'T2 range',x.MEASYEAR.min(),x.MEASYEAR.max())
print('end year range',x.end.min(),x.end.max())
