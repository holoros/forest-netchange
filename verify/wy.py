import os
import pandas as pd, numpy as np
D=os.environ['FIA_DIR']+'/WY_'
ev=pd.read_csv(D+'POP_EVAL.csv',dtype={'CN':str},low_memory=False); ty=pd.read_csv(D+'POP_EVAL_TYP.csv',dtype=str)
ev=ev.merge(ty[['EVAL_CN','EVAL_TYP']],left_on='CN',right_on='EVAL_CN',how='left')
print(ev[['EVALID','EVAL_TYP','START_INVYR','END_INVYR','LOCATION_NM']].sort_values('EVALID').tail(15).to_string(index=False))
pa=pd.read_csv(D+'POP_PLOT_STRATUM_ASSGN.csv',usecols=['PLT_CN','STRATUM_CN','EVALID'],dtype={'PLT_CN':str,'STRATUM_CN':str})
pa=pa[pa.EVALID==562301]
pl=pd.read_csv(D+'PLOT.csv',usecols=['CN','PREV_PLT_CN','INVYR','MEASYEAR','REMPER','DESIGNCD','MANUAL','KINDCD','PLOT_STATUS_CD','P2PANEL','CYCLE'],dtype={'CN':str,'PREV_PLT_CN':str},low_memory=False)
p=pa.merge(pl,left_on='PLT_CN',right_on='CN')
p=p.merge(pl[['CN','MEASYEAR','INVYR','DESIGNCD','KINDCD']].rename(columns={'CN':'PREV_PLT_CN','MEASYEAR':'Y1','INVYR':'INV1','DESIGNCD':'D1','KINDCD':'K1'}),on='PREV_PLT_CN',how='left')
r=p[p.REMPER>0]
print('all EXPCURR plots',len(p),'by INVYR',p.INVYR.value_counts().sort_index().to_dict())
print('remeasured',len(r),'by INVYR',r.INVYR.value_counts().sort_index().to_dict(),'KINDCD',r.KINDCD.value_counts().to_dict())
print('T1 INVYR',r.INV1.value_counts().sort_index().to_dict(),'T1 design',r.D1.value_counts().to_dict(),'design',r.DESIGNCD.value_counts().to_dict())
print('REMPER q',r.REMPER.quantile([0,.05,.5,.95,1]).to_dict())
st=pd.read_csv(D+'POP_STRATUM.csv',usecols=['CN','EXPNS','ADJ_FACTOR_SUBP','P2POINTCNT'],dtype={'CN':str})
co=pd.read_csv(D+'COND.csv',usecols=['PLT_CN','CONDID','COND_STATUS_CD','CONDPROP_UNADJ'],dtype={'PLT_CN':str},low_memory=False)
f=co[co.COND_STATUS_CD==1].groupby('PLT_CN').CONDPROP_UNADJ.sum()
p['f']=p.PLT_CN.map(f).fillna(0)
p=p.merge(st,left_on='STRATUM_CN',right_on='CN',suffixes=('','_s'))
def area(d,sub):
    n=d.groupby('STRATUM_CN').size(); A=d.groupby('STRATUM_CN').apply(lambda g:(g.EXPNS*g.ADJ_FACTOR_SUBP*g.f).sum()*(g.P2POINTCNT.iloc[0]/len(g) if sub else 1),include_groups=False) if False else None
    s=0
    for k,g in d.groupby('STRATUM_CN'): s+=(g.EXPNS*g.ADJ_FACTOR_SUBP*g.f).sum()*(g.P2POINTCNT.iloc[0]/len(g) if sub else 1)
    return s/1e6
print('forest area Mac: full EXPCURR',round(area(p,False),3),' remeasured subset rescaled',round(area(p[p.REMPER>0],True),3),' not-remeasured subset rescaled',round(area(p[~(p.REMPER>0)],True),3))
print('forest proportion plot mean remeas vs not',p[p.REMPER>0].f.mean().round(4),p[~(p.REMPER>0)].f.mean().round(4))
x=pd.read_pickle('plots_y.pkl'); w=x[x.state=='WY']
w=w.assign(k=w.EXPNS*w.ADJ_FACTOR_SUBP)
print('plots with change matrix used',len(w),'gain plots',int((w.gain>0).sum()),'loss plots',int((w.loss>0).sum()))
print('by T2 year net kac/yr (weights unscaled share):',{int(y):(len(g),round(100*(g.gain.mean()-g.loss.mean()),4)) for y,g in w.groupby('INVYR')},'(plot mean pct of plot per yr)')
