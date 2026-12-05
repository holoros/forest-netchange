import os
import pandas as pd, numpy as np, glob, os
D=os.environ['FIA_DIR']
def rd(s,t,cols):
    return pd.read_csv(f'{D}/{s}_{t}.csv',usecols=cols,dtype={c:str for c in cols if c.endswith('CN')},low_memory=False)
states=sorted(os.path.basename(f)[:2] for f in glob.glob(D+'/*_PLOT.csv'))
P=[];info=[];M=[]
for s in states:
    ev=rd(s,'POP_EVAL',['CN','EVALID','START_INVYR','END_INVYR','LOCATION_NM'])
    ty=rd(s,'POP_EVAL_TYP',['EVAL_CN','EVAL_TYP'])
    typ='EXPCURR' if s=='WY' else 'EXPCHNG'
    chg=ev[ev.CN.isin(ty[ty.EVAL_TYP=='EXPCHNG'].EVAL_CN)]
    e=ev[ev.CN.isin(ty[ty.EVAL_TYP==typ].EVAL_CN)]
    full=e[~e.LOCATION_NM.str.contains('(',regex=False)]
    if len(full): e=full
    e=e[e.END_INVYR==e.END_INVYR.max()]
    pa=rd(s,'POP_PLOT_STRATUM_ASSGN',['PLT_CN','STRATUM_CN','EVALID'])
    c=pa[pa.EVALID.isin(e.EVALID)].EVALID.value_counts(); eid=c.index[0]; pa=pa[pa.EVALID==eid]
    row=e[e.EVALID==eid].iloc[0]
    info.append(dict(state=s,evalid=eid,start=row.START_INVYR,end=row.END_INVYR,loc=row.LOCATION_NM,n_chng_evals=len(chg),n_cand=len(c)))
    st=rd(s,'POP_STRATUM',['CN','ESTN_UNIT_CN','EXPNS','ADJ_FACTOR_SUBP','P1POINTCNT','P2POINTCNT']).rename(columns={'CN':'STRATUM_CN'})
    p=pa.merge(st,on='STRATUM_CN')
    pl=rd(s,'PLOT',['CN','PREV_PLT_CN','INVYR','MEASYEAR','REMPER','PLOT_STATUS_CD','DESIGNCD','MANUAL','UNITCD','KINDCD'])
    p=p.merge(pl.rename(columns={'CN':'PLT_CN'}),on='PLT_CN')
    prev=pl[['CN','MEASYEAR','DESIGNCD','INVYR','MANUAL']].rename(columns={'CN':'PREV_PLT_CN','MEASYEAR':'Y1','DESIGNCD':'DES1','INVYR':'INV1','MANUAL':'MAN1'})
    p=p.merge(prev,on='PREV_PLT_CN',how='left')
    m=rd(s,'SUBP_COND_CHNG_MTRX',['PLT_CN','PREV_PLT_CN','SUBP','SUBPTYP','CONDID','PREVCOND','SUBPTYP_PROP_CHNG'])
    m=m[(m.SUBPTYP==1)&m.PLT_CN.isin(p.PLT_CN)]
    co=rd(s,'COND',['PLT_CN','CONDID','COND_STATUS_CD','PRESNFCD','FORTYPCD','DSTRBCD1'])
    m=m.merge(co,on=['PLT_CN','CONDID'])
    m=m.merge(co.rename(columns={'PLT_CN':'PREV_PLT_CN','CONDID':'PREVCOND','COND_STATUS_CD':'S1','PRESNFCD':'NF1','FORTYPCD':'FT1','DSTRBCD1':'D1'}),on=['PREV_PLT_CN','PREVCOND'])
    m=m[m.COND_STATUS_CD.between(1,4)&m.S1.between(1,4)].copy()
    a=m.SUBPTYP_PROP_CHNG/4
    L=(m.S1==1)&(m.COND_STATUS_CD!=1); G=(m.S1!=1)&(m.COND_STATUS_CD==1)
    def cls(code,stat):
        r=np.select([code.between(10,19),code.between(20,29),code.between(30,39),code.notna()],['ag','range','dev','othercode'],'none')
        return np.where(stat.isin([3,4]),'water',r)
    m['to']=cls(m.PRESNFCD,m.COND_STATUS_CD); m['fr']=cls(m.NF1,m.S1)
    cols={'loss':a*L,'gain':a*G,'f1':a*(m.S1==1),'f2':a*(m.COND_STATUS_CD==1),'samp':a}
    for k in ['ag','range','dev','water','none','othercode']:
        cols['loss_'+k]=a*(L&(m.to==k)); cols['gain_'+k]=a*(G&(m.fr==k))
    y=pd.DataFrame(cols); y['PLT_CN']=m.PLT_CN; y=y.groupby('PLT_CN').sum().reset_index()
    p=p.merge(y,on='PLT_CN',how='left'); p['has_mtrx']=p.PLT_CN.isin(m.PLT_CN)
    p[list(cols)]=p[list(cols)].fillna(0); p['state']=s; p['end']=row.END_INVYR; P.append(p)
    m['state']=s; M.append(m[(L|G)][['state','PLT_CN','to','fr','PRESNFCD','NF1','COND_STATUS_CD','S1','FT1','SUBPTYP_PROP_CHNG']])
x=pd.concat(P,ignore_index=True); x.to_pickle('plots.pkl'); pd.concat(M).to_pickle('moves.pkl')
pd.DataFrame(info).to_csv('evinfo.csv',index=False)
i=pd.DataFrame(info); print(i[i.state.isin(['TX','WY','CA','OR','WA','NM','ME','OK','KY','MT'])].to_string()); print('noncand>1',list(i[i.n_cand>1].state)); print('DONE',len(i),len(x))
