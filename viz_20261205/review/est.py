# Independent estimator: EVALIDator-style (SUBP or MACR basis), post-stratified variance by estimation unit. Aggregates only.
import pandas as pd, numpy as np, glob, os, sys
from multiprocessing import Pool
F='/home/aaron/jobs/rd_subplot_20261101/fia'; O=os.path.dirname(os.path.abspath(__file__))
S='AL AR FL GA KY LA MS NC OK SC TN TX VA'.split(); W='AZ CA CO ID MT NV NM OR UT WA WY'.split()
def rd(s,t,c): return pd.read_csv(f'{F}/{s}_{t}.csv',usecols=c,dtype={k:str for k in c if k.endswith('CN') and k not in()},low_memory=False)
def one(s):
    ev=rd(s,'POP_EVAL',['CN','EVALID','END_INVYR','START_INVYR','LOCATION_NM','EVAL_DESCR'])
    ty=rd(s,'POP_EVAL_TYP',['EVAL_CN','EVAL_TYP'])
    typ='EXPCURR' if s=='WY' else 'EXPCHNG'
    e=ev[ev.CN.isin(ty[ty.EVAL_TYP==typ].EVAL_CN)]
    if (~e.LOCATION_NM.str.contains('(',regex=False)).any(): e=e[~e.LOCATION_NM.str.contains('(',regex=False)]
    pa=rd(s,'POP_PLOT_STRATUM_ASSGN',['PLT_CN','STRATUM_CN','EVALID'])
    pa=pa[pa.EVALID.isin(e.EVALID)]
    e=e.assign(n=e.EVALID.map(pa.EVALID.value_counts())).dropna(subset=['n']).sort_values(['END_INVYR','n'],ascending=False)
    use=e.iloc[0]; pa=pa[pa.EVALID==use.EVALID]
    st=rd(s,'POP_STRATUM',['CN','ESTN_UNIT_CN','EXPNS','ADJ_FACTOR_SUBP','ADJ_FACTOR_MACR','P1POINTCNT','P2POINTCNT']).rename(columns={'CN':'STRATUM_CN'})
    p=pa.merge(st,on='STRATUM_CN').merge(rd(s,'PLOT',['CN','REMPER','INVYR','MEASYEAR','PREV_PLT_CN','DESIGNCD']).rename(columns={'CN':'PLT_CN'}),on='PLT_CN')
    m=rd(s,'SUBP_COND_CHNG_MTRX',['PLT_CN','PREV_PLT_CN','SUBP','SUBPTYP','CONDID','PREVCOND','SUBPTYP_PROP_CHNG'])
    m=m[m.PLT_CN.isin(p.PLT_CN)]
    if s=='WY':
        p=p[(p.REMPER>0)&p.PLT_CN.isin(m.PLT_CN)].copy()
        n=p.groupby('STRATUM_CN').PLT_CN.transform('size')
        p['EXPNS']=p.EXPNS*p.P2POINTCNT/n; p['P2POINTCNT']=n
    co=rd(s,'COND',['PLT_CN','CONDID','COND_STATUS_CD','PRESNFCD','PROP_BASIS','FORTYPCD','OWNGRPCD'])
    m=m.merge(co[['PLT_CN','CONDID','COND_STATUS_CD','PRESNFCD','PROP_BASIS']],on=['PLT_CN','CONDID'])
    c0=co.rename(columns={'PLT_CN':'PREV_PLT_CN','CONDID':'PREVCOND','COND_STATUS_CD':'S1','PRESNFCD':'P1','FORTYPCD':'FT1'})[['PREV_PLT_CN','PREVCOND','S1','P1','FT1']]
    m=m.merge(c0,on=['PREV_PLT_CN','PREVCOND'])
    mac=m.PROP_BASIS=='MACR'
    m=m[(mac&(m.SUBPTYP==3))|(~mac&(m.SUBPTYP==1))]
    m=m[m.COND_STATUS_CD.isin([1,2,3,4])&m.S1.isin([1,2,3,4])]
    adj=p.set_index('PLT_CN')
    a=np.where(m.PROP_BASIS=='MACR',m.PLT_CN.map(adj.ADJ_FACTOR_MACR),m.PLT_CN.map(adj.ADJ_FACTOR_SUBP))
    a=m.SUBPTYP_PROP_CHNG*a/4
    L=(m.S1==1)&(m.COND_STATUS_CD!=1); G=(m.S1!=1)&(m.COND_STATUS_CD==1)
    cls={'dev':(30,39),'ag':(10,19),'range':(20,29),'oth':(40,99)}
    d={'loss':a*L,'gain':a*G}
    for k,(lo,hi) in cls.items():
        d['loss_'+k]=a*(L&m.PRESNFCD.between(lo,hi)); d['gain_'+k]=a*(G&m.P1.between(lo,hi))
    d['loss_water']=a*(L&m.COND_STATUS_CD.isin([3,4])); d['gain_water']=a*(G&m.S1.isin([3,4]))
    d['loss_nocode']=a*(L&(m.COND_STATUS_CD==2)&m.PRESNFCD.isna()); d['gain_nocode']=a*(G&(m.S1==2)&m.P1.isna())
    y=pd.DataFrame(d); y['PLT_CN']=m.PLT_CN; y=y.groupby('PLT_CN').sum()
    p=p.join(y,on='PLT_CN'); v=list(y.columns); p[v]=p[v].fillna(0)
    ok=p.REMPER>0
    for c in v: p[c]=np.where(ok,p[c]/p.REMPER.where(ok,1),0)
    p['state']=s; p['evalid']=use.EVALID; p['end']=use.END_INVYR; p['desc']=use.EVAL_DESCR
    p['region']='South' if s in S else 'West' if s in W else 'North'
    # forest->nonforest composition by forest type group (aggregate)
    comp=None
    if s=='TX':
        w=a*m.PLT_CN.map(adj.EXPNS)/m.PLT_CN.map(adj.REMPER).where(lambda r:r>0)
        t=pd.DataFrame({'FT':(m.FT1//10*10),'lossrange':w*(L&m.PRESNFCD.between(20,29)),'loss':w*L})
        comp=t.groupby('FT')[['lossrange','loss']].sum()
    return p,v,comp
sts=sorted({os.path.basename(f)[:2] for f in glob.glob(F+'/*_PLOT.csv')})
with Pool(4) as P: res=P.map(one,sts)
x=pd.concat([r[0] for r in res]); v=res[0][1]
x.drop(columns=[]).to_pickle(O+'/plots.pkl')
for r in res:
    if r[2] is not None: r[2].to_csv(O+'/tx_ft.csv')
print(len(sts))
