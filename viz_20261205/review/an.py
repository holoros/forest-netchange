import pandas as pd, numpy as np
x=pd.read_pickle('plots.pkl'); K=1e3
meta=['state','region','STRATUM_CN','ESTN_UNIT_CN','EXPNS','P1POINTCNT','P2POINTCNT']
def est(df,col):
    d=df[meta].copy(); d['y']=col.values
    h=d.groupby(['state','ESTN_UNIT_CN','STRATUM_CN']).agg(n=('y','size'),m=('y','mean'),s2=('y','var'),E=('EXPNS','first'),P1=('P1POINTCNT','first'),P2=('P2POINTCNT','first')).reset_index()
    h['s2']=h.s2.fillna(0); h['A']=h.E*h.P2
    g=h.groupby(['state','ESTN_UNIT_CN'])
    Au=g.A.transform('sum'); n=g.n.transform('sum'); W=h.P1/g.P1.transform('sum')
    tot=(d.y*d.EXPNS).sum()
    vv=h.s2/h.n
    V=(Au**2/n*(W*h.n*vv+(1-W)*h.n/n*vv)).sum()
    return tot/K, np.sqrt(V)/K
x['net']=x.gain-x.loss
for k in ['dev','ag','range','water','nocode','oth']: x['net_'+k]=x['gain_'+k]-x['loss_'+k]
x['net_use']=x.net_dev+x.net_ag
NE='CT ME MA NH RI VT'.split()
groups={'CONUS':x.index==x.index,'North':x.region=='North','South':x.region=='South','West':x.region=='West','NewEng':x.state.isin(NE),'TX':x.state=='TX'}
V=['loss','gain','net','net_use','net_dev','net_ag','loss_dev','gain_dev','loss_ag','gain_ag','loss_range','gain_range','gain_nocode','loss_nocode','net_water','net_oth','net_range']
def show(g,mask,vs=V):
    d=x[mask]
    print('==',g,'states',d.state.nunique(),'plots_remeas',int((d.REMPER>0).sum()))
    for c in vs:
        t,se=est(d,d[c]); print(f'  {c:12s} {t:10.1f} se {se:6.1f}  [{t-1.96*se:.1f}, {t+1.96*se:.1f}]')
for g,m in groups.items(): show(g,np.asarray(m))
r=x[x.REMPER>0]
print('REMPER quantiles',r.REMPER.quantile([0,.01,.05,.1,.25,.5,.75,.9,.95,.99,1]).to_dict())
print('share 5-10', r.REMPER.between(4.5,10.4).mean(), 'mean',r.REMPER.mean())
print('REMPER by region',r.groupby('region').REMPER.median().to_dict())
w=x[(x.state=='WY')]; print('WY INVYR',w.INVYR.min(),w.INVYR.max(),'MEASYEAR',w.MEASYEAR.min(),w.MEASYEAR.max(),len(w))
t,_=est(x[x.state=='WY'],x[x.state=='WY'].net); print('WY net',t)
print(x.groupby('state')[['evalid','end']].first().loc[['TX','OK','CA','OR','WA','WY','NY','ME']])
st={s:{c:(x[x.state==s][c]*x[x.state==s].EXPNS).sum()/K for c in ['gain','loss','net','net_use','net_dev','gain_nocode']} for s in sorted(x.state.unique())}
st=pd.DataFrame(st).T; st.to_csv('state.csv'); print(st.round(1).to_string())
