import pandas as pd, numpy as np
m=pd.read_pickle('moves.pkl'); p=pd.read_pickle('plots_y.pkl')[['PLT_CN','EXPNS','ADJ_FACTOR_SUBP','REMPER','Y1','MAN1','DES1','UNITCD','ok']]
m=m.merge(p,on='PLT_CN'); m=m[m.ok]
m['kac']=m.EXPNS*m.ADJ_FACTOR_SUBP*m.SUBPTYP_PROP_CHNG/4/m.REMPER/1e3
G=m[(m.S1!=1)&(m.COND_STATUS_CD==1)].copy()
n=G[G.fr=='none']
print('nocode gain total',n.kac.sum().round(1))
print(n.groupby('state').kac.sum().round(1).to_dict())
print('S1',n.groupby('S1').kac.sum().round(1).to_dict())
print('Y1',n.groupby('Y1').kac.sum().round(0).to_dict())
print('MAN1',n.groupby('MAN1').kac.sum().round(0).to_dict())
for s in ['TX','AZ','CO','ID','MT','NM','UT','NV']:
    t=G[G.state==s].groupby('fr').kac.sum().round(1).to_dict(); L=m[(m.state==s)&(m.S1==1)&(m.COND_STATUS_CD!=1)].groupby('to').kac.sum().round(1).to_dict()
    print(s,'gain from',t,'| loss to',L)
print('nocode gains current FORTYPCD (cond of gain) not available here; share by Y1<2011 for states:')
tx=G[G.state=='TX']; print(tx.groupby(['fr','Y1']).kac.sum().round(0).unstack(0).to_string())
# loss side: nonforest codes in detail
Ls=m[(m.S1==1)&(m.COND_STATUS_CD!=1)]
print('loss to PRESNFCD',Ls.groupby('PRESNFCD').kac.sum().round(1).to_dict())
print('gain from PRESNFCD',G.groupby('NF1').kac.sum().round(1).to_dict())
