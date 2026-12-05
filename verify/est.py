import pandas as pd, numpy as np
x=pd.read_pickle('plots.pkl')
ok=(x.REMPER>0)
Y=[c for c in x.columns if c.startswith(('loss','gain'))]
x['ok']=ok
for c in Y: x[c]=np.where(ok, x[c]/x.REMPER.where(ok,1), 0)*x.ADJ_FACTOR_SUBP
x['net']=x.gain-x.loss
for k in ['dev','ag','range','water','none']: x['net_'+k]=x['gain_'+k]-x['loss_'+k]
x['net_use']=x.net_dev+x.net_ag
x['loss_use']=x.loss_dev+x.loss_ag; x['gain_use']=x.gain_dev+x.gain_ag
Y=Y+['net','net_dev','net_ag','net_use','net_range','net_water','net_none','loss_use','gain_use']
# Wyoming: remeasured subset only
wy=x.state=='WY'
x=x[~wy | (ok & x.has_mtrx)].copy()
def estimate(d, v):
    tot=0; var=0
    for (s,u),g in d.groupby(['state','ESTN_UNIT_CN']):
        h=g.groupby('STRATUM_CN')
        st=h[['EXPNS','P1POINTCNT','P2POINTCNT']].first()
        cnt=h.size()
        n_h=cnt if s=='WY' else st.P2POINTCNT
        A=(st.EXPNS*st.P2POINTCNT).sum(); W=st.P1POINTCNT/st.P1POINTCNT.sum(); n=n_h.sum()
        S=h[v].sum(); SS=(g[v]**2).groupby(g.STRATUM_CN).sum()
        mean=S.div(n_h,axis=0)
        s2=(SS-mean.pow(2).mul(n_h,axis=0)).div((n_h-1).clip(lower=1),axis=0).clip(lower=0)
        vy=s2.div(n_h,axis=0)
        tot=tot+A*mean.mul(W,axis=0).sum()
        var=var+A**2/n*(vy.mul(W*n_h,axis=0).sum()+vy.mul((1-W)*n_h/n,axis=0).sum())
    return tot/1e3, np.sqrt(var)/1e3
south="AL AR FL GA KY LA MS NC OK SC TN TX VA".split(); west="AZ CA CO ID MT NV NM OR UT WA WY".split()
x['region']=np.where(x.state.isin(south),'South',np.where(x.state.isin(west),'West','North'))
rows=[]
states={}
for s,g in x.groupby('state'):
    t,se=estimate(g,Y); states[s]=(t,se)
S=pd.DataFrame({s:v[0] for s,v in states.items()}).T; V=pd.DataFrame({s:v[1]**2 for s,v in states.items()}).T
S.to_csv('state_est.csv'); np.sqrt(V).to_csv('state_se.csv')
plains=['KS','NE','ND','SD']; osi="GA TX NC FL AR AL VA MS MO SC TN".split()
ne="CT ME MA NH RI VT".split(); nc="IL IN IA KS MI MN MO NE ND OH SD WI".split()
al=list(S.index)
G={'CONUS':al,'North':[s for s in al if s not in south+west],'South':south,'West':west,'NewEngland':ne,'NorthCentral':nc,
 'CONUS_noWY':[s for s in al if s!='WY'],'West_noWY':[s for s in west if s!='WY'],'CONUS_noTX':[s for s in al if s!='TX'],'South_noTX':[s for s in south if s!='TX'],
 'North_noPlains':[s for s in al if s not in south+west+plains],'West_withPlains':west+plains,'OSI11':osi,'nonOSI':[s for s in al if s not in osi],
 'South_not_OSI':[s for s in south if s not in osi],'CONUS_noMEPlains':[s for s in al if s not in plains]}
out={}
for k,l in G.items():
    t=S.loc[l].sum(); se=np.sqrt(V.loc[l].sum())
    for v in Y: rows.append((k,v,round(t[v],2),round(se[v],2),round(t[v]-1.96*se[v],1),round(t[v]+1.96*se[v],1)))
R=pd.DataFrame(rows,columns='group var kac se lo hi'.split()); R.to_csv('my_regions.csv',index=False)
pd.set_option('display.width',250)
sel=['loss','gain','net','net_use','net_dev','net_ag','loss_dev','gain_dev','loss_ag','gain_ag','loss_range','gain_range','gain_none','loss_none','net_range','net_water','loss_use','gain_use']
print(R.pivot(index='var',columns='group',values='kac').loc[sel,['CONUS','North','South','West','NewEngland','NorthCentral']].to_string())
print(R.pivot(index='var',columns='group',values='se').loc[sel,['CONUS','North','South','West','NewEngland','NorthCentral']].to_string())
for k in G:
    r=R[(R.group==k)&R['var'].isin(['net','net_use','net_dev','net_ag','gain','loss'])]
    print(k,' '.join(f"{a}={b:.1f}[{c},{d}]" for a,b,c,d in zip(r['var'],r.kac,r.lo,r.hi)))
t=S[['loss','gain','net','net_use','net_dev','net_ag','loss_range','gain_range','gain_none']]
print(t.loc[['TX','WY','OK','GA','FL','NC','ME','MA','CT','NH','VT','RI']].round(1).to_string())
c=S.loc[al]
print('share loss_range of loss', c.loss_range.sum()/c.loss.sum(), 'share (range gain+loss)/(all moves)', (c.loss_range.sum()+c.gain_range.sum())/(c.loss.sum()+c.gain.sum()))
print('per minute', c.loss.sum()*1000/525960, c.gain.sum()*1000/525960)
for lab,l in [('OSI11 net_use share',osi)]:
    print(lab, c.loc[l].net_use.sum()/c.net_use.sum(), 'gross loss_use share',c.loc[l].loss_use.sum()/c.loss_use.sum(),'share of South-region only', c.loc[[s for s in osi if s in south]].net_use.sum()/c.loc[south].net_use.sum(), c.loc[osi].net_use.sum())
print('remper quantiles (plots, area of any)',x[x.ok].REMPER.quantile([.01,.05,.1,.25,.5,.75,.9,.95,.99]).to_dict())
r=x[x.ok].REMPER; w=x[x.ok].EXPNS
for lo,hi in [(0,5.5),(5.5,10.49),(10.49,99),(0,4.5),(5.95,10.05)]:
    m=(r>lo)&(r<=hi); print('remper',lo,hi,'plot share',round(m.mean(),3),'area share',round(w[m].sum()/w.sum(),3))
print(x[x.ok].groupby('region').REMPER.quantile([.1,.5,.9]).unstack())
print('nonremeasured share by state >0.02', (1-x.groupby('state').ok.mean()).loc[lambda s:s>.02].round(3).to_dict())
x.to_pickle('plots_y.pkl')
