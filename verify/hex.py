import os
import pandas as pd, numpy as np
D=os.environ['FIA_DIR']
x=pd.read_pickle('plots_y.pkl')
ll=pd.concat([pd.read_csv(f'{D}/{s}_PLOT.csv',usecols=['CN','LAT','LON'],dtype={'CN':str}) for s in x.state.unique()])
x=x.merge(ll,left_on='PLT_CN',right_on='CN',how='left'); n0=len(x); x=x.dropna(subset=['LAT','LON']); print('dropped no coord',n0-len(x))
for c in ['loss_use','gain_use','net_use','net_range','net']: x[c]=100*x[c]/x.ADJ_FACTOR_SUBP
x['nr']=x.net_use+x.net_range
def albers(lon,lat):
    a=6378137; f=1/298.257222101; e=np.sqrt(2*f-f*f); r=np.pi/180
    q=lambda p:(1-e*e)*(np.sin(p)/(1-e*e*np.sin(p)**2)-np.log((1-e*np.sin(p))/(1+e*np.sin(p)))/(2*e))
    m=lambda p:np.cos(p)/np.sqrt(1-e*e*np.sin(p)**2)
    p1,p2,p0,l0=29.5*r,45.5*r,23*r,-96*r
    n=(m(p1)**2-m(p2)**2)/(q(p2)-q(p1)); C=m(p1)**2+n*q(p1)
    rho=a*np.sqrt(C-n*q(lat*r))/n; r0=a*np.sqrt(C-n*q(p0))/n; th=n*(lon*r-l0)
    return rho*np.sin(th), r0-rho*np.cos(th)
X,Y=albers(x.LON.values,x.LAT.values)
def hexid(X,Y,w):
    s=w/np.sqrt(3); q=(np.sqrt(3)/3*X-Y/3)/s; r=(2/3*Y)/s; z=-q-r
    rq,rr,rz=np.round(q),np.round(r),np.round(z); dq,dr,dz=abs(rq-q),abs(rr-r),abs(rz-z)
    a=(dq>dr)&(dq>dz); rq=np.where(a,-rr-rz,rq); b=(~a)&(dr>dz); rr=np.where(b,-rq-rz,rr)
    return (rq.astype(int)*100000+rr.astype(int)), s*np.sqrt(3)*(rq+rr/2), s*1.5*rr
for km in (12,50):
    h,cx,cy=hexid(X,Y,km*1000); x[f'h{km}']=h
    if km==50: x['cx']=cx; x['cy']=cy
for km in (50,12):
    g=x.groupby(f'h{km}').net_use.agg(['size','mean','std'])
    se=g['std']/np.sqrt(g['size'])
    sig=(abs(g['mean'])>1.96*se)&(g['mean']!=0)
    print(f'{km}km hexes {len(g)} plots q',g['size'].quantile([0,.05,.1,.25,.5,.75,.95]).to_dict(),'n<5',int((g['size']<5).sum()),'n<10',int((g['size']<10).sum()),'n<30',int((g['size']<30).sum()))
    print(' share exactly zero',round((g['mean']==0).mean(),3),'share |mean|>1.96se',round(sig.mean(),3),'among nonzero',round(sig[g['mean']!=0].mean(),3))
    sat=g[abs(g['mean'])>=0.4]; print(' |value|>=0.4 hexes',len(sat),'median n',sat['size'].median(),'with n<30',int((sat['size']<30).sum()),'|v|>=0.8',int((abs(g['mean'])>=.8).sum()),'of which n<30',int(((abs(g['mean'])>=.8)&(g['size']<30)).sum()))
    th=pd.read_csv(f'../hex{km}.csv'); print(' theirs hexes',len(th),'n sum',th.n.sum(),'mine',g['size'].sum(),'sorted value max abs diff', float(np.abs(np.sort(th.net_use.values)-np.sort(g['mean'].values)).max()) if len(th)==len(g) else 'len differ')
g50=x.groupby('h50').agg(n=('net_use','size'),v=('net_use','mean'))
a12=x.groupby(['h50','h12']).net_use.mean().groupby('h50').mean()
print('12km hex values averaged within 50km vs 50km: r',round(np.corrcoef(g50.v,a12.reindex(g50.index))[0,1],3),'sign agree (nonzero)',round(float((np.sign(g50.v)==np.sign(a12.reindex(g50.index)))[g50.v!=0].mean()),3))
rng=np.random.default_rng(1); rs=[];sg=[]
for i in range(20):
    half=rng.random(len(x))<.5
    A=x[half].groupby('h50').net_use.mean(); B=x[~half].groupby('h50').net_use.mean(); i_=A.index.intersection(B.index)
    a,b=A[i_],B[i_]; rs.append(np.corrcoef(a,b)[0,1]); m=(a!=0)&(b!=0); sg.append((np.sign(a[m])==np.sign(b[m])).mean())
print('50km split-half r',round(np.mean(rs),3),'sign agreement among both-nonzero',round(np.mean(sg),3))
st=x.groupby('h50').state.agg(lambda s:s.mode()[0])
south="AL AR FL GA KY LA MS NC OK SC TN TX VA".split(); west="AZ CA CO ID MT NV NM OR UT WA WY".split()
g50['reg']=np.where(st.isin(south),'South',np.where(st.isin(west),'West','North'))
g50['nr']=x.groupby('h50').nr.mean(); g50['net']=x.groupby('h50').net.mean()
for r,d in g50.groupby('reg'):
    print(r,len(d),'brown<-0.05',int((d.v<-.05).sum()),'green>0.05',int((d.v>.05).sum()),'with range: brown',int((d.nr<-.05).sum()),'green',int((d.nr>.05).sum()),'corr use vs use+range',round(np.corrcoef(d.v,d.nr)[0,1],2),'share |v|>=.2 use',round((abs(d.v)>=.2).mean(),3),'use+range',round((abs(d.nr)>=.2).mean(),3))
