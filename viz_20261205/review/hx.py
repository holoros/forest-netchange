# hex noise check on public fuzzed coordinates; prints aggregate shares only
import pandas as pd, numpy as np, glob
x=pd.read_pickle('plots.pkl')
F='/home/aaron/jobs/rd_subplot_20261101/fia'
ll=pd.concat([pd.read_csv(f,usecols=['CN','LAT','LON'],dtype={'CN':str}) for f in glob.glob(F+'/*_PLOT.csv')])
x=x.merge(ll,left_on='PLT_CN',right_on='CN')
a=6378137;f=1/298.257222101;e=np.sqrt(2*f-f*f);r=np.pi/180
q=lambda p:(1-e*e)*(np.sin(p)/(1-e*e*np.sin(p)**2)-np.log((1-e*np.sin(p))/(1+e*np.sin(p)))/(2*e))
mm=lambda p:np.cos(p)/np.sqrt(1-e*e*np.sin(p)**2)
p1,p2,p0,l0=29.5*r,45.5*r,23*r,-96*r
n=(mm(p1)**2-mm(p2)**2)/(q(p2)-q(p1));C=mm(p1)**2+n*q(p1)
rho=a*np.sqrt(C-n*q(x.LAT.values*r))/n;r0=a*np.sqrt(C-n*q(p0))/n;th=n*(x.LON.values*r-l0)
X=rho*np.sin(th);Y=r0-rho*np.cos(th);s=50000/np.sqrt(3)
Q=(np.sqrt(3)/3*X-Y/3)/s;R=(2/3*Y)/s;Z=-Q-R
rq,rr,rz=np.round(Q),np.round(R),np.round(Z);dq,dr,dz=abs(rq-Q),abs(rr-R),abs(rz-Z)
A=(dq>dr)&(dq>dz);rq=np.where(A,-rr-rz,rq);B=(~A)&(dr>dz);rr=np.where(B,-rq-rz,rr)
x['q']=rq;x['r']=rr
x['u']=x.gain_ag+x.gain_dev-x.loss_ag-x.loss_dev
g=x.groupby(['q','r']).u.agg(['size','mean','std'])
reg=x.groupby(['q','r']).region.agg(lambda v:v.mode().iat[0])
g['reg']=reg
g['se']=g['std']/np.sqrt(g['size']); sig=(abs(g['mean'])>1.96*g.se)&(g['mean']!=0)
print('hexes',len(g),'distinct from zero',sig.mean(),'among nonzero',sig[g['mean']!=0].mean())
g['brown']=g['mean']<0; g['dark']=g['mean']<-0.002; g['green']=g['mean']>0; g['sigb']=sig&(g['mean']<0)
print(g.groupby('reg')[['brown','dark','green','sigb']].mean()); print(g.groupby('reg')['mean'].mean()*100)
