import pandas as pd, numpy as np
exec(open('an.py').read().split("def show")[0].split("NE=")[0])
cg=x.gain-x.gain_nocode
# proportional allocation: state-level coded-gain shares
fd={};fa={}
for s,d in x.groupby('state'):
    tot=((d.gain-d.gain_nocode)*d.EXPNS).sum(); fd[s]=(d.gain_dev*d.EXPNS).sum()/tot; fa[s]=(d.gain_ag*d.EXPNS).sum()/tot
fd=x.state.map(fd); fa=x.state.map(fa)
sc={'base':(x.net_use,x.net_dev,x.net_ag),
 'unc_all_to_use(dev)':(x.net_use+x.gain_nocode,x.net_dev+x.gain_nocode,x.net_ag),
 'unc_all_to_use(ag)':(x.net_use+x.gain_nocode,x.net_dev,x.net_ag+x.gain_nocode),
 'unc_proportional':(x.net_use+x.gain_nocode*(fd+fa),x.net_dev+x.gain_nocode*fd,x.net_ag+x.gain_nocode*fa),
 'incl_range':(x.net_use+x.net_range,x.net_dev,x.net_ag),
 'incl_range+unc_all':(x.net_use+x.net_range+x.gain_nocode,x.net_dev,x.net_ag)}
drops={'all48':x.state!='','noTX':x.state!='TX','noWY':x.state!='WY','noTXWY':~x.state.isin(['TX','WY'])}
for dn,dm in drops.items():
    for sn,(u,dv,ag) in sc.items():
        out=[]
        for g in ['CONUS','North','South','West']:
            m=np.asarray(dm&((x.region==g)|(g=='CONUS')))
            vals=[]
            for nm,col in (('use',u),('dev',dv),('ag',ag),('all',x.net)):
                if nm in('dev','ag') and sn.startswith('incl'): continue
                if nm=='all' and sn!='base': continue
                t,se=est(x[m],col[m]); vals.append(f'{nm} {t:.0f} [{t-1.96*se:.0f},{t+1.96*se:.0f}]')
            out.append(g+': '+'; '.join(vals))
        print(f'## {dn} | {sn}\n   '+'\n   '.join(out))
