import pandas as pd, numpy as np
E=pd.read_csv('my_ev.csv'); S=pd.read_csv('state_est.csv',index_col=0); V=pd.read_csv('state_se.csv',index_col=0)
th=pd.read_csv('../netchange_state.csv',index_col='state')
info=pd.read_csv('evinfo.csv',index_col='state')
for c in ['error','err_loss','err_gain']:
    if c in E: print(c,E.dropna(subset=[c])[['state',c]].values.tolist())
E=E.set_index('state')
print('evalid mismatch',[(s,E.evalid[s],int(info.evalid[s])) for s in E.index if str(E.evalid[s]).split(';')[0].split('.')[0]!=str(info.evalid[s])])
E=E.dropna(subset=['gain'])
for v in ['gain','loss']:
    E['mine_'+v]=S.loc[E.index,v]*1000; E['pct_'+v]=100*(E['mine_'+v]/E[v]-1)
    E['seratio_'+v]=V.loc[E.index,v]*1000/E[v+'_se']
    E['f_check_'+v]=E[v+'_f']-E[v]
print('n states',len(E))
print('totals kac EV gain',E.gain.sum()/1e3,'loss',E.loss.sum()/1e3,'net',(E.gain.sum()-E.loss.sum())/1e3,'| mine same states',E.mine_gain.sum()/1e3,E.mine_loss.sum()/1e3,(E.mine_gain.sum()-E.mine_loss.sum())/1e3)
print('states with abs diff>0.01% :'); print(E[(E.pct_gain.abs()>.01)|(E.pct_loss.abs()>.01)][['gain','mine_gain','pct_gain','loss','mine_loss','pct_loss']].round(2).to_string())
print('strFilter total minus matrix max', E.f_check_loss.abs().max(), E.f_check_gain.abs().max())
print('SE ratio mine/EV loss',E.seratio_loss.describe().round(3).to_dict()); print('gain',E.seratio_gain.describe().round(3).to_dict())
print(E.loc[[s for s in ['TX','GA','AL','OK','NC','ME','MN','MO','PA','CO','CA','OR','ID','MT','WY'] if s in E.index],['wc','gain','mine_gain','loss','mine_loss','loss_se','seratio_loss','gain_se','seratio_gain']].round(3).to_string())
# their simplified SE vs sum of EV variances
print('EV national SE loss',np.sqrt((E.loss_se**2).sum())/1e3,'gain',np.sqrt((E.gain_se**2).sum())/1e3, 'mine',np.sqrt((V.loc[E.index,'loss']**2).sum()),np.sqrt((V.loc[E.index,'gain']**2).sum()))
south="AL AR FL GA KY LA MS NC OK SC TN TX VA".split(); west="AZ CA CO ID MT NV NM OR UT WA WY".split()
for n,l in [('South',south),('West',[s for s in west if s in E.index]),('North',[s for s in E.index if s not in south+west])]:
    e=E.loc[l]; print(n,len(e),'EV net',round((e.gain.sum()-e.loss.sum())/1e3,1),'mine',round((e.mine_gain.sum()-e.mine_loss.sum())/1e3,1),'EVgain',round(e.gain.sum()/1e3,1),'EVloss',round(e.loss.sum()/1e3,1))
ne=E.loc["CT ME MA NH RI VT".split()]; print('NE EV net',(ne.gain.sum()-ne.loss.sum())/1e3)
print('WY mine net,se',S.loc['WY','net'],V.loc['WY','net'],'gain',S.loc['WY','gain'],V.loc['WY','gain'],'net_use',S.loc['WY','net_use'],V.loc['WY','net_use'])
print('TX net, net_use, se',S.loc['TX',['net','net_use','net_dev','net_ag','net_range','net_water','net_none','gain_none']].round(1).to_dict(),V.loc['TX',['net','net_use','net_range']].round(1).to_dict())
