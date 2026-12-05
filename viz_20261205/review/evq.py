import urllib.request, urllib.parse, json, time, pandas as pd, numpy as np, os
from concurrent.futures import ThreadPoolExecutor
x=pd.read_pickle('plots.pkl')
x=x[x.state!='WY']
fips=dict(AL=1,AZ=4,AR=5,CA=6,CO=8,CT=9,DE=10,FL=12,GA=13,ID=16,IL=17,IN=18,IA=19,KS=20,KY=21,LA=22,ME=23,MD=24,MA=25,MI=26,MN=27,MS=28,MO=29,MT=30,NE=31,NV=32,NH=33,NJ=34,NM=35,NY=36,NC=37,ND=38,OH=39,OK=40,OR=41,PA=42,RI=44,SC=45,SD=46,TN=47,TX=48,UT=49,VT=50,VA=51,WA=53,WV=54,WI=55)
def get(sn,wc):
    f=f'ev_{sn}_{wc}.json'
    if os.path.exists(f): return json.load(open(f))
    q=urllib.parse.urlencode(dict(snum=sn,wc=wc,rselected='Land Use - Major',cselected='None',outputFormat='NJSON'))
    j=json.loads(urllib.request.urlopen('https://apps.fs.usda.gov/fiadb-api/fullreport?'+q,timeout=40).read())['estimates']
    json.dump(j,open(f,'w')); return j
def one(s):
    end=int(x[x.state==s].end.iloc[0]); wc=fips[s]*10000+end
    try:
        b,e=get(136,wc),get(137,wc)
        isf=lambda g:any(k in g for k in ('Timberland','Reserved','Other forest'))
        loss=sum(r['ESTIMATE'] for r in e if not isf(r['GRP1']))
        gain=sum(r['ESTIMATE'] for r in e if isf(r['GRP1']))-sum(r['ESTIMATE'] for r in b if isf(r['GRP1']))
        d=x[x.state==s]
        return (s,gain,loss,(d.gain*d.EXPNS).sum(),(d.loss*d.EXPNS).sum())
    except Exception as ex: return (s,str(ex)[:60])
with ThreadPoolExecutor(8) as p: out=list(p.map(one,sorted(x.state.unique())))
ok=[o for o in out if len(o)==5]; print(len(ok),[o for o in out if len(o)!=5])
mx={}
for s,g,l,mg,ml in ok:
    dg=(mg-g)/g*100; dl=(ml-l)/l*100
    if abs(dg)>0.01 or abs(dl)>0.01: print(s,'gain%',round(dg,2),'loss%',round(dl,2),'net ev',round(g-l),'mine',round(mg-ml))
print('sum ev gain',sum(o[1] for o in ok),'loss',sum(o[2] for o in ok))
