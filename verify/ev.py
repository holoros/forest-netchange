import urllib.request,urllib.parse,json,csv,time,pandas as pd
from concurrent.futures import ThreadPoolExecutor
fips=dict(AL=1,AZ=4,AR=5,CA=6,CO=8,CT=9,DE=10,FL=12,GA=13,ID=16,IL=17,IN=18,IA=19,KS=20,KY=21,LA=22,ME=23,MD=24,MA=25,MI=26,MN=27,MS=28,MO=29,MT=30,NE=31,NV=32,NH=33,NJ=34,NM=35,NY=36,NC=37,ND=38,OH=39,OK=40,OR=41,PA=42,RI=44,SC=45,SD=46,TN=47,TX=48,UT=49,VT=50,VA=51,WA=53,WV=54,WI=55,WY=56)
def get(**k):
    q=urllib.parse.urlencode(dict(outputFormat='NJSON',**k))
    err=None
    for i in range(3):
        try: return json.loads(urllib.request.urlopen('https://apps.fs.usda.gov/fiadb-api/fullreport?'+q,timeout=150).read())
        except Exception as e: err=e; time.sleep(4)
    raise err
info=pd.read_csv('evinfo.csv')
M='Land Use - Major'
F=('0001','0002','0003','0011'); NF=('0004','0005','0006')
def code(s): return s.strip('` ').split()[0]
def one(r):
    s=r.state; wc=fips[s]*10000+int(r.end)
    out=dict(state=s,wc=wc)
    try:
        k=dict(snum=137,wc=wc,rselected=M,cselected=M,rtime='Previous',ctime='Current')
        d=get(**k)
        E=d['estimates']
        out['gain']=sum(e['ESTIMATE'] for e in E if code(e['GRP1']) in NF and code(e['GRP2']) in F)
        out['loss']=sum(e['ESTIMATE'] for e in E if code(e['GRP1']) in F and code(e['GRP2']) in NF)
        out['evalgrp']=str(d['metadata'].get('evalGrps'))
        import re; out['evalid']=';'.join(re.findall(r'pop_stratum.evalid=(\d+)',d['metadata']['sql']))
        for nm,flt in (('loss','cond.cond_status_cd<>1'),('gain','pcond.cond_status_cd<>1')):
            try:
                dd=get(strFilter=flt,**k); t=dd['totals'][0]; out[nm+'_f']=t['ESTIMATE']; out[nm+'_se']=t['SE']
            except Exception as e: out['err_'+nm]=str(e)[:80]
    except Exception as e: out['error']=str(e)[:100]
    return out
rows=list(info.itertuples())
with ThreadPoolExecutor(5) as ex: out=list(ex.map(one,rows))
pd.DataFrame(out).to_csv('my_ev.csv',index=False)
# forest area (current) for Wyoming
for s,y in (('WY',2023),('CO',2023),('MT',2022),('TX',2023)):
    try:
        d=get(snum=2,wc=fips[s]*10000+y,rselected=M,cselected='None'); t=d['totals'][0]; print('area',s,y,t['ESTIMATE'],t['SE_PERCENT'],d['metadata'].get('evalGrps'))
    except Exception as e: print('area',s,y,e)
print('DONE')
