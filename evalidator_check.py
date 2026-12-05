# Independent check of netchange.R against FIADB-API (EVALIDator) snum 136/137, public data
import urllib.request, urllib.parse, json, csv, time
from concurrent.futures import ThreadPoolExecutor
fips=dict(AL=1,AZ=4,AR=5,CA=6,CO=8,CT=9,DE=10,FL=12,GA=13,ID=16,IL=17,IN=18,IA=19,KS=20,KY=21,LA=22,ME=23,MD=24,MA=25,MI=26,MN=27,MS=28,MO=29,MT=30,NE=31,NV=32,NH=33,NJ=34,NM=35,NY=36,NC=37,ND=38,OH=39,OK=40,OR=41,PA=42,RI=44,SC=45,SD=46,TN=47,TX=48,UT=49,VT=50,VA=51,WA=53,WV=54,WI=55)
def get(snum,wc):
    q=urllib.parse.urlencode(dict(snum=snum,wc=wc,rselected='Land Use - Major',cselected='None',outputFormat='NJSON'))
    for i in range(3):
        try: return json.loads(urllib.request.urlopen('https://apps.fs.usda.gov/fiadb-api/fullreport?'+q,timeout=120).read())['estimates']
        except Exception as e: err=e; time.sleep(5)
    raise err
def one(r):
    s=r['state']; wc=fips[s]*10000+int(r['end'])
    try:
        both,either=get(136,wc),get(137,wc)
        isf=lambda g: any(k in g for k in ('Timberland','Reserved','Other forest'))
        loss=sum(e['ESTIMATE'] for e in either if not isf(e['GRP1']))
        gain=sum(e['ESTIMATE'] for e in either if isf(e['GRP1']))-sum(e['ESTIMATE'] for e in both if isf(e['GRP1']))
        return [s,wc,gain,loss,gain-loss,float(r['gain']),float(r['loss']),float(r['net']),'']
    except Exception as e: return [s,wc,'','','',r['gain'],r['loss'],r['net'],str(e)[:80]]
rows=list(csv.DictReader(open('netchange_state.csv')))
with ThreadPoolExecutor(4) as ex: out=list(ex.map(one,rows))
w=csv.writer(open('evalidator_check.csv','w')); w.writerow('state wc ev_gain ev_loss ev_net our_gain our_loss our_net error'.split()); w.writerows(out)
ok=[o for o in out if o[8]=='']
print('states ok',len(ok),'failed',[(o[0],o[8]) for o in out if o[8]])
for k,i,j in (('gain',2,5),('loss',3,6),('net',4,7)):
    d=max(ok,key=lambda o:abs(o[i]-o[j])); print(k,'ev',round(sum(o[i] for o in ok)),'ours',round(sum(o[j] for o in ok)),'max abs state diff',d[0],round(d[i]-d[j]))
print('DONE')
