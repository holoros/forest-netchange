# Check destination and source land uses against FIADB-API (EVALIDator), attribute 137, public data
import urllib.request, urllib.parse, json, csv, time, sys
from concurrent.futures import ThreadPoolExecutor
fips=dict(AL=1,AZ=4,AR=5,CA=6,CO=8,CT=9,DE=10,FL=12,GA=13,ID=16,IL=17,IN=18,IA=19,KS=20,KY=21,LA=22,ME=23,MD=24,MA=25,MI=26,MN=27,MS=28,MO=29,MT=30,NE=31,NV=32,NH=33,NJ=34,NM=35,NY=36,NC=37,ND=38,OH=39,OK=40,OR=41,PA=42,RI=44,SC=45,SD=46,TN=47,TX=48,UT=49,VT=50,VA=51,WA=53,WV=54,WI=55)
P='Present nonforest code remeasurement plots'; M='Land Use - Major'
def get(wc,**k):
    q=urllib.parse.urlencode(dict(snum=137,wc=wc,outputFormat='NJSON',**k))
    for i in range(3):
        try: return json.loads(urllib.request.urlopen('https://apps.fs.usda.gov/fiadb-api/fullreport?'+q,timeout=150).read())['estimates']
        except Exception as e: err=e; time.sleep(5)
    raise err
def one(r):
    s=r['state']; wc=fips[s]*10000+int(r['end'])
    try:
        out=[]
        for kind,k in (('loss_to',dict(rselected=P,rtime='Current',cselected=M,ctime='Previous')),('gain_from',dict(rselected=P,rtime='Previous',cselected=M,ctime='Current'))):
            for e in get(wc,**k):
                if any(x in e['GRP2'] for x in ('Timberland','Reserved','Other forest')): out.append([s,kind,e['GRP1'],e['ESTIMATE']])
        return out,None
    except Exception as e: return [],(s,str(e)[:100])
rows=list(csv.DictReader(open('netchange_state.csv')))
if len(sys.argv)>1: rows=[r for r in rows if r['state']==sys.argv[1]]
with ThreadPoolExecutor(4) as ex: res=list(ex.map(one,rows))
out=[x for a,_ in res for x in a]
w=csv.writer(open('evalidator_source.csv','w')); w.writerow(['state','kind','group','acres_per_yr']); w.writerows(out)
print('states',len(rows),'failed',[f for _,f in res if f])
if len(sys.argv)>1:
    for x in out: print(x)
