import urllib.request,urllib.parse,json
def get(**k):
    q=urllib.parse.urlencode(dict(outputFormat='NJSON',**k))
    return json.loads(urllib.request.urlopen('https://apps.fs.usda.gov/fiadb-api/fullreport?'+q,timeout=70).read())
d=get(snum=137,wc=482023,rselected='Land Use - Major',cselected='Land Use - Major',rtime='Previous',ctime='Current')
print(d.keys()); print(d.get('metadata')); 
for e in d['estimates'][:20]: print(e)
for k in d:
    if k not in('estimates','metadata'): print(k,str(d[k])[:600])
