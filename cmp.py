import csv, re, collections
reg=dict(South="AL AR FL GA KY LA MS NC OK SC TN TX VA",NewEngland="CT ME MA NH RI VT",MidAtlantic="DE MD NJ NY PA WV",NorthCentral="IL IN IA KS MI MN MO NE ND OH SD WI",West="AZ CA CO ID MT NV NM OR UT WA")
rof={s:r for r,v in reg.items() for s in v.split()}
dev=r'Developed|Cultural|Rights-of-way|Recreation|Mining'
ag=r'Agricultural|Cropland|Pasture|Idle farm|Orchard|Christmas|wildlife opening|Windbreak|shelterbelt'
rg=r'Rangeland'
T=collections.Counter(); labs=set()
for r in csv.DictReader(open('evalidator_source.csv')):
    g=r['group']; labs.add(re.sub(r'^`\d+\s+','',g))
    c='dev' if re.search(dev,g) else 'ag' if re.search(ag,g,re.I) else 'range' if re.search(rg,g) else None
    if c:
        for k in (rof[r['state']],'CONUS'): T[(k,r['kind'],c)]+=float(r['acres_per_yr'])
print(sorted(labs))
for k in list(reg)+['CONUS']:
    for c in ('dev','ag','range'):
        l=T[(k,'loss_to',c)]/1e3; g=T[(k,'gain_from',c)]/1e3
        print(f"{k:13s}{c:6s} loss {l:7.1f} gain {g:7.1f} net {g-l:7.1f}")
