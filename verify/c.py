import os
import pandas as pd
D=os.environ['FIA_DIR']
tot=None
for s in ['WV','KY','PA','CA','GA','FL','MN','TX','ME','CO']:
    a=pd.read_csv(f'{D}/{s}_COND.csv',usecols=['PRESNFCD'],low_memory=False).PRESNFCD.value_counts()
    tot=a if tot is None else tot.add(a,fill_value=0)
print(tot.sort_index().astype(int).to_dict())
