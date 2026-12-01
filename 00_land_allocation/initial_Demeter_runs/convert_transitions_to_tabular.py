import numpy as np
import pandas as pd
import glob as glob
import os


folder_path = os.path.join(os.path.dirname(os.path.abspath(__file__)), "lnd_area_proj_00_BAU_2026-10-26_09h48m43s", "transition_tabular")

csv_files = glob.glob(os.path.join(folder_path, '*.dat'))
#csv_files = [f for f in csv_files if "_1961_" not in os.path.basename(f)]

import numpy as np
import pandas as pd


dtype = np.dtype([('lat',np.float32),
        ('lon',np.float32),
    ('region_id', np.int32),
    ('metric_id', np.int32),
    ('sqkm_change', np.float32),
    ('sce', 'S32'),
    ('year', np.int32),
    ('from_v', 'S32'),
    ('to_v', 'S32')
])



i=csv_files[0]
for i in csv_files:
    arr_loaded = np.fromfile(
    i,
    dtype=dtype)
    df = pd.DataFrame(arr_loaded)



# Decode strings
    df['sce'] = df['sce'].str.decode('utf-8')
    df['from_v'] = df['from_v'].str.decode('utf-8')
    df['to_v'] = df['to_v'].str.decode('utf-8')
    df['transition'] = df['from_v'] + " to " + df['to_v']
    print(df.head())
    print(df['transition'].unique())
    sce = df['sce'][0]
    year = df['year'][0].astype("int")

#land_types = ["cropland", "urban", "pasture"]

#df = df[
#    df["from_v"].isin(land_types) |
#    df["to_v"].isin(land_types)
#

    index_cols = ['lat', 'lon']



    df_spread = (
    df.pivot_table(
        index=index_cols,
        columns='transition',
        values='sqkm_change',
        aggfunc='sum',
        fill_value=0
    )
    )

    df_spread.reset_index(inplace=True)

    df_spread = df_spread.rename(columns={
    'lat': 'latitude',
    'lon': 'longitude'
    })
    df_spread['latitude']=df_spread['latitude'].round(3)
    df_spread['longitude'] = df_spread['longitude'].round(3)