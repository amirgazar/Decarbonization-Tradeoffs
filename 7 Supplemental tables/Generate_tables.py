"""We generate Tables G1 to G7 from the dispatch, cost and ecological runs."""
from pathlib import Path
import csv, math, sys, hashlib, json, calendar
from tempfile import TemporaryDirectory
from struct import pack
import pandas as pd
import numpy as np

# 1. We match the results to the dispatch manifest and use the same cost run for all rates.
destination = Path(__file__).resolve().parent
work = TemporaryDirectory(dir=destination)
A = Path(work.name)
F = Path(sys.argv[1]).resolve()
G = F / "Costs"
final = F / "Final"
meta = json.loads((G/"Run.json").read_text())
manifest = hashlib.sha256((final/"Final_checksums.txt").read_bytes()).hexdigest()
ecology = json.loads((F/"Ecology/inputs.json").read_text())
if ecology["input_sha256"]["Final_checksums.txt"] != manifest:
    raise ValueError("The ecological and dispatch runs differ")
if meta["dispatch_manifest_sha256"] != manifest:
    raise ValueError("The cost and dispatch runs differ")
if "cost_run" not in meta:
    raise ValueError("Run the local costs step to link the county and regional cost files")
R = F.parents[1] / "Cost runs" / meta["cost_run"]
if not (R/"COMPLETE.txt").is_file():
    raise ValueError(f"Missing completed cost run {R}")
for name in ("Detailed_costs.csv","Cost_summary.csv"):
    if hashlib.sha256((G/name).read_bytes()).hexdigest()!=meta["outputs_sha256"][name]:
        raise ValueError(f"Cost file changed: {name}")
names = {1: 'Table G1 - Monetized costs.csv', 2: 'Table G2 - B1 benchmark.csv', 3: 'Table G3 - Air pollution damages by source county.csv', 4: 'Table G4 - Ecological impacts.csv', 5: 'Table G5 - Supply surplus and unmet demand.csv', 6: 'Table G6 - Paired cost comparisons with B1.csv', 7: 'Table G7 - Sampled weather years.csv'}
def write(table,header,rows):
    with (A/names[table]).open("w",encoding="utf-8",newline="") as fh:
        w=csv.writer(fh,lineterminator="\n")
        w.writerow(header)
        w.writerows(rows)

# 2. We calculate cost distributions and pair each simulation with B1.
load=lambda f:pd.read_csv(f, float_precision='round_trip')
def check(x,y):
    np.testing.assert_allclose(x,y,atol=2e-8,rtol=1e-12)
def num(x):
    if not np.isfinite(x): raise ValueError(x)
    return f'{x:.10f}'.rstrip('0').rstrip('.') if abs(x)>5e-11 else '0'
cases=['A','B1','B2','B3(1)','B3(2)','C1','C2','C3','D']
rates=[1.5,2,2.5]
u=load(G/'Detailed_costs.csv')
u['rate']=u.Discount_rate.str.rstrip('%').astype(float)
assert not u.isna().any().any()
u=u.set_index(['rate','Pathway','Simulation']).sort_index()
assert u.index.equals(pd.MultiIndex.from_product([rates,cases,range(1,1001)],names=u.index.names))
assert (u.CAN_VOM==0).all()
assert (u.loc[(slice(None),'B3(2)'),['QC_contract','QC_spot']]==0).all().all()
u['Imports']=u[['QC_contract','QC_spot','NYISO_spot','NBSO_spot']].sum(axis=1)
u['Direct']=u[['CAPEX','FOM','VOM','Fuel','Imports','CAN_CAPEX','CAN_FOM','CAN_VOM']].sum(axis=1)
u['Climate']=u.GHG+u.CAN_CH4
u['Damages']=u.Climate+u.Air_emissions
u['Direct_plus_damages']=u.Direct+u.Damages
check(u.Direct_plus_damages+u.Unmet_demand,u.Total)
base=load(R/'Total_cost_summary.csv').set_index(['Rate','Pathway'])
paired=load(R/'Paired_B1_summary.csv').set_index(['Rate','Pathway'])
totals=load(G/'Cost_summary.csv').set_index(['Discount_rate','Pathway'])
rows1=[]; rows6=[]
direct=['CAPEX','FOM','VOM','Fuel','QC_contract','QC_spot','NYISO_spot','NBSO_spot','CAN_CAPEX','CAN_FOM']
metrics=direct+['GHG','CAN_CH4','Air_emissions','Unmet_demand','Imports','Direct','Total']
labels=[['Direct cost', 'Capital investment'], ['Direct cost', 'Fixed operation and maintenance'], ['Direct cost', 'Variable operation and maintenance'], ['Direct cost', 'Fuel'], ['Direct cost', 'Québec contract imports'], ['Direct cost', 'Québec spot imports'], ['Direct cost', 'New York spot imports'], ['Direct cost', 'New Brunswick spot imports'], ['Direct cost', 'Canadian hydropower capital investment'], ['Direct cost', 'Canadian hydropower operation and maintenance'], ['Damage', 'Greenhouse gas damages'], ['Damage', 'Canadian reservoir methane damages'], ['Damage', 'Air pollution damages'], ['Penalty', 'Unmet demand penalty'], ['Subtotal', 'Electricity purchases'], ['Subtotal', 'Direct costs'], ['Total', 'Total costs']]
for r in rates:
    g=u.loc[r]
    h=load(R/f'discount_{r/100:g}'/'Totals'/'All_Costs_per_Simulation.csv').set_index(['Pathway','Simulation']).sort_index()
    assert g.index.equals(h.index)
    for field in ['CAPEX','FOM','VOM','Fuel','CAN_CAPEX','CAN_FOM','CAN_VOM','GHG','CAN_CH4','Air_emissions','Unmet_demand']:
        check(g[field],h[field+'_mean_bUSD'])
    check(g.Imports,h.Imports_mean_bUSD+h.CAN_Imports_adj_mean_bUSD)
    check(g.Total,h.Total_Costs_mean_bUSD);check(g.Minus_B1,h.B1_Diff_mean_bUSD)
    if r==2:
        figs=load(R/'Figure inputs'/'Cost_components.csv').set_index(['Pathway','Simulation']).sort_index()
        assert figs.index.equals(g.index)
        check(figs.sum(axis=1),g.Total)
        check(figs.Imports_QC,g.QC_contract+g.QC_spot)
        check(figs.Imports_NBSO,g.NBSO_spot);check(figs.Imports_NYISO,g.NYISO_spot)
    b=g.loc['B1']
    for p in cases:
        s=g.loc[p]
        for f,(kind,display) in zip(metrics,labels):
            x=s[f].to_numpy()
            rows1.append([num(r),p,kind,display,len(x),num(x.mean()),num(np.quantile(x,.05)),num(np.quantile(x,.95)),num(x.std(ddof=1))])
        est=base.loc[(r/100,p)]
        check([s.Total.mean(),s.Total.std(),s.Total.quantile(.05),s.Total.quantile(.95)],[est.Mean,est.SD,est.P05,est.P95])
        check(s.Direct.mean(),totals.loc[(f'{r:g}%',p),'Direct'])
        if p=='B1':continue
        diff=s.select_dtypes('number')-b.select_dtypes('number')
        check(diff.Total,s.Minus_B1)
        data=[diff[f].mean() for f in ['Direct','Climate','Air_emissions','Damages','Unmet_demand','Total']]
        counts=[int((diff[f]<0).sum()) for f in ['Direct','Direct_plus_damages','Total']]
        independent=math.hypot(s.Total.std(),b.Total.std())
        sd=diff.Total.std()
        target=paired.loc[(r/100,p)]
        check([diff.Total.mean(),sd,diff.Total.quantile(.05),diff.Total.quantile(.95),independent,counts[-1]],[target.Mean,target.SD,target.P05,target.P95,target.Independent_SD,target.Lower_than_B1])
        rows6.append([num(r),p,'B1',len(s),*map(num,data),*counts,num(diff.Total.quantile(.05)),num(diff.Total.quantile(.95)),num(sd),num(independent),num(100*(1-sd/independent))])
write(1,['Discount_rate_pct', 'Cost_case', 'Row_type', 'Item', 'Simulations', 'Mean_billion_USD_2024', 'P05_billion_USD_2024', 'P95_billion_USD_2024', 'SD_billion_USD_2024'],rows1)
write(6,['Discount_rate_pct', 'Cost_case', 'Reference', 'Paired_simulations', 'Mean_direct_difference_bn_USD_2024', 'Mean_GHG_difference_bn_USD_2024', 'Mean_air_difference_bn_USD_2024', 'Mean_combined_damages_difference_bn_USD_2024', 'Mean_unmet_penalty_difference_bn_USD_2024', 'Mean_total_difference_bn_USD_2024', 'Lower_direct_count', 'Lower_direct_plus_damages_count', 'Lower_total_count', 'P05_total_difference_bn_USD_2024', 'P95_total_difference_bn_USD_2024', 'Paired_SD_bn_USD_2024', 'SD_without_covariance_bn_USD_2024', 'SD_reduction_pct'],rows6)
# 3. We remove excluded costs from the Massachusetts Roadmap estimate and discount 26 annual payments.
b=u.loc[(2,'B1')]
benchmark=(23.90-4.21-5.06-.79)*1.23375*sum(1.02**(-i) for i in range(1,27))
values=[b[k].mean() for k in ['CAPEX','FOM','VOM','Fuel','Imports','Direct']]
values += [benchmark,b.Direct.mean()-benchmark,100*(b.Direct.mean()/benchmark-1)]
items=[['PHASED B1', 'Capital investment'], ['PHASED B1', 'Fixed operation and maintenance'], ['PHASED B1', 'Variable operation and maintenance'], ['PHASED B1', 'Fuel'], ['PHASED B1', 'Electricity purchases'], ['PHASED B1', 'Direct costs'], ['Massachusetts Roadmap', 'Adjusted All Options benchmark'], ['Comparison', 'B1 direct costs minus benchmark'], ['Comparison', 'Difference relative to benchmark']]
write(2,["Discount_rate_pct","Series","Item","Value","Unit"],
      [[2,*item,num(value),"percent" if i==8 else "billion 2024 USD"] for i,(item,value) in enumerate(zip(items,values))])

# 4. We identify counties from the unit lookup and compare each pathway with A.
lookup=next(G.glob("Unit_county_lookup*.csv"))
look=pd.read_csv(lookup,dtype={"GEOID":str})[["County","State","GEOID"]].drop_duplicates().set_index(["County","State"],verify_integrity=True)
cases=['A','B1','B2','B3','C1','C2','C3','D']
keys=['County','State','Pathway','Simulation']
metric='npv_total_air_emission_USD'
rows=[]
for rate,k in [(1.5,14),(2,15),(2.5,16)]:
    path=R/f'discount_{rate/100}'
    inp=pd.read_csv(path/'Components/County_costs_per_simulation.csv',float_precision='round_trip').set_index(keys,verify_integrity=True)[metric].sort_index()
    assert len(inp)==200000 and set(inp.index.get_level_values('Simulation'))==set(range(1,1001))
    assert np.isfinite(inp).all() and (inp>=0).all()
    if rate==2:
        fig=pd.read_csv(R/'Figure inputs/County_costs_per_simulation.csv',float_precision='round_trip').set_index(keys,verify_integrity=True)[metric].sort_index()
        pd.testing.assert_series_equal(inp,fig,check_exact=True)
    wides=inp.unstack('Simulation')/1e6
    assert wides.shape==(200,1000) and not wides.isna().any().any()
    assert set(wides.index.get_level_values('Pathway'))==set(cases)
    reg=inp.groupby(level=['Pathway','Simulation']).sum()
    sim=pd.read_csv(path/'Components/Air_Emissions_per_simulation.csv').set_index(['Pathway','Simulation'],verify_integrity=True)['NPV'].sort_index()
    allcost=pd.read_csv(path/'Totals/All_Costs_per_Simulation.csv').set_index(['Pathway','Simulation'],verify_integrity=True)['Air_emissions_mean_bUSD'].sort_index()*1e9
    for case in ['B3(1)','B3(2)']:
        assert np.allclose(sim.loc['B3'],allcost.loc[case],rtol=0,atol=0.001)
    act=allcost.drop(index='B3(2)',level=0).rename(index={'B3(1)':'B3'},level=0).sort_index()
    assert len(reg)==8000 and reg.index.equals(sim.index) and reg.index.equals(act.index)
    print(rate,'max abs errors in USD',(reg-sim).abs().max(),(reg-act).abs().max())
    assert (reg-sim).abs().max()<.001 and (reg-act).abs().max()<.001
    county_summary=R/f'Publication tables/County_damages_{rate:g}pct.csv'
    if not county_summary.is_file():
        # We also accept the original numbered files from earlier cost runs.
        county_summary=R/f'Publication tables/Table_S{k}.csv'
    check=pd.read_csv(county_summary).set_index(keys[:3],verify_integrity=True)
    assert check.shape[0]==200
    for (county,state,pathway),g in wides.iterrows():
        fips=look.at[(county,state),'GEOID'].zfill(5)
        v=g.to_numpy();a=wides.loc[(county,state,'A')].to_numpy();delta=v-a
        m=v.mean();l,u=np.quantile(v,[.05,.95]);d=delta.mean();dl,du=np.quantile(delta,[.05,.95])
        assert np.allclose([m,l,u],check.loc[(county,state,pathway),['Mean_mUSD','P05_mUSD','P95_mUSD']],rtol=0,atol=1e-8)
        assert a.mean()>0
        rows.append([rate,pathway,fips,county,state,'million 2024 USD',len(v),m,l,u,d,dl,du,100*d/a.mean()])
out=pd.DataFrame(rows,columns=['Discount_rate_pct', 'Pathway', 'County_FIPS', 'County', 'State', 'Unit', 'Simulations', 'Mean', 'P05', 'P95', 'Mean_difference_from_A', 'P05_difference_from_A', 'P95_difference_from_A', 'Change_in_mean_from_A_pct'])
sort=['Discount_rate_pct','Pathway','County_FIPS']
out=out.sort_values(sort).reset_index(drop=True)
assert len(out)==600 and not out.duplicated(sort).any()
out.to_csv(A/names[3],index=False,float_format=num)

# 5. We report each ecological component and the total across components.
ep=F/'Ecology'
e=pd.read_csv(ep/'trials.csv.gz')
paths=cases
mapping={'Land area':('Land','million ha',{'Solar':'Solar land','Onshore wind':'Wind land','SMRs':'SMR land','New gas':'New gas land','Québec reservoirs':'Reservoir'}),
'Bird and bat mortality':('Mortality','million deaths per year',{'Birds at solar sites':'Solar birds','Birds at onshore wind sites':'Wind birds','Bats at onshore wind sites':'Wind bats'}),
'Daytime population in project buffers':('Unique','million people',{'Solar only':'Solar only','Offshore wind only':'Offshore only','Québec transmission only':'Quebec only','New York transmission only':'NewYork only','Multiple project types':'Multiple types'}),
'Cooling water withdrawals':('Withdrawals','trillion US gallons',{'SMRs':'SMR withdrawals','New gas':'Gas withdrawals'}),
'Cooling water consumption':('Consumption','trillion US gallons',{'SMRs':'SMR consumption','New gas':'Gas consumption'})}
for m,(total,unit,items) in mapping.items():
 assert np.allclose(e[list(items.values())].sum(axis=1),e[total],atol=1e-8,rtol=1e-12),m
rows=[]
for label,(total,unit,items) in mapping.items():
    for p in paths:
        water=unit.startswith("trillion")
        for component,col in [*items.items(),("Total",total)]:
            x=e.loc[e.Pathway==p,col].to_numpy()/(1e12 if water else 1e6)
            assert len(x)==1000 and np.isfinite(x).all()
            rows.append([p,label,component,"2025-2050" if water else "2050",unit,len(x),
                         *map(num,[x.mean(),*np.percentile(x,[5,95]),x.min(),x.max()])])
write(4,['Pathway', 'Measure', 'Component', 'Period', 'Unit', 'Simulations', 'Mean', 'P05', 'P95', 'Minimum', 'Maximum'],rows)

# 6. We sum energy and hours within each period before calculating the distribution.
root=F
m={'Demand':'Demand','Clean generation':'Clean_MWh','Existing fossil generation':'Old_Fossil_Fuels_adj_MWh','New gas generation':'New_Fossil_Fuel_MWh','Imports':'Calibrated_Total_import_net_MWh','Battery charge':'Calibrated_Battery_charge_grid','Battery discharge':'Calibrated_Battery_discharge_grid','Surplus':'Final_Supply_Surplus_MWh','Unmet demand':'Calibrated_Shortage_MWh','Hours with surplus':'Surplus_hours','Hours with unmet demand':'Shortage_hours','Wind and solar above demand and charging':'Wind_solar_excess_MWh','Québec contract imports in surplus hours':'Contracted_imports_in_surplus_hours_MWh'}
more=['Solar_MWh','Offshore_MWh','Onshore_MWh','Calibrated_Long_Term_Imports_HQ_MWh','Calibrated_Spot_Market_Imports_HQ_MWh','Hours_present','Simulation','Pathway','Year','Peak_balance_error']
df=pd.read_csv(root/'Final/Yearly_Results.csv',usecols=more+list(m.values()))
assert len(df)==26*8*1000 and not df.duplicated(['Year','Pathway','Simulation']).any()
assert df.Hours_present.eq(np.where(df.Year%4==0,8784,8760)).all() and df.groupby(['Pathway','Simulation']).Hours_present.sum().eq(227904).all()
assert set(df.Year)==set(range(2025,2051)) and set(df.Pathway)==set(paths) and set(df.Simulation)==set(range(1,1001))
assert df.Peak_balance_error.between(0,.005001).all()
df['HQ']=df.Calibrated_Long_Term_Imports_HQ_MWh+df.Calibrated_Spot_Market_Imports_HQ_MWh
hq=df.pivot(index=['Simulation','Year'],columns='Pathway',values='HQ')
peak=((hq.B3-hq.B1).clip(lower=0)/np.where(hq.index.get_level_values('Year')%4==0,8784,8760)/0.65).groupby('Simulation').max()
ref=pd.read_csv(ep/'B3_hydro_MW.csv').set_index('Simulation')['peak']; assert np.allclose(peak,ref,atol=1e-7,rtol=0)
print('peak MW',peak.mean())
df['Renew']=df.Solar_MWh+df.Onshore_MWh+df.Offshore_MWh
df['Before']=df.Final_Supply_Surplus_MWh+df.Calibrated_Battery_charge_grid
m.update({'Wind and solar generation':'Renew','Surplus before battery charging':'Before'})
rows=[]
for per in ["2025-2050","2025-2040","2041-2050","2040","2050"]:
    years=per.split("-")
    data=df[df.Year.between(int(years[0]),int(years[-1]))].groupby(["Pathway","Simulation"]).sum(numeric_only=True)
    for p in paths:
        d=data.loc[p]
        for label,unit in [['Demand', 'TWh'], ['Clean generation', 'TWh'], ['Existing fossil generation', 'TWh'], ['New gas generation', 'TWh'], ['Imports', 'TWh'], ['Battery charge', 'TWh'], ['Battery discharge', 'TWh'], ['Surplus', 'TWh'], ['Unmet demand', 'TWh'], ['Hours with surplus', 'hours'], ['Hours with unmet demand', 'hours'], ['Wind and solar above demand and charging', 'TWh'], ['Québec contract imports in surplus hours', 'TWh'], ['Wind and solar generation', 'TWh'], ['Surplus before battery charging', 'TWh'], ['Surplus', 'percent of demand'], ['Unmet demand', 'percent of demand']]:
            x=d[m[label]].to_numpy()
            if unit=="TWh": x=x/1e6
            if unit=="percent of demand": x=x/d.Demand.values*100
            rows.append([p,per,label,unit,len(x),*map(num,[x.mean(),*np.percentile(x,[2.5,5,95,97.5])])])
write(5,['Pathway', 'Period', 'Measure', 'Unit', 'Simulations', 'Mean', 'P025', 'P05', 'P95', 'P975'],rows)

# 7. We check the shared weather years against the hourly weather hashes.
f=final
wx=pd.read_csv(f/'Yearly_Results.csv',usecols=['Simulation','Pathway','Year','WeatherYear','Hours_present'])
idx=['Simulation','Year']
assert len(wx)==208000 and not wx.duplicated(idx+['Pathway']).any() and not wx.isna().any().any()
assert set(wx.Pathway)=={'A','B1','B2','B3','C1','C2','C3','D'}
assert set(wx.Simulation)==set(range(1,1001)) and set(wx.Year)==set(range(2025,2051))
assert set(wx.WeatherYear)==set(range(2000,2024))
assert wx.WeatherYear.map(calendar.isleap).equals(wx.Year.map(calendar.isleap))
assert (wx.Hours_present==8760+wx.Year.map(calendar.isleap)*24).all()
assert wx.groupby(idx).WeatherYear.nunique().eq(1).all()
w=wx[wx.Pathway=='B1'].pivot(index='Simulation',columns='Year',values='WeatherYear')
assert w.shape==(1000,26)
audit=pd.read_csv(f/'draw_audit.csv')
assert len(audit)==8000 and audit.groupby('Simulation').Weather.nunique().eq(1).all()
audit=audit[audit.Pathway=='B1'].set_index('Simulation')
# We recover the stored 16-bit little-endian weather-year series in hourly order.
series={year:pack('<h',year)*(8784 if calendar.isleap(year) else 8760) for year in range(2000,2024)}
matched=sum(hashlib.sha256(b''.join(series[y] for y in row)).hexdigest()==audit.at[sim,'Weather'] for sim,row in w.iterrows())
assert matched==1000
w.to_csv(A/names[7])
# 8. We replace the previous tables only after all seven pass their checks.
for name in names.values():
    (A/name).replace(destination/name)
work.cleanup()
print("Generated Tables G1 to G7")
