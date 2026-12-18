"""We plot supply, demand and battery operation in B1 from January 20 to midnight on January 28, 2050."""
from pathlib import Path
import argparse
import json

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Patch
from matplotlib.lines import Line2D
import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
DATA = Path(__file__).resolve().parent

# 1. We check annual results for B1 simulation 1 and verify hourly battery operation.
def load(results):
    final=results/'Final'
    run=json.loads((final/'run.json').read_text())
    if run["run"]!="dispatch_0001_1000_05" or run["retirement_timing"]!="end_of_year_BC":
        raise ValueError("Figure 4 requires the year-end run.")
    check=pd.read_csv(DATA/'Figure4_annual_checks.csv')
    years=range(2025,2051)
    ref=check.pivot(index='Year',columns='Field',values='Hourly_sum_or_statistic')
    if not ref.index.equals(pd.Index(years)) or ref.shape!=(26,26):
        raise ValueError("Incomplete B1 checks.")
    arc=pd.read_csv(final/'Yearly_Results.csv',usecols=['Simulation','Year','Pathway']+list(ref.columns))
    arc=arc[(arc.Simulation==1)&(arc.Pathway=='B1')].set_index('Year').sort_index()
    np.testing.assert_array_equal(arc.index,ref.index)
    np.testing.assert_allclose(arc[ref.columns],ref,rtol=0,atol=1e-4)
    d=pd.read_csv(DATA/'Figure4.csv')
    clock=pd.to_datetime(d.Date)+pd.to_timedelta(d.Hour-1,unit='h')
    assert (d.Simulation==1).all() and (d.Pathway=='B1').all()
    assert (d.WeatherYear==arc.at[2050,'WeatherYear']).all()
    assert pd.DatetimeIndex(clock).equals(pd.date_range('2050-01-17',periods=336,freq='h'))
    c=d.Calibrated_Battery_charge_grid
    b=d.Calibrated_Battery_discharge_grid
    soc=d.Calibrated_Storage_status
    np.testing.assert_allclose(soc.diff().iloc[1:],(c*np.sqrt(.85)-b/np.sqrt(.85)).iloc[1:],atol=1e-6,rtol=0)
    np.testing.assert_allclose(d.SOC_pct,100*soc/(8*d.Storage_MW),atol=1e-6,rtol=0)
    assert (d.SOC_pct.between(0,100.000001)).all() and ((c*b)==0).all()
    return d.iloc[72:264].copy()

# 2. We convert each hour's energy in MWh to TWh by dividing by 1,000,000.
def draw(d):
    def power(*cols):
        return d[list(cols)].sum(axis=1).to_numpy(dtype=float)/1000000
    stack=[
        ('Existing fossil fuels','#D9BCA9',power('Old_Fossil_Fuels_adj_MWh')),
        ('Large nuclear','#C27BA0',power('Nuclear_MWh')),
        ('Hydropower','#9EB1D4',power('Hydro_MWh')),
        ('Biomass','#A2D9B1',power('Biomass_MWh')),
        ('Imports from Hydro-Québec','#D1B1D6',power('Calibrated_Long_Term_Imports_HQ_MWh','Calibrated_Spot_Market_Imports_HQ_MWh')),
        ('Imports from NYISO','#F4B6C2',power('Calibrated_Import_NYISO_MWh')),
        ('Imports from NBSO','#F2A2B0',power('Calibrated_Import_NBSO_MWh')),
        ('Onshore wind','#B4D6E3',power('Onshore_MWh')),
        ('Offshore wind','#A9CAD6',power('Offshore_MWh')),
        ('Solar','#FBE7A1',power('Solar_MWh')),
        ('Battery discharge','#FD4848',power('Calibrated_Battery_discharge_grid'))]
    assert (d.New_Fossil_Fuel_MWh==0).all() and (d.SMR_MWh==0).all()
    y=np.array([v for _,_,v in stack])
    top=y.sum(axis=0)
    dem=power('Demand')
    short=power('Calibrated_Shortage_MWh')
    charge=power('Calibrated_Battery_charge_grid')
    excess=power('Final_Supply_Surplus_MWh')
    np.testing.assert_allclose(top+short,dem+charge+excess,atol=.000000005001,rtol=0)
    assert min(short)>=0
    assert len(d) == 192
    plt.rcParams.update({'font.family':'DejaVu Sans','font.size':11.5,'svg.fonttype':'none','svg.hashsalt':'Figure4',
                         'axes.spines.top':False,'axes.spines.right':False,'axes.linewidth':1})
    fig,(ax,low)=plt.subplots(2,1,figsize=(12,12),sharex=True,
                             gridspec_kw={'height_ratios':[6,1],'hspace':0})
    fig.subplots_adjust(left=.09,right=.975,bottom=.11,top=.976)
    # 3. We center each hourly average on its interval and mark each midnight on the time axis.
    x=np.r_[0,np.arange(192)+.5,192]
    def extend(v):
        return np.r_[v[0],v,v[-1]]
    ax.stackplot(x,*[extend(v) for v in y],colors=[c for _,c,_ in stack],lw=0)
    ax.fill_between(x,extend(top),extend(top+short),fc="black",ec="white",hatch="////",lw=0)
    ax.fill_between(x,0,-extend(charge),fc='#46A94C',lw=0)
    ax.fill_between(x,extend(top-excess),extend(top),facecolor='#aeb6b9',edgecolor='white',
                    hatch='////',lw=0)
    ax.plot(x,extend(dem),'k',lw=1.8,zorder=6)
    ax.axhline(0,lw=.75,color='black')
    ax.set(xlim=(0,192),ylim=(-max(.024,charge.max()+.002),max(.10,top.max()+.002)),yticks=np.arange(-.02,.101,.02))
    ax.set_ylabel('Generation (TWh)',fontweight='bold',fontsize=16)
    ax.spines['bottom'].set_visible(False)
    ax.tick_params(axis='x',bottom=False)
    ax.tick_params(axis='y',labelsize=12)
    handles=[Patch(fc=c,label=name) for name,c,_ in stack[-2::-1]]
    handles.extend([Patch(fc='#aeb6b9',ec='white',hatch='////',label='Surplus after charging'),
                    Line2D([],[],lw=2.2,color='k',label='Demand'),
                    Patch(fc='#fd4848',label='Battery discharge'),Patch(fc='#46A94C',label='Battery charge')])
    handles.append(Patch(fc="black",ec="white",hatch="////",label="Unmet demand"))
    legend = plt.figure(figsize=(4,7))
    legend.legend(handles=handles,loc="center",ncol=1,frameon=False,fontsize=14)
    legend.savefig(DATA/"Figure 4 Legend.svg", metadata={"Date":None})
    plt.close(legend)
    # 4. We use the first hour's energy balance to find the initial state of charge.
    end=d.SOC_pct.to_numpy()
    start=end[0]-100*(charge[0]*np.sqrt(.85)-y[-1,0]/np.sqrt(.85))*1000000/(8*d.Storage_MW.iloc[0])
    xx=np.arange(193)
    low.fill_between(xx,0,np.r_[start,end],fc='#e4f9fb',ec='#73cfd7',lw=.9,hatch='///')
    low.plot(xx,np.r_[start,end],lw=1.05,color='#37a8b3')
    low.axhline(100,ls='--',lw=1,color='black',clip_on=False)
    low.set(ylim=(0,100),yticks=[0,50,100],xticks=np.arange(0,193,24))
    low.set_xticklabels([f'2050-01-{day}' for day in range(20,29)],fontsize=11)
    low.set_xlabel('Time',fontsize=16,fontweight='bold',labelpad=9)
    low.set_ylabel('SOC (%)',fontsize=16,fontweight='bold')
    fig.savefig(DATA/'Figure 4.svg', facecolor='white', metadata={'Date':None})
    plt.close(fig)

if __name__=='__main__':
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--results',type=Path,default=ROOT.parents[1]/'Results/PHASED/Full_1000_05')
    draw(load(parser.parse_args().results))
