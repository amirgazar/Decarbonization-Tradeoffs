"""1. We average costs at a 2% discount rate for the two B3 hydropower cases in Figure S1."""
import argparse
import csv
from pathlib import Path

HERE = Path(__file__).resolve().parent


def hydropower_data(results):
    with (results/'Costs/Detailed_costs.csv').open() as f:
        detail=[r for r in csv.DictReader(f) if r['Discount_rate']=='2%' and r['Pathway'].startswith('B3(')]
    totals=[]
    with (HERE/'FigureS1.csv').open('w',newline='') as f:
        writer=csv.writer(f)
        cols=['QC_contract','QC_spot','CAN_CAPEX','CAN_FOM','CAN_VOM','CAN_CH4','Total']
        writer.writerow(['Pathway','Simulations','Discount_rate']+[n+'_billion_USD2024' for n in cols])
        for path in ('B3(1)','B3(2)'):
            case=[r for r in detail if r['Pathway']==path]
            if len(case) != 1000:
                raise ValueError(f"Expected 1,000 simulations for {path}")
            means=[sum(float(r[k]) for r in case)/len(case) for k in cols]
            writer.writerow([path,len(case),'2%']+means)
            totals.append(f"{path} averages {means[-1]:.2f} billion 2024 USD.")
    # 2. We keep the accounting diagram fixed and describe the calculated means.
    template=(HERE/'FigureS1.svg.in').read_text(encoding='utf-8')
    description="At a 2% discount rate, " + " ".join(totals)
    (HERE/'FigureS1.svg').write_text(template.replace('@TOTALS@',description),encoding='utf-8')


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--results", type=Path, required=True)
    hydropower_data(parser.parse_args().results)
