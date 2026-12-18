"""We plot costs by component and compare each expansion case with B1 in paired simulations."""
from pathlib import Path
import argparse
import hashlib
import json
import shutil

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

ORDER = ['A', 'B1', 'B2', 'B3(1)', 'B3(2)', 'C1', 'C2', 'C3', 'D']
KEYS = ['CAPEX', 'FOM', 'VOM', 'Imports', 'Fuel', 'GHG', 'Air_emissions', 'Unmet_demand']
LABELS = ['CAPEX', 'Fixed O&M', 'Variable O&M', 'Imports', 'Fuel', 'GHG emissions',
          'Air emissions', 'Unmet demand']
COLORS = ['#001f3f', '#003f5f', '#005f7f', '#007f9f', '#309fbf', 'green', 'black', 'red']
FORMATS = ('pdf', 'png', 'svg')
STYLE = {'font.family': 'DejaVu Sans', 'font.size': 12,
         'axes.spines.top': False, 'axes.spines.right': False,
         'svg.fonttype': 'none', 'svg.hashsalt': 'Figure5', 'pdf.fonttype': 42}

PILOT = 'dispatch_v3_overnight_0001_0010_annual_05'
RUN = 'dispatch_0001_1000_05'


def read_costs(folder, pilot=False):
    # 1. We check that the cost and dispatch records use the same run and retirement timing.
    run, count, timing = ((PILOT, 10, 'start_of_year_BC') if pilot else (RUN, 1000, 'end_of_year_BC'))
    meta = json.loads((folder / 'Run.json').read_text())
    final = folder.parent / 'Final'
    summary = final / 'Final_checksums.txt'
    config = final / 'run.json'
    conf = json.loads(config.read_text())
    if (conf['run'] != run or (conf['first'], conf['last']) != (1, count) or
            conf['retirement_timing'] != timing or conf['gas_priority'] != 'before_spot' or
            conf['reconciliation'] != 'single_forward' or meta['dispatch'] != run or
            meta['simulations'] != count or meta['retirement_timing'] != timing or
            meta['years'] != [2025, 2050]):
        raise ValueError(f'Expected {run} with {timing}. Use --pilot only for the saved 10-run pilot.')
    run_line = hashlib.sha256(config.read_bytes()).hexdigest() + '  run.json'
    if (run_line not in summary.read_text().splitlines() or
            meta['dispatch_manifest_sha256'] != hashlib.sha256(summary.read_bytes()).hexdigest()):
        raise ValueError('The R costs and dispatch summaries must come from the same run.')

    # 2. We verify file checksums and require one row per simulation and cost case.
    for file in ['Costs_by_simulation.csv', 'Component_means.csv']:
        digest = hashlib.sha256((folder / file).read_bytes()).hexdigest()
        if digest != meta['outputs_sha256'][file]:
            raise ValueError(f'Checksum mismatch for {file}')
    costs = pd.read_csv(folder / 'Costs_by_simulation.csv')
    expected = pd.MultiIndex.from_product([range(1, count + 1), ORDER], names=['Simulation', 'Pathway'])
    costs = costs.set_index(['Simulation', 'Pathway'], verify_integrity=True).sort_index()
    if not costs.index.equals(expected) or not np.isfinite(costs.values).all():
        raise ValueError('Incomplete or nonfinite cost table')
    np.testing.assert_allclose(costs[KEYS].sum(axis=1), costs.Total, rtol=0, atol=1e-9)
    means = costs.groupby(level='Pathway').mean().reindex(ORDER)
    reference = pd.read_csv(folder / 'Component_means.csv').set_index('Pathway').loc[ORDER]
    np.testing.assert_allclose(means[KEYS + ['Total']], reference[KEYS + ['Total']], rtol=0, atol=1e-9)
    # 3. We subtract the B1 total within each simulation before calculating percentiles.
    totals = costs.Total.unstack('Pathway')
    paired = totals.sub(totals.B1, axis=0)
    np.testing.assert_allclose(paired.mean(), means.Total - means.at['B1', 'Total'], rtol=0, atol=1e-9)
    stats = means.copy()
    for label, values in [('Cost', totals), ('Minus_B1', paired)]:
        stats[label + '_mean'] = values.mean()
        for q in [5, 25, 50, 75, 95]:
            stats[f'{label}_P{q:02d}'] = values.quantile(q/100, interpolation='linear')
    return stats.drop(columns='Cost_mean'), paired


def draw(stats, paired, folder, pilot=False):
    # 4. We stack the mean costs of the eight components for each case.
    # The component totals already include Canadian hydropower costs for B3(2).
    if stats[KEYS].min().min() < 0:
        raise ValueError('Negative cost component')
    with plt.rc_context(STYLE):
        figure, (left, right) = plt.subplots(1, 2, figsize=(11.2, 7.0),
                                             gridspec_kw={'width_ratios': [1.05, 1]})
        positions = np.arange(len(ORDER))
        bottom = np.zeros(len(ORDER))
        for key, label, color in zip(KEYS, LABELS, COLORS):
            values = stats.loc[ORDER, key].to_numpy()
            left.bar(positions, values, bottom=bottom, label=label, color=color,
                     edgecolor='white', linewidth=.25)
            bottom += values
        np.testing.assert_allclose(bottom, stats.loc[ORDER, 'Total'], rtol=0, atol=1e-9)

        # 5. We show the 5th to 95th percentiles of total cost and label each whisker with the mean total cost.
        for i, pathway in enumerate(ORDER):
            row = stats.loc[pathway]
            low, high = row.Cost_P05, row.Cost_P95
            left.vlines(i, low, high, color='black', linewidth=1)
            left.hlines([low, high], i-.12, i+.12, color='black', linewidth=1)
            left.annotate(f'{row.Total:.2f}', (i, high), xytext=(0, 5),
                          textcoords='offset points', ha='center', va='bottom', rotation=0, fontsize=7.5)
        left.set(xticks=positions, xticklabels=ORDER, ylabel='Net present value (billion 2024 USD)',
                 ylim=(0, stats.Cost_P95.max()*1.12))
        left.tick_params(axis='x', rotation=35)
        left.set_title('(a) Total costs', loc='left', fontweight='bold')
        left.grid(axis='y', alpha=.18)
        left.set_axisbelow(True)

        # 6. We plot paired cost differences for the seven expansion cases relative to B1.
        comparisons = ORDER[2:]
        intervals = []
        for name in comparisons:
            low, q1, median, q3, high = (stats.at[name, f'Minus_B1_P{q:02d}']
                                         for q in (5, 25, 50, 75, 95))
            values = paired[name].to_numpy()
            intervals.append(dict(whislo=low, q1=q1, med=median, q3=q3, whishi=high,
                                  fliers=values[(values < low) | (values > high)]))
        boxes = right.bxp(intervals, positions=range(len(comparisons)), orientation='horizontal',
                          widths=.55, patch_artist=True,
                          medianprops={'color': 'black', 'linewidth': 1.3},
                          flierprops={'marker': '.', 'markersize': 2, 'alpha': .3,
                                      'markeredgecolor': '#777777'})
        for i, box in enumerate(boxes['boxes']):
            box.set_facecolor(plt.get_cmap('tab10')(i))
            box.set_alpha(.75)
        low = min(0, paired[comparisons].min().min())
        high = max(0, paired[comparisons].max().max())
        span = max(high-low, 1)
        right.axvline(0, color='gray', linestyle='--', linewidth=1)
        right.set(yticks=range(len(comparisons)), yticklabels=comparisons,
                  xlim=(low-.06*span, high+.06*span), xlabel='Pathway minus B1 (billion 2024 USD)')
        right.invert_yaxis()
        right.grid(axis='x', alpha=.15)
        right.set_title('(b) Paired cost differences', loc='left', fontweight='bold')
        # 7. We arrange the legend so each row reads from left to right in stack order.
        handles, labels = left.get_legend_handles_labels()
        order = [i for column in range(4) for i in (column, column + 4)]
        figure.legend([handles[i] for i in order], [labels[i] for i in order], loc='lower center', ncol=4, frameon=False,
                      bbox_to_anchor=(.5, .06), fontsize=11)
        if pilot:
            figure.text(.5, .014, f'{len(paired):,} pilot simulations', ha='center', fontsize=11)
        figure.subplots_adjust(bottom=.26, wspace=.38, top=.92)
        metadata = {'pdf': {'CreationDate': None}, 'svg': {'Date': None}, 'png': {}}
        for ext in FORMATS:
            figure.savefig(folder / f'Figure5.{ext}', dpi=300, bbox_inches='tight',
                           facecolor='white', metadata=metadata[ext])
        plt.close(figure)


def publish(root):
    # 8. We save the chart, summary, paired differences and cost draws at a 2% discount rate.
    data = Path(__file__).resolve().parent
    shutil.copyfile(root / 'Figure5.svg', data / 'Figure5.svg')
    shutil.copyfile(root / 'Total_costs/Figure5_summary.csv', data / 'Figure5.csv')
    shutil.copyfile(root / 'Total_costs/Figure5_paired_differences.csv',
                    data / 'Figure5_paired_differences.csv')
    shutil.copyfile(root / 'Costs/Costs_by_simulation.csv', data / 'Figure5_draws.csv')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--results', type=Path, help='Directory containing Final and Costs')
    parser.add_argument('--pilot', action='store_true', help='Plot the saved 10-run pilot with January retirements')
    args = parser.parse_args()
    default = Path(__file__).resolve().parents[3] / 'Results/PHASED'
    if args.pilot and not (default / "Final/run.json").is_file():
        default = default.parent / "Archive/Previous/PHASED"
    root = (args.results or (default if args.pilot else default / 'Full_1000_05')).resolve()
    stats, differences = read_costs(root / 'Costs', args.pilot)
    out = root / 'Total_costs'
    out.mkdir(parents=True, exist_ok=True)
    stats.to_csv(out / 'Figure5_summary.csv')
    differences.to_csv(out / 'Figure5_paired_differences.csv')
    draw(stats, differences, root, args.pilot)
    if not args.pilot:
        publish(root)
