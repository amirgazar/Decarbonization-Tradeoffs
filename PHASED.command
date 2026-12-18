#!/bin/bash
# 1. We keep local dispatch and analysis in one launcher.
set -euo pipefail
root="$(cd "$(dirname "$0")" && pwd)"
cd "$root"
dispatch="2 Generation Expansion Model/5 Dispatch Curve"
tests="2 Generation Expansion Model/7 Validation"
mode="${1:-local}"
if (( $# )); then shift; fi
# 2. We use the project Python environment for figures and validation when available.
if [[ -z "${PHASED_PYTHON:-}" && -x "$root/.venv/bin/python3" ]]; then
  export PHASED_PYTHON="$root/.venv/bin/python3"
fi
# 3. We restore the model inputs needed for each step.
export PHASED_PYTHON="${PHASED_PYTHON:-python3}"
py="$PHASED_PYTHON"
results="../Results/PHASED/Full_1000_05"
# 4. We use one results directory for dispatch and all downstream calculations.
case "$mode" in
  inputs) exec "$py" -B Prepare_inputs.py "$@" ;;
  local)
    Rscript --vanilla Check_packages.R local
    [[ $# == 0 || ( $# == 1 && "$1" == --full ) ]] || { echo "Usage: local [--full]" >&2; exit 2; }
    "$py" -B Prepare_inputs.py
    exec Rscript --vanilla "$dispatch/dispatch_curve_base_v2.R" "$@" ;;
  costs)
    Rscript --vanilla Check_packages.R costs
    "$py" -B Prepare_inputs.py
    exec Rscript --vanilla "3 Total Costs/9 Finalizing Costs/1 Run costs.R" --results "$results" "$@" ;;
  figures|ecology) "$py" -B Prepare_inputs.py ;;
  tables) exec "$py" -B "7 Supplemental tables/Generate_tables.py" "$results" ;;
  check) Rscript --vanilla Check_packages.R local ;;
  *) echo 'Usage: bash PHASED.command [inputs [--verify]|local [--full]|costs [--check-inputs]|ecology|figures|tables|check]' >&2; exit 2 ;;
esac
if [[ "$mode" == figures || "$mode" == ecology ]]; then
  # 5. We render figures to files and prepare the font cache on macOS.
  export MPLBACKEND=Agg
  if [[ "$(uname -s)" == Darwin ]]; then
    export MPLCONFIGDIR="${MPLCONFIGDIR:-${TMPDIR:-/tmp}/phased-mpl-$UID}"
    mkdir -p "$MPLCONFIGDIR"
    interpreter="$(command -v "$py")"
    PATH=/usr/bin:/bin "$interpreter" -B -c 'import matplotlib.font_manager'
  fi
fi
if [[ "$mode" == ecology ]]; then
  exec "$py" -B "5 Ecological impacts/Figure7.py" "$@"
fi
if [[ "$mode" == figures ]]; then
  export PHASED_PYTHON="$py"
  # 6. We extract the B1 example from the same dispatch as the annual results.
  fig4="$root/6 Figures/Figure 4 - Battery operation during peak demand"
  Rscript --vanilla "$fig4/Extract_Figure4.R" "$results/Final/B1_simulation_1_hourly.csv" "$results/Final" "$fig4"
  Rscript --vanilla "3 Total Costs/9 Finalizing Costs/3 Plot costs.R" "$results"
  # 7. We generate ecological trials only when the saved input record is absent.
  if [[ ! -s "$results/Ecology/inputs.json" ]]; then
    "$py" -B "5 Ecological impacts/Figure7.py" --dispatch "$results/Final" --out "$results"
  fi
  figures="$root/6 Figures"
  "$py" -B "$figures/Figure 7 - Ecological impacts/Publish_Figure7.py" --results "$results"
  "$py" -B "$figures/Figure 4 - Battery operation during peak demand/Figure4.py" --results "$results"
  "$py" -B "$figures/Figure S1 - Canadian hydropower accounting/FigureS1.py" --results "$results"
  # 8. We pass the same results folder to the supplementary figure scripts.
  "$py" -B "$figures/Figure S2 - Annual supply and battery discharge/FigureS2.py" --results "$results" --out "$figures"
  "$py" -B "$figures/Figure S3 - High Electrification benchmark/FigureS3.py" --workbook "$root/4 External Data/Massachusetts 2050 Decarbonization Roadmap Study/Massachusetts Workbook of Energy Modeling Results 2024_modified.xlsx" --results "$results" --out "$figures"
  "$py" -B "$figures/Figure S4 - Contributions to total cost variance/FigureS4.py" --results "$results" --out "$figures"
  "$py" -B "$figures/Figure S5 - Surplus and unmet demand/FigureS5.py"
  exec "$py" -B "$figures/Verify_figures.py" --results "$results"
fi
# 9. We test the local routines with temporary files.
work="$(mktemp -d)"
trap 'rm -rf -- "$work"' EXIT
Rscript --vanilla "$tests/Test operating emission models.R" "$dispatch/Operating emission models.R" "$work/emissions.txt"
Rscript --vanilla "$tests/check_inputs.R" "$work"
cd "$work/$tests"
"$py" -B check_weather.py
Rscript --vanilla check_order.R
Rscript --vanilla check_proxy.R
Rscript --vanilla check_integration.R
echo 'PHASED offline checks passed.'
