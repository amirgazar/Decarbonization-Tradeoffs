<h1 align="center">Probabilistic Hourly Assessment of Scenarios<br>for Electrical Decarbonization</h1>

<p align="center">
  <a href="https://amirgazar.github.io/us-powerplants-phased/index.html"><img src="https://img.shields.io/badge/Visit_the_website-163B50?style=for-the-badge" alt="Visit the U.S. Power Plants and PHASED website"></a>
  <a href="https://amirgazar.github.io/us-powerplants-phased/phased-model.html"><img src="https://img.shields.io/badge/Explore_PHASED-227C83?style=for-the-badge" alt="Explore the PHASED model"></a>
  <a href="https://doi.org/10.31224/4684"><img src="https://img.shields.io/badge/Read_the_preprint-596778?style=for-the-badge" alt="Read the study preprint"></a>
</p>

<p align="center">
  <a href="#explore-the-model-and-data">Model and data</a> ·
  <a href="#what-the-model-does">Overview</a> ·
  <a href="#repository-guide">Repository guide</a> ·
  <a href="#running-the-analysis">Run the analysis</a> ·
  <a href="#relevant-studies-and-use-cases">Studies and use cases</a>
</p>

<p align="center"><strong>Hourly electricity modeling for decisions on costs, health and ecological impacts</strong></p>

## Relevant studies and use cases

**Correlated uncertainty propagation enables multi-impact decision support for electrical system decarbonization**

<p>
  Amir M. Gazar<sup>1,2</sup>, Chloe Jackson<sup>3</sup>, Georgia Mavrommati<sup>3</sup>, Richard B. Howarth<sup>4</sup>, Ryan S.D. Calder<sup>1,2,5,*</sup>
</p>

### Abstract

Decarbonization planning requires comparing electricity pathways across economic, ecological and health outcomes under uncertainty. We present PHASED (Probabilistic Hourly Assessment of Scenarios for Electrical Decarbonization), which simulates at hourly resolution alternative, prescribed pathways by which electricity grids satisfy prescribed demand, and apply it to New England, USA. Pathways are linked to a suite of monetized and non-monetized impacts, and simulations preserve covariance across outcomes, reducing uncertainty in pathway comparisons. Accounting for correlated uncertainties (between pathways) reduces the standard deviation (across Monte Carlo trials) of between-pathway differences in costs by a median of 58%. Mean monetized costs across expansion pathways and costing methods range from $389 to $480 billion (2% discount rate, 2024 USD, 2025–2050). The pathway with the largest expansion of electricity imports from Québec, Canada had the lowest mean monetized costs under both accounting methods, outperforming the reference pathway in 1,000 and 998 of 1,000 paired Monte Carlo trials, respectively. Pathways with similar mean monetized costs also differ widely in other ecological impacts known to be of interest to stakeholders including avian mortality and water withdrawals.

**Keywords**

decarbonization, energy system modeling, cost-benefit analysis, uncertainty quantification, electricity dispatch, energy transition, environmental impacts

[Preprint and DOI](https://doi.org/10.31224/4684) · [BibTeX citation](citation.bib)

<p align="center">
  <img src="assets/toc-art.png" width="1000" alt="PHASED graphical abstract: stakeholder priorities inform regional decarbonization scenarios and environmental impacts, while hourly dispatch and shared uncertainty draws support pathway comparisons.">
</p>
<p align="center"><em>Graphical abstract from the New England study.</em></p>

<details>
<summary>Affiliations and contact</summary>

<p>
  <sup>1</sup>Dept. of Population Health Sciences, Virginia Tech, Blacksburg, VA, 24061, USA<br/>
  <sup>2</sup>Global Change Center, Virginia Tech, Blacksburg, VA, 24061, USA<br/>
  <sup>3</sup>School for the Environment, University of Massachusetts Boston, Boston, MA, 02125, USA<br/>
  <sup>4</sup>Environmental Program, Dartmouth College, Hanover, NH, 03755, USA<br/>
  <sup>5</sup>Department of Civil and Environmental Engineering, Duke University, Durham, NC, 27708, USA<br/>
  <strong>* Contact:</strong> rsdc@vt.edu
</p>

</details>

---

## Explore the model and data

The companion website brings the power-plant database and PHASED resources together. Use it to find source data, inspect model components and access available output downloads.

<table>
<tr>
<td width="50%" valign="top">

### U.S. power-plant data

Find plants, inspect their reports and obtain generation and emissions data.

- [Search power plants and reports](https://amirgazar.github.io/us-powerplants-phased/datalookup.html)
- [Download state and national datasets](https://amirgazar.github.io/us-powerplants-phased/download.html)
- [Access historical EPA records](https://amirgazar.github.io/us-powerplants-phased/campd.html)

</td>
<td width="50%" valign="top">

### PHASED model resources

Follow the analysis from source inputs to model components and available results.

- [Browse the input catalogue](https://amirgazar.github.io/us-powerplants-phased/model-inputs.html)
- [Explore the interactive model diagram](https://amirgazar.github.io/us-powerplants-phased/model-components.html)
- [Browse model output downloads](https://amirgazar.github.io/us-powerplants-phased/model-outputs.html)
- [Download via API](https://amirgazar.github.io/us-powerplants-phased/api_access.html)

</td>
</tr>
</table>

GitHub hosts the model, publication figures and Tables G1–G7. The [data catalogue](https://amirgazar.github.io/us-powerplants-phased/model-inputs.html) lists the Zenodo archives as they become available. The model generates its own results from the inputs.

## What the model does

PHASED follows hourly electricity demand, generation, battery operation and imports in New England from 2025 through 2050. It compares eight prescribed pathways (A, B1, B2, B3, C1, C2, C3 and D). Each of 1,000 simulations shares its random draws across all eight pathways. A common weather year links hourly wind and solar generation within each modeled year.

We compare each pathway with B1 at a 2% discount rate and repeat the analysis at 1.5% and 2.5%. At 2%, B1 costs $413.08 billion on average in January 2024 dollars. The two ways of valuing Québec hydropower give nine cost estimates for the eight pathways.

| B3 accounting method | Mean cost at 2% | Trials below B1 |
| --- | ---: | ---: |
| B3(1) uses the purchase price of Québec electricity. | $403.97 billion | 1,000 of 1,000 |
| B3(2) replaces that price with the share of reservoir construction, operation and methane costs attributed to New England. | $388.81 billion | 998 of 1,000 |

The analysis also reports unmet demand, air pollution damages by source county, land use, bird and bat mortality, cooling water use and the daytime population near potential projects and transmission corridors.

## Repository guide

| Folder | Contents |
| --- | --- |
| [0 Stochastic Power Plant Model](0%20Stochastic%20Power%20Plant%20Model/) | Historical plant-data preparation and probabilistic generation inputs. |
| [1 Decarbonization Pathways](1%20Decarbonization%20Pathways/) | Pathway definitions and hourly installed-capacity schedules. |
| [2 Generation Expansion Model](2%20Generation%20Expansion%20Model/) | Demand, generation, imports, random draws, dispatch and validation. |
| [3 Total Costs](3%20Total%20Costs/) | Thirteen cost components and shared cost-coefficient sampling. |
| `4 External Data` | The input archive restores the external datasets here. See the [file inventory](Input_archive.json). |
| [5 Ecological impacts](5%20Ecological%20impacts/) | Land, mortality, water and population proximity calculations. |
| [6 Figures](6%20Figures/) | Figures 4–7 and S1–S5, source data and verification scripts. |
| [7 Supplemental tables](7%20Supplemental%20tables/) | Tables G1–G7 and the script that generates them. |

## Running the analysis

Choose a [manual run](#option-1-manual-run) or [work with a coding assistant](#option-2-using-an-ai-agent). Both routes use [PHASED.command](PHASED.command) and the same inputs.

### Option 1: Manual run

#### 1. Set up the software

Run the commands below in Bash from the repository root on macOS or Linux. Use a writable working copy with space in the parent directory for results. Install Git, R, Python and a C compiler available as `cc`. The [source checks](.github/workflows/source-checks.yml) use R 4.4.2 and Python 3.12.

```bash
python3.12 -m venv .venv
source .venv/bin/activate
python -m pip install -r requirements.txt
Rscript --vanilla -e 'install.packages(c("data.table","lubridate","zoo","dplyr","tidyr","readxl","ggplot2","scales","stringr","purrr","digest","openssl","jsonlite"), repos="https://cloud.r-project.org")'
```

The launcher finds `.venv/bin/python3` automatically. To use another environment, set `PHASED_PYTHON` to the Python executable. Some optional scripts for rebuilding historical inputs use additional R packages. The EPA download script reads `EPA_API_KEY` from the environment.

#### 2. Check the setup and run a short example

```bash
bash PHASED.command check
bash PHASED.command inputs --verify
bash PHASED.command local
bash PHASED.command costs --check-inputs
```

The first command tests emissions, weather sampling and dispatch offline. It creates temporary weather, fleet limits and demand data. The check leaves study files unchanged and does not run the study.

The other commands require `PHASED_inputs.zip` (605 MB). Until the matching ZIP is listed in the public catalogue, supply a local copy as described below. Once listed, `inputs --verify` can download it from Zenodo automatically. It restores 224 input files (1.10 GB) in their original folders. [Prepare_inputs.py](Prepare_inputs.py) verifies the ZIP and the restored files using the SHA-256 checksums in [Input_archive.json](Input_archive.json). Existing files stay in place. Use `--verify` to detect changes to those files.

For offline use, put `PHASED_inputs.zip` in the repository root or set `PHASED_INPUT_ARCHIVE` to the path of a local copy. No Zenodo account or access token is needed for public downloads.

The last two commands run the first 2,000 hours of 2025 for B1 in simulation 1, then check the cost inputs. Hourly files go to `../Results/PHASED/Local/`. A complete dispatch is required for costs.

#### 3. Run the full study

The full run covers 227,904 hours for each of 8,000 simulation and pathway pairs. Check storage, memory and runtime before starting. Use a fresh working directory if you need to preserve an earlier run or the supplied figure and table files.

```bash
bash PHASED.command local --full
bash PHASED.command costs
bash PHASED.command ecology
bash PHASED.command figures
bash PHASED.command tables
```

Run each command after the preceding stage succeeds. The [dispatch script](2%20Generation%20Expansion%20Model/5%20Dispatch%20Curve/dispatch_curve_base_v2.R) generates reproducible streams and combines annual results. The [cost runner](3%20Total%20Costs/9%20Finalizing%20Costs/1%20Run%20costs.R) runs all 13 modules at the three discount rates. It supplies the input and output paths used by each module.

#### 4. Find the results

The launcher writes full results to `../Results/PHASED/Full_1000_05/` beside the repository.

| Location | Contents |
| --- | --- |
| `Final/` | Annual system and facility results, checksums, paired draws and the B1 hourly example for Figure 4. |
| `Costs/` and `Emissions/` | Cost summaries, simulation results, air pollution damages and county data. |
| `Ecology/` | Physical impacts, proximity estimates and the input record. |
| `../Results/Cost runs/` relative to the repository | Detailed cost calculations used by the table generator. `Last_output.txt` gives the latest run path. |

The final two commands update the [figures](6%20Figures/) and [supplemental tables](7%20Supplemental%20tables/) in the repository. Keep the detailed costs with the corresponding dispatch and cost summaries.

### Option 2: Using an AI Agent

#### 1. Open the repository and provide the instructions

Open the local repository in a coding assistant with file access. The [guided study instructions](phased-agent-runner.json) describe the steps. You can paste this prompt to begin.

```text
Read README.md and phased-agent-runner.json. Help me reproduce the
New England study. Check my software and inputs, then run the offline
checks and short B1 example. Show me what passed and estimate the
resources needed before we start the full analysis. Preserve my files.
```

#### 2. Describe your study and choose how to run it

State the region, years, pathways and results you need. Say whether you want the assistant to run commands or guide you through them. For another region, first review demand, fleet, imports, weather, prices, ecological assumptions and geographic coverage. Changing the guide alone cannot adapt the model.

#### 3. Obtain data with guided help

For additional data, choose files in the [API guide](https://amirgazar.github.io/us-powerplants-phased/api_access.html) and share the selection with the assistant. Check filenames, sizes and checksums. Keep credentials out of the conversation.

#### 4. Review the plan, run a small check and continue

Review the assistant’s proposed changes, resource estimate and short-run results. For a full analysis, ask for the commands, logs, checks and output locations from every completed stage.

## Validation and interpretation

The [source checks](.github/workflows/source-checks.yml) parse the scripts, run local checks and flag oversized files. A full analysis also checks paired draws, simulation coverage, energy balances and costs. [Verify_figures.py](6%20Figures/Verify_figures.py) checks the artwork, data and associated run records. A passing short test covers only a sample of the study.

PHASED compares prescribed plans. It does not optimize new capacity or model power flows on individual transmission lines. The proximity estimates count people within modeled buffers and cannot establish whether a project would be visible from a given location.

## License

This repository is distributed under [Creative Commons Attribution 4.0 International](LICENSE.txt). External datasets retain their own source-specific terms.

Copyright (c) 2025 Amir Gazar et al.
