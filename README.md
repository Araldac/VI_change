
# Variable Change over Time

Explore whether variable importance of drivers of establihsment success in ant species varies with time.


## Prerequisites
See the guidelines in
[Snakemake installation](https://snakemake.readthedocs.io/en/stable/getting_started/installation.html)
for Unix-like platforms (Mac OS & Linux) you can also follow these [guidelines](https://github.com/ThibaultLatrille/workshop-snakemake-unil2025)

 run this script on the terminal
```bash
wget "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-$(uname)-$(uname -m).sh"
bash Miniforge3-$(uname)-$(uname -m).sh
```
 create a snakemake environement
```bash
# Create a new empty environment called "snakemake"
conda create --name snakemake
# Activate the environment "snakemake"
conda activate snakemake
# Install snakemake from the Bioconda channel (conda-forge contains dependencies)
# (the workflow was run with Snakemake 9.27.1)
mamba install -c conda-forge -c bioconda snakemake=9.27.1
```

## Roadmap

- 0. Add the /data folder and add it in the /VI_change folder in your local machine 

  The first-record files (`data/variables/Trade/{sp}_first_records.csv`) were created from `data/variables/Trade/alien_ant_first_records.tsv` with `workflow/scripts/VariablesPrep/Trade_first_records.R`. They are included in the data, so this script only needs to be rerun if the source file changes.
- 1. "Dry run" to test whether the dependencies of the data, rules and scripts work
  
```bash
snakemake -n --cores 4 --use-conda results/species/XGboost/bind_metrics.csv results/species/XGboost/bind_SHAP.csv
```
- 2. Run Snakemake workflow
Contains four parts: 
  A_ DatasetPrep: using the occurrences loaded from GBIF for, select alien occurreces, clean, thin and verify that they make sense based on first record data
  B_VariablesPrep: prepare the four variables Climate, Mean Phylogenetic distance, Trade and Human modification
  C_AssignVariables: draw background points. To each occurrence and background point assign the valu for each variable
  D_XGBoost: run algorithm and extract the SHAP values, one model per period and 100 replicates

For running the four parts at once (set `--cores` to the number of cores you want to use)
```bash
snakemake --cores 4 --use-conda --keep-going results/species/XGboost/bind_metrics.csv results/species/XGboost/bind_SHAP.csv
```
`--keep-going` lets the other jobs finish if one of them fails.

- 3. Run the analysis and figures

Run `workflow/scripts/Extra/Analysis.R` (in RStudio, or with `Rscript workflow/scripts/Extra/Analysis.R` from the repository folder).

For the SHAP beeswarm plots, create the notebook's environment (only the first time), then open the notebook:
```bash
conda env create -f workflow/envs/ShapPlot.yaml
conda activate ShapPlot
cd workflow/scripts/Extra
jupyter notebook ShapPlot.ipynb
```


