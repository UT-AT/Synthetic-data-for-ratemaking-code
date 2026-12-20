
# Synthetic data for ratemaking: imputation-based methods vs adversarial networks and autoencoders

This repository accompanies the article _["Synthetic data for ratemaking: imputation-based methods vs adversarial networks and autoencoders"](https://arxiv.org/abs/2509.02171)_ by Yevhen Havrylenko, Meelis Käärik, and Artur Tuttar, forthcoming in _Annals of Actuarial Science_ (Cambridge University Press).

## Repository structure
```
Experiments/
  Linear/         freMTPL2freq, claim counts from a linear (main-effects) formula
  Interactions/   freMTPL2freq, claim counts from a formula with interactions
    each with 01_data_preparation/, 02_generators/, 03_analysis/
    and AdditionalDataset/ (Swedish motorcycle data, "mccase") with the same subfolders
Generators/
  COTE/           COTE_MC_WGAN_GP generator
  VAE/            VAE_JAMOTTON generator
```
Every script starts with a header that states its group, purpose, inputs, outputs and how it is run. The code is split into commented sections.

## Data

- **freMTPL2freq** (Dutang & Charpentier, CASdatasets): the scripts load it with `cellar::cellar_pull("fr_tpl2_policies")`.
- **dataOhlsson** (Ohlsson & Johansson 2010): from the R package `insuranceData`.

## Running the code

The scripts were run partly interactively and partly as Slurm batch jobs on the University of Tartu HPC cluster (the `.sh` files). All paths are absolute, either a local working folder or the HPC folder `/gpfs/helios/home/atuttar/ActuarialDataGeneration`, and must be adapted before running. On the HPC, the case-study folders (`Linear/`, `Interactions/`, `COTE/`, `VAE/`) sat directly under that root, without the `01_/02_/03_` subfolders used here.

Order for one case study:

1. **Data preparation:** `01_data_preparation/`
2. **Generators:** `02_generators/` and `Generators/`
3. **Evaluation:** `03_analysis/data_comparsion_*.R`, then `Additional_tests_*.R`
4. **Tables and figures:** `collect_results.R`, `saving_ranked_results.R`, `data_visualization_*.R`, `cov_matrix_calculation_*.R` etc.

Some scripts incorporate a dynamic header that runs code differently depending if the code is ran as an interactivelly or as a batch run (slurm job). This header is missing for `MICE_PART_SYN` code and the code will need to be adjusted to run on the local machine. 

Additionally, some of the codes expect the copying of the data to be done manually and authors leave this up to the users responsibility.

## Limitations
At its current state, the code is able to completly reproduce the results for MICE based methods (given the same `mice` package and dependency package versions are used). Authors acknowledge, that CTGAN-based method training does not include seed fixing and was an oversight when inital method evaluation was done. Due to this, the results are not exactly reproducible but the underlying method performance, results and discussion about the CTGAN-based methods remain valid. 

In the repository, code provide for tables and figures is purely infromative way of visualizing the underlying results structure aquired by running the method evaluation pipeline. The code is provided purely as evidence for final case study results recreation in the same form as it appears in the article.

## Pipeline (run order for one case study)

| Step | Script(s) | Produces |
|---|---|---|
| 1. Data preparation | `01_data_preparation/data_preparation_*.R` (plus `CTGAN_no_AE_metadata_creation.ipynb` for the SDV metadata) | training/test data, simulated claim counts, AE-encoded training data |
| 2a. CTGAN / CTGAN_WITH_AE | `02_generators/ctgan_*training_HPC*.py`, then `ctgan_*generating_HPC*.py` | 5 x training-size samples |
| 2b. Decode CTGAN_WITH_AE | `02_generators/Auto_encoder_decoder_*_HPC.R` | CTGAN_WITH_AE sample with categorical labels |
| 2c. MICE-based generators | `MICE_data_generation_*` (MICE_PART_SYN), `MICE_data_generation_*_all_syn_*` (MICE_FULL_SYN), `MICE_tabulator_*` (MICE_TABULATOR), `Volker_Vink_*` (MICE_VV) | 5 synthetic data sets each |
| 2d. Hybrids | `REGULAR_CTGAN_MICE_*` (CTGAN_MICE), `MICE_data_augmentation_*` (CTGAN_WITH_AE_MICE) | 5 synthetic data sets each |
| 2e. Other generators | `Generators/COTE/` (COTE_MC_WGAN_GP), `Generators/VAE/` (VAE_JAMOTTON) | 5 x training-size samples |
| 3. Main evaluation | `03_analysis/data_comparsion_*.R` (and `*_other_methods.R`) | GLM fits (true formula and stepwise AIC) for synthetic proportions 0 to 1; test-set Poisson deviance / RMSE; variable selection; coefficient metrics M1 / M2 |
| 4. Data fidelity metrics | `03_analysis/Additional_tests_*.R` | MAE / MAPE of marginal, binned-numeric and pairwise proportions; correlation and Cramer's V errors |
| 5. Results | `collect_results.R` (HTML report), then `saving_ranked_results.R` (ranked Excel tables, M1 / M2 figures); `cov_matrix_calculation_*.R`, `data_visualization_*.R` | tables and figures |

## Software

- **R 4.4.1:** tidyverse (dplyr, ggplot2, purrr, stringr, tibble), mice, MASS, foreach, doParallel, rsample, fastDummies, Hmisc, twosamples, rcompanion, openxlsx, data.table, plotly, htmltools, htmlwidgets, DT, knitr, kableExtra, fs, rlang, insuranceData, cellar, and keras / tensorflow / reticulate (autoencoders). Complete session info accessible in `R_sessionInfo.txt` file
- **Python 3.9.9:** sdv (CTGAN), torch, tensorflow / keras, scikit-learn, pandas, numpy, statsmodels, patsy, matplotlib, tqdm, python-hostlist. Complete environment snapshot available in `CTGAN_python_env.txt` and `VAE_TF_2_14_python_env.txt` files.
## License

See [LICENSE](LICENSE).