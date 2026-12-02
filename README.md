# World Aesthetic Survey

Analysis code and experiment files for

> **Constructing taste spaces reveals variations and structures of aesthetic preferences across 62 societies**
>
> Harin Lee, Eline Van Geert, Elif Çelen, Zofia Hołubowska, Manuel Anglada-Tort, Raja Marjieh, Minsu Park and Nori Jacoby

This repository contains code for how every result and figure in the paper was computed.

The data are archived separately on Zenodo at [doi:10.5281/zenodo.24665316](https://doi.org/10.5281/zenodo.24665316) as four zip files. `trial_response.zip` holds the anonymised trial responses and participant data (`data/public/`), `taste_space.zip` the computed taste spaces at 300 × 300 and 100 × 100, `preference_curves.zip` the relational and absolute preference curves for each modality, and `figure_table_data.zip` the source data for the main and Extended Data figures and tables. The interactive version of the data and figures is available at https://www.worldaestheticsurvey.org.

## Contents

| Folder | Description |
|---|---|
| `analysis/` | R scripts, grouped by the part of the paper they produce |
| `analysis/util/` | Shared helpers sourced by every script (`setup.R` loads the rest) |
| `results/` | The numerical outputs the scripts write, which are the numbers reported in the paper and Supplementary Information |
| `experiment/` | PsyNet experiment files for the online, laboratory and Tsimane' studies, with the participant-facing text in every language |
| `renv.lock` | Frozen R (4.6.0) and package versions; `renv::restore()` installs them |
| `session_info.txt` | Short list of the main package versions |

Within each analysis folder, scripts are numbered roughly in the order they were written. Scripts starting with `_` are helpers sourced by their neighbours, `00_` and `*_tests.R` scripts are validation checks, and scripts in `04_taste_similarity/predictors/` build the country-pair predictor matrices.

| Analysis folder | Part of the paper |
|---|---|
| `01_data_processing` | Cleaning the online, Tsimane' and laboratory exports, demographics, prescreens and repeat-trial consistency, country-level indicators |
| `02_taste_space` | Two-dimensional taste spaces per society and modality, bandwidth sensitivity, split-half reliability |
| `03_cross_modal` | Cross-modal similarity of societies (Mantel tests) and country-specific concordance |
| `04_taste_similarity` | Taste similarity between societies, MDS and the predictors that explain it |
| `05_relation_absolute` | Relational and absolute preference curves and their variance |
| `06_universality` | The 15 candidate universals, their regions of interest and national predictors |
| `07_global_integration` | Tsimane' global integration and the up-river and down-river comparison |
| `supplementary` | Laboratory validation, replications of published studies and extra reliability checks |

## Where each figure originates

| Figure | Script |
|---|---|
| Fig. 1 | `01_data_processing/05_participant_demographics.R` (sample counts) |
| Fig. 2 | `02_taste_space/01_generate_space.R`, `02_taste_space/02_plot_space.R` |
| Fig. 3a | `04_taste_similarity/02_global_aes_sim.R` |
| Fig. 3b | `03_cross_modal/01_cross-modal_similarity.R` |
| Fig. 3c | `04_taste_similarity/03_factors_explaining_sim.R` |
| Fig. 4 | `06_universality/01_shape.R` to `05_melody.R`, with `util/hypothesis.R` |
| Fig. 5a | `07_global_integration/04_consonance_effect_size.R` |
| Fig. 5b,c | `07_global_integration/02_down_up_river_difference.R` |
| Extended Data Fig. 1 | `supplementary/lab_validation.R` |
| Extended Data Fig. 2 | `01_data_processing/06_prescreen_consistency.R`, `07_global_integration/02_down_up_river_difference.R` |
| Extended Data Figs. 3–6 | `02_taste_space/01_generate_space.R` |
| Extended Data Fig. 7 | `03_cross_modal/01_cross-modal_similarity.R` |
| Extended Data Fig. 8 | `06_universality/07_predictors.R` |
| Extended Data Fig. 9 | `07_global_integration/06_tsimane_river_differences.R` |
| Supplementary Fig. 1 | `02_taste_space/06_plot_stimulus_space.R` |
| Supplementary Fig. 2 | `02_taste_space/05_global_bandwidth_sensitivity.R` |
| Supplementary Fig. 3 | `04_taste_similarity/02_global_aes_sim.R` |
| Supplementary Fig. 4 | `03_cross_modal/01_cross-modal_similarity.R` |
| Supplementary Fig. 5 | `05_relation_absolute/02_plot_taste_space_marginals.R` |
| Supplementary Figs. 6–10 | `05_relation_absolute/03_plot_marginals_by_society.R` |
| Supplementary Fig. 11 | `06_universality/09_plot_roi_sensitivity.R` |
| Supplementary Fig. 12 | `06_universality/08_si_predictor_intercorrelations.R`, using `04_taste_similarity/_predictor_collinearity.R` for panel b |
| Supplementary Figs. 13, 14 | `01_data_processing/06_prescreen_consistency.R` |
| Supplementary Fig. 15 | `07_global_integration/03_tsimane_river_relation_absolute.R` |
| Supplementary Fig. 16 | `supplementary/replicate_palmer2010_2011.R` |
| Supplementary Fig. 17 | `supplementary/replicate_mcpherson2020.R` |
| Supplementary Fig. 18 | `supplementary/replicate_angladatort2023.R` |
| Supplementary Fig. 19 | Screenshots of the deployed experiment (`experiment/`) |
| Supplementary Fig. 20 | `05_relation_absolute/04_plot_marginals_bandwidth_sensitivity.R` |
| Supplementary Fig. 21 | `02_taste_space/03_reliability_space.R` |
| Supplementary Table 1 | `06_universality/01_shape.R` to `05_melody.R` (`results/06_universality/universality_paper_table.csv`) |
| Supplementary Table 2 | `07_global_integration/01_code_tsimane_integration.R` |
| Supplementary Table 3 | `01_data_processing/07_compile_external_data.R` |
| Supplementary Table 4 | `06_universality/07_predictors.R` |

Figures were exported by these scripts and then assembled into multi-panel layouts for the paper.

## Running a script

Download the four zip files from Zenodo and unpack them at the repository root. Each holds its files at the paths the scripts read (`data/`, `processed/` and `source_data/`), so no paths need changing. Then run any script from the root, for example

```
Rscript analysis/04_taste_similarity/02_global_aes_sim.R
```

Every script begins with `source('analysis/util/setup.R')`, and its input and output paths are written out at the top. Building the cleaned trial table from the raw PsyNet exports (`01_data_processing/01_online.R` to `04_combine_exp_data.R`) needs the raw exports, which contain identifiers. The national indicators and country-pair distances are deposited as compiled values, so the scripts that compile them (`01_data_processing/07_compile_external_data.R` and `04_taste_similarity/predictors/`) need the original third-party series, which each script names. The two colour-vision exclusion checks in `supplementary/reliability/` need the raw exports too. Figures are written to `figures/` and tables to `results/`. Resampling scripts set their own seeds, and the number of draws is given in each script header.

## Third-party data

Country-level indicators come from the KOF Globalisation Index, UNDP Human Development Report, Our World in Data, World Bank and the Geo-Political Distance Data Repository (sources and versions in the paper's Data availability statement). The replication scripts in `supplementary/` compare our data with published results from Palmer and Schloss (2010), Schloss and Palmer (2011), McPherson *et al.* (2020) and Anglada-Tort *et al.* (2023). Those original data are not redistributed here and should be obtained from the authors' publications.

## Licence

Code is released under the MIT licence (`LICENSE`). Please cite the paper if you use it.
