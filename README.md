# Ensaios sobre efeitos econômicos locais de infraestrutura e desastres no Brasil

*Essays on Local Economic Effects of Infrastructure and Disasters in Brazil*

**Lucas Dutra de Paulo** · Ph.D. in Economics, Universidade Católica de Brasília (UCB)

Ph.D. thesis, qualification version (December 2026) · **[Read the thesis (PDF)](thesis.pdf)**

This repository contains the thesis manuscript and the R code that produces the tables, figures and numbers in it. The thesis has two independent essays, each with its own `{targets}` pipeline. The front matter, general introduction and concluding remarks are in Portuguese; the two essays are in English.

| | Essay | Paper | Code |
|---|---|---|---|
| 1 | Subways and Local Income Growth: Evidence from Brasília | [PDF](essay1/paper.pdf) | [`essay1/`](essay1) |
| 2 | The Impact of the 2024 Rio Grande do Sul Floods on Formal Employment: Local Effects and Spatial Spillovers | [PDF](essay2/paper.pdf) | [`essay2/`](essay2) |

## Essay 1 · Subways and Local Income Growth: Evidence from Brasília

Evidence that mass transit raises local income does not settle whether the gains reach the residents who already lived in the areas it serves, and most of it comes from advanced economies. This paper addresses this gap by studying the effect of the Brasília subway on local income. Brasília, a planned capital whose core is legally protected from densification, is an extreme case of a city where residents cannot move closer to jobs. Using census-tract data for 2000 and 2010 and an instrumental-variable strategy based on a planned and discarded subway alignment, we find that tracts exposed to the subway experienced income growth approximately 10 to 11 percent higher than comparable unexposed tracts. We find no evidence that this gain reflects physical restructuring of exposed areas or the replacement of lower-income residents by wealthier ones. In addition, both the share of household heads with positive income and the average income of those who already had it rise more in exposed tracts, consistent with a labor-market channel. Overall, the results indicate that, where moving closer to jobs is not an option, a subway can raise the income of the residents who stay.

### Reproducing

**Requirements.** R 4.5 or later (tested with 4.5.1), an internet connection (census-tract boundaries are downloaded with `geobr` whenever those targets run; if the server is temporarily unavailable, run `tar_make()` again a few minutes later), and these packages: `targets`, `sf`, `geobr`, `readxl`, `dplyr`, `tidyr`, `readr`, `units`, `httr`, `ggplot2`, `AER`, `fixest`, `magrittr`, `here`, `terra`, `spdep`.

**Data.** All inputs are in [`essay1/data/`](essay1/data): IBGE census tables for the Federal District (2000 and 2010) and shapefiles for the subway lines and stations, the planned 1986–87 alignment, administrative regions and highways. The analysis dataset (one row per census tract and year) is in `essay1/data/processed/`. Sources and variables are described in [`essay1/data/README.md`](essay1/data/README.md).

**Run.** Open `essay1/essay1.Rproj` (or set the working directory to `essay1/`) and run:

```r
# 1. Fetch the MapBiomas rasters (Federal District window only, about 2 MB in total)
source("data/raw/mapbiomas/download_mapbiomas.R")

# 2. Run the whole pipeline (takes a few minutes)
targets::tar_make()

targets::tar_read(results_main)   # e.g., Table 2
```

To run without the MapBiomas rasters, skip step 1 and build everything else with `targets::tar_make(names = !c(census_urbanization, urbanization_sample, results_urbanization))`. The maps are saved to `essay1/paper/images/`.

**Where each item comes from.**

| Item of Essay 1 | Script in `essay1/R/` | Target |
|---|---|---|
| Figure 1: subway system map | `19_subway_system_map.R` | `subway_system_map` |
| Figure 2: census tracts and subway (2000, 2010) | `20_census_tract_maps.R` | `census_tract_maps` |
| Table 1: descriptive statistics | `5b_descriptive_statistics.R` | `descriptive_table` |
| Table 2: main 2SLS estimates | `6_main_regressions.R` | `results_main` |
| Table 3: sample radii | `7_robustness_sample_radius.R` | `results_robustness_sample_radius` |
| Table 4: distance thresholds | `8_robustness_threshold.R` | `results_robustness_threshold` |
| Table 5: continuous exposure | `9_robustness_intensity.R` | `results_robustness_intensity` |
| Table 6: clustering | `15_robustness_clustering.R` | `results_robustness_clustering` |
| Table 7, Table B.1: Conley standard errors, Moran's *I* | `16_robustness_conley.R` | `results_robustness_conley` |
| Table 8: urban structure | `11_sorting.R`, `12_urbanization_regressions.R` | `results_population`, `results_households`, `results_apartment_share`, `results_urbanization` |
| Table 9: demographic composition | `13_composition_regressions.R` | `results_composition` |
| Table 10: labor-market margins | `17_labor_market_mechanism.R` | `results_labor_market` |
| Tables C.1–C.2: land-use permissiveness (CfAM) | `18_heterogeneity_cfam.R` | `results_heterogeneity_cfam` |
| Table D.1: OLS estimates | `14_ols_regressions.R` | `results_ols` |
| First-stage *F*-statistics of all tables | `21_first_stage_f.R` | `first_stage_f` |
| Wu–Hausman tests of all tables | `22_wu_hausman.R` | `wu_hausman` |
| Appendix A: census-tract harmonization | `3_tract_harmonization.R` | `census_harmonized` |

Scripts `1_shapefiles.R`, `2_census_data.R`, `3_tract_harmonization.R`, `4_new_variables.R` and `4b_mapbiomas_urbanization.R` build the analysis dataset (shapefiles, census tables, harmonized tracts, exposure and instrument variables). In the code, *RA* stands for administrative region (*região administrativa*).

## Essay 2 · The Impact of the 2024 Rio Grande do Sul Floods on Formal Employment: Local Effects and Spatial Spillovers

Evidence that local economies recover from disasters within a few years comes mostly from developed economies, and little is known about whether a large-scale flood has lasting effects on local formal employment in a developing country. This paper addresses this gap by studying the effect of the April–May 2024 floods in Rio Grande do Sul, Brazil's southernmost state, on formal employment. These floods, the largest natural disaster ever recorded in the state, hit almost all of its municipalities, directly or indirectly, and most of their economic losses were not insured. Using monthly formal employment records and a difference-in-differences design that compares municipalities with 5 percent or more of their territory flooded with matched controls of similar natural flood risk from Santa Catarina and Paraná, the other two states of southern Brazil, we find that the floods reduced formal employment in the average flooded municipality by about 3.1 percent between May 2024 and December 2025. This reduction appears as early as May 2024, shows no sign of recovery by December 2025, and remains of similar magnitude in robustness tests. In addition, formal employment also fell, by about one third as much, in the municipalities of the state that were barely flooded, a decline that is clear only in the rest of 2024. Overall, the results indicate that a large flood can have lasting effects on local formal employment in a developing country, and that these effects can extend beyond the places the water reached.

### Reproducing

**Requirements.** R 4.5 or later (tested with 4.5.1) and these packages: `targets`, `readxl`, `dplyr`, `tidyr`, `janitor`, `stringr`, `geobr`, `sf`, `ggplot2`, `scales`, `terra`, `exactextractr`, `rnaturalearth`, `fixest`, `patchwork`, `whitebox`, `data.table`, `stringi`, `jsonlite`, `tibble`.

**Data.** The raw data (several gigabytes) are not in the repository. The pipeline reads them from `essay2/data/`, with the file names listed in `essay2/_targets.R`; their sources are described in the Data section of Essay 2. The scripts in [`essay2/download/`](essay2/download) fetch the public rasters and tables used in the analysis (CHIRPS, BR-DWGD, TerraClimate, HYSOGs250m, ANADEM, MapBiomas, IBGE and the Atlas Digital de Desastres). The pipeline also reads three files in `essay2/data/W_hydro/` (`W_hydro.rds`, `W_geo.rds`, `insumos_hidro.rds`), built for a companion paper on a river-network weight matrix; they only feed an upstream-exposure variable that no table or figure of the thesis uses.

**Run.** Open `essay2/essay2.Rproj` (or set the working directory to `essay2/`), run the scripts in `download/` once (`Rscript download/<script>.R`), and then `targets::tar_make()`. Tables and figures are written to `essay2/output/`. Comments in the code are in Portuguese.

**Where each item comes from.**

| Item of Essay 2 | Script in `essay2/R/` | Target |
|---|---|---|
| Figure 1: official classification and physical exposure | `6_exposicao.R` | `fig_exposicao_classificacao_en` |
| Table 1: balance before and after matching | `10_risco_psm.R`, `11_slides_controles.R` | `sub_todos_psm_risco`, `tab_slides_controles` |
| Figure 2: flood effects on formal employment | `11_slides_controles.R` | `att_principal`, `fig_slides_controles` |
| Figure 3: out-of-sample pre-trends | `15_validacao_periodo.R` | `validacao_periodo_res`, `fig_validacao_periodo` |
| Figure 4: alternative covariates in the propensity score | `12_robustez.R` | `rob_cov`, `fig_rob_cov_logicas` |
| Figure 5: standard-error clustering level | `12_robustez.R` | `rob_cluster`, `fig_rob_cluster` |
| Figure 6: seasonal adjustment | `12_robustez.R` | `rob_saz`, `fig_rob_saz` |
| Figure 7: treatment cutoff | `12_robustez.R` | `fig_rob_cortes` |
| Figure 8: heterogeneity by urbanization | `16_heterogeneidade.R` | `het_urbanizacao`, `fig_het_urbanizacao` |
| Figure 9: heterogeneity by production structure | `16_heterogeneidade.R` | `het_setores`, `fig_het_setores` |
| Figure 10: spillover effects | `13_spillover.R` | `spillover`, `fig_spillover` |
| Table A.1: best propensity scores | `10_risco_psm.R`, `11_slides_controles.R` | `sub_todos_psm_risco`, `tab_slides_controles` |

Scripts `1_dados.R`, `4_efeito_medio.R`, `5_canal_hidrologico.R` and `7_psm.R` read the data and build the monthly employment panel; `10_risco_psm.R` builds the flood-risk score and the matching.

## Repository guide

```
.
├── README.md
├── thesis.pdf            Thesis manuscript
├── essay1/               Essay 1 (subway and income)
│   ├── paper.pdf         Essay 1 as a standalone paper
│   ├── _targets.R        {targets} pipeline
│   ├── R/                Pipeline functions, numbered by stage
│   ├── data/             Raw inputs and the analysis dataset
│   └── essay1.Rproj
└── essay2/               Essay 2 (floods and formal employment)
    ├── paper.pdf         Essay 2 as a standalone paper
    ├── _targets.R        {targets} pipeline
    ├── R/                Pipeline functions, numbered by stage
    ├── download/         Scripts that fetch the public raw data
    └── essay2.Rproj
```

## Use of AI tools

I used Claude (Anthropic) as a tool to help organize and review code and text, in the same way I use R or LaTeX. The research design, empirical analysis, results and conclusions are my own, and I am responsible for everything in this repository.

## Citation

de Paulo, L. D. (2026). *Ensaios sobre efeitos econômicos locais de infraestrutura e desastres no Brasil* [Essays on Local Economic Effects of Infrastructure and Disasters in Brazil]. Ph.D. thesis, qualification version, Universidade Católica de Brasília. https://github.com/lucvsw/thesis
